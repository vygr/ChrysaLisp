;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The sky of a day, a pixel shader. It goes with sky_vertex.shader,
; and is given the day as lib/gpu/day.inc has it.
;
; The way a pixel looks is made from the eye's forward, right and up
; and where on the frame it is, as the Surface demo's pixel_ray. The
; sky is the haze at the horizon going up to the blue above, with the
; sun's disc and the glow round it, and by night the moon's glow and the
; stars.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;the eye's ways, the way to the sun, the haze and the sky above, and the
;way to the moon
(definput :vec3 forward right up sun haze above moon)
;how wide and high the frame is at a distance of 1
(definput :vec2 spread)
;how much it is night, the moon's glow round it; 1 for stars, 0 for none,
;for a GPU that can not keep up; and the time, seconds, the stars twinkle
;by
(definput :float night starry time)
;far hills round the horizon, rolling, how high they reach at most, of up,
;0 none, and their green, mostly the haze's; and a line of far trees on
;the horizon before them, how high it reaches, 0 none, and its green
(definput :float hills 0.0)
(definput :vec3 hill_green)
(definput :float trees 0.0)
(definput :vec3 tree_green)

(defvarying :vec2 screen)

(defconst sun_colour (vec3 1.0 0.92 0.75))
(defconst moon_colour (vec3 0.75 0.82 1.0))

;the stars of a layer: the sky cut into cells by the way to them, a hash
;of each cell whether it has a star, where in it, how bright and of what
;colour, blue-white to warm, each twinkling at its own rate; fixed in the
;sky as the eye turns, the same each night
(defun stars :vec3 (:vec3 d :float cells chance size bright)
	(defq p (* d cells) c (floor p) f (- (fract p) (vec3 0.5)) h (lattice3 c))
	(if (< h chance) (return (vec3 0.0)))
	(defq j (- (vec3 (lattice3 (+ c (vec3 17.0 0.0 0.0))) (lattice3 (+ c (vec3 0.0 31.0 0.0)))
				(lattice3 (+ c (vec3 0.0 0.0 47.0)))) (vec3 0.5))
		k (/ (- h chance) (- 1.0 chance))
		twinkle (+ 0.7 (* 0.3 (sin (+ (* time (+ 1.5 (* 3.0 k))) (* h 300.0)))))
		colour (mix (vec3 0.72 0.82 1.0) (vec3 1.0 0.88 0.72) (fract (* h 37.0))))
	(* colour (* bright (+ 0.35 (* 0.65 k)) twinkle (- 1.0 (ease 0.0 size (length (- f (* j 0.6))))))))

(defun main :vec4 (:vec2 frag)
	(defq d (normalize (+ forward (* (:x screen) (:x spread) right) (* (:y screen) (:y spread) up)))
		high (max (:y d) 0.0) s (max (dot d sun) 0.0) m (max (dot d moon) 0.0))
;the stars by night, many faint and a few bright, fading to the haze at
	;the horizon and in the moon's light near it: none are looked for
	;where they have faded out, low down
	(defq starlight (vec3 0.0))
	(if (and (> (* starry night) 0.0) (> (:y d) 0.03))
		(setq starlight (* (+ (stars d 150.0 0.965 0.24 0.8) (stars d 55.0 0.982 0.15 1.7))
			night (ease 0.03 0.22 (:y d)) (- 1.0 (pow m 120.0)))))
	(defq sky (min (+ (mix haze above (pow high 0.6)) starlight
			(* sun_colour (+ (* 2.0 (pow s 900.0)) (* 0.35 (pow s 12.0))))
			(* moon_colour night (+ (* 0.12 (pow m 40.0)) (* 0.08 (pow m 6.0)))))
		(vec3 1.0)))
	;the hills: a ridge of noise round the circle of the horizon, so it
	;meets itself, soft at its top, their green into the haze; none of it
	;worked out above where the ridge can reach, most of the sky
	(when (and (> hills 0.0) (< (:y d) hills))
		(defq a (atan2 (:z d) (:x d)) c (vec3 (cos a) (sin a) 0.0)
			ridge (* hills (+ (* 0.6 (noise3 (* c 3.0))) (* 0.4 (noise3 (+ (* c 9.0) (vec3 5.0 0.0 0.0))))))
			cover (- 1.0 (ease (- ridge (* 0.25 hills)) ridge (:y d))))
		(setq sky (mix sky (mix hill_green haze 0.55) cover)))
	;the trees: their crowns a row of bumps round the horizon, a few
	;pixels each, as high as noise says, in clumps, soft at their tops,
	;their green into the haze, nearer than the hills
	(when (and (> trees 0.0) (< (:y d) trees))
		(defq a (atan2 (:z d) (:x d)) c (vec3 (cos a) (sin a) 0.0)
			crowns (sqrt (abs (sin (* a 700.0))))
			top (* trees (+ 0.35 (* 0.45 (noise3 (* c 60.0))) (* 0.2 crowns)))
			cover (- 1.0 (ease (- top (* 0.15 trees)) top (:y d))))
		(setq sky (mix sky (mix tree_green haze 0.45) cover)))
	(vec4 sky 1.0))
