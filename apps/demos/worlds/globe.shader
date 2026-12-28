;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a snow globe, a theme's pixel shader, ./theme.shader: walls that
; are streets of small houses, snow on their roofs, on dark cobbles with snow
; lying over them, less of it the more flies, ./flake.shader. By night their
; windows are lit.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

;what every shader of a level is given, ./look.inc's: the way to the light,
;its colour, the light from all round, the eye; the ball, its place and how
;big it is; the fade, how much there is of what is drawn, is that only as
;far as the dark world is come, 1, over another theme's light one, and how
;lit the level is, ./theme.shader; and the light's map
(definput :vec3 sun sun_light sky_light eye)
(definput :vec4 ball)
(definput :float phase dark_from dark_to cover only_dark lit_up)
(definput :float sun_on sun_texels sun_bias seconds)
;the lamps there are, how far east and south each is, four and four, how
;high they all are, and their light, ./theme.shader's (lamps-at)
(definput :vec4 lamps_x lamps_z more_x more_z)
(definput :float lamps_y)
(definput :vec3 lamp_light)

(defvarying :vec3 place facing local skin sun_at)
;how much of the snow flies, ./roll.inc's (roll-flurry)
(definput :float stirred)

(defconst snow (vec3 0.66 0.69 0.76) snow_night (vec3 0.27 0.29 0.35) stone (vec3 0.25 0.27 0.33) stone_night (vec3 0.085 0.1 0.17)
	wood (vec3 0.28 0.11 0.05) brass (vec3 1.0 0.72 0.3) warm (vec3 1.0 0.66 0.22) tile (vec3 0.62 0.16 0.1))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;the wall of a house, by a number of its own
(defun house-at :vec3 (:float which)
	(cond
		((< which 0.2) (vec3 0.86 0.76 0.58))
		((< which 0.4) (vec3 0.66 0.2 0.14))
		((< which 0.6) (vec3 0.85 0.55 0.18))
		((< which 0.8) (vec3 0.25 0.5 0.55))
		(:t (vec3 0.82 0.5 0.52))))

;the cobbles: their colour, and how high it is there, 0 in a joint to 1
(defun cobbles :vec4 (:vec2 at :float dark)
	(defq q (* at (vec2 4.0 5.0)) row (floor (:y q)) i (vec2 (floor (+ (:x q) (* 0.5 (mod row 2.0)))) row) off (abs (- (fract (vec2 (+ (:x q) (* 0.5 (mod row 2.0))) (:y q))) (vec2 0.5)))
		round (length (max (- off (vec2 0.2)) (vec2 0.0))) high (- 1.0 (ease 0.14 0.29 round)))
	(vec4 (* (mix stone stone_night dark) (+ 0.35 (* 0.65 high)) (+ 0.75 (* 0.5 (lattice2 i)))) high))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) bent n shine 0.1 gloss 24.0 own_light (vec3 0.0) white (mix snow snow_night dark))
	(cond
		((is-kind (:x skin) +skin_floor)
			;the snow on it, in drifts, with less over the tops of the cobbles
			(defq c (cobbles at dark) drift (+ (* 0.66 (noise2 (* 0.8 at))) (* 0.34 (noise2 (+ (vec2 3.0 8.0) (* 2.6 at))))) lies (ease 0.36 0.72 (- (+ drift 0.22) (* 0.26 stirred) (* 0.12 (:w c)))))
			(setq tint (mix (:xyz c) (* white (+ 0.9 (* 0.14 (noise2 (* 31.0 at))))) (* 0.94 lies)) shine (mix 0.3 0.1 lies)
				bent (normalize (+ n (* (- 1.0 lies) 0.35 (vec3 (- (noise2 (* 9.0 at)) 0.5) 0.0 (- (noise2 (+ (vec2 5.0 3.0) (* 9.0 at))) 0.5)))))))
		((is-kind (:x skin) +skin_pit)
			;down through the foot of it: snow, wood, and bands of brass
			(defq y (- (:y local)) band (ease 0.4 0.46 (abs (- (fract (* 1.6 y)) 0.5))) grain (noise2 (vec2 (* 3.0 (+ (:x local) (:z local))) (* 24.0 y))))
			(setq tint (if (< y (+ 0.05 (* 0.05 (noise2 (* 6.0 at))))) white (mix (* wood (+ 0.7 (* 0.6 grain))) (* brass 0.8) band)))
			(return (vec4 (min (* lit_up (lit (* (down-dim (:y local)) tint (mix 1.0 0.6 dark)) n to_eye sun sun_light sky reach 1.0 (* 0.5 band) 30.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			;deep snow, with fir trees in it, seen from over them
			(defq q (* 0.8 at) i (floor q) off (- q i (vec2 (+ 0.35 (* 0.3 (lattice2 i))) (+ 0.35 (* 0.3 (lattice2 (+ i (vec2 9.0 4.0))))))) far (length off)
				big (* 0.34 (+ 0.6 (* 0.4 (lattice2 (+ i (vec2 3.0 7.0)))))) ring (fract (/ (* 3.0 far) big)) tooth (* 0.16 big (abs (sin (* 7.0 (atan2 (:y off) (:x off)))))))
			(setq tint (* white (+ 0.86 (* 0.2 (noise2 (* 0.7 at))))))
			(if (and (< (+ far tooth) big) (> (lattice2 (+ i (vec2 5.0 1.0))) 0.4))
				(setq tint (mix (mix (vec3 0.08 0.3 0.16) (vec3 0.03 0.11 0.1) dark) white (* 0.6 (ease 0.35 0.8 ring))))))
		((is-kind (:x skin) +skin_frame)
			;the foot of the globe, dark wood, a line of brass along it
			(defq grain (noise2 (* at (vec2 2.0 17.0))) line (- 1.0 (ease 0.05 0.07 (abs (- (fract (* 2.0 (+ (:x at) (:y at)))) 0.5)))))
			(setq tint (* (mix 1.0 0.5 dark) (mix (* wood (+ 0.7 (* 0.7 grain))) brass (* 0.7 line))) shine 0.6 gloss 60.0))
		((> (:y n) 0.6)
			;a roof: snow, and some of the tiles of it bare
			(defq bare (ease 0.6 0.72 (+ (noise2 (* 3.1 (:xz local))) (* 0.12 (- stirred 0.3)))) row (fract (* 14.0 (+ (:x local) (:z local)))))
			(setq tint (mix white (* tile (mix 1.0 0.4 dark) (+ 0.6 (* 0.5 row))) (* 0.85 bare))))
		(:t ;the front of a house, three to a cell, each its own colour, a
			;frame of dark timber, two rows of windows, and snow under the eaves
			(defq q (* 3.0 (:x at)) i (floor q) x (fract q) y (:y at) own (lattice2 (vec2 i (floor (+ (* 2.0 (dot (:xz n) (vec2 1.0 3.0))) (* 7.0 (floor (+ 0.5 (if (> (abs (:x n)) (abs (:z n))) (:x local) (:z local)))))))))
				timber (or (< x 0.05) (> x 0.95) (< (abs (- y 0.235)) 0.012) (< y 0.02)) wx (fract (* 2.0 x)) wi (floor (* 2.0 x)) wy (fract (/ (- y 0.05) 0.2)) wj (floor (/ (- y 0.05) 0.2))
				pane (and (< (abs (- wx 0.5)) 0.27) (< (abs (- wy 0.5)) 0.32) (< y 0.45) (> y 0.05)) bar (or (< (abs (- wx 0.5)) 0.035) (< (abs (- wy 0.5)) 0.045))
				home (lattice2 (+ (* 2.0 (vec2 i own)) (vec2 wi (* 5.0 wj)) (vec2 0.0 11.0))) lamp_lit (if (< home (mix 0.35 0.8 dark)) 1.0 0.0))
			(setq tint (* (house-at own) (mix 1.0 0.32 dark) (+ 0.85 (* 0.25 (noise2 (* 30.0 at))))))
			(if timber (setq tint (* (vec3 0.2 0.1 0.06) (mix 1.0 0.5 dark))))
			(when pane
				(setq tint (if bar (vec3 0.8) (mix (vec3 0.1 0.14 0.2) warm lamp_lit)) shine 0.5 gloss 60.0)
				(if (not bar) (setq own_light (* warm lamp_lit (mix 0.35 1.15 dark)))))
			(if (or (> y (- 0.475 (* 0.045 (noise2 (* 11.0 (vec2 (:x at) 2.0)))))) (< y (* 0.05 (noise2 (* 7.0 (vec2 (:x at) 5.0)))))) (setq tint white own_light (vec3 0.0)))))
	(vec4 (min (* lit_up (+ own_light (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss))) (vec3 1.0)) shown))
