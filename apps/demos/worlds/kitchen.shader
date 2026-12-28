;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a kitchen, a theme's pixel shader, ./theme.shader: a floor of
; black and white tiles by turns, polished, two to a cell, and between them
; units of pale green enamel with a strip of chrome round the top. In the
; dark world it is night, and the moon is on it.
;
; Its picture is data/kitchen.cpm, ./bake_kitchen.lisp's, eight tiles
; across, how each leans in red and green, and how pale it is in blue.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(deftexture tiles :mip)

;what every shader of a level is given, ./look.inc's: the way to the light,
;its colour, the light from all round, the eye; the ball, its place and how
;big it is; the fade, how much there is of what is drawn, is that only as
;far as the dark world is come, 1, over another theme's light one, and how
;lit the level is, ./theme.shader; and the light's map
(definput :vec3 sun sun_light sky_light eye)
(definput :vec4 ball)
(definput :float phase dark_from dark_to cover only_dark lit_up)
(definput :float sun_on sun_texels sun_bias)
;the lamps there are, how far east and south each is, four and four, how
;high they all are, and their light, ./theme.shader's (lamps-at)
(definput :vec4 lamps_x lamps_z more_x more_z)
(definput :float lamps_y)
(definput :vec3 lamp_light)

(defvarying :vec3 place facing local skin sun_at)

(defconst floor_cells 4.0
	pale (vec3 0.7 0.67 0.61) inky (vec3 0.01 0.01 0.012) pale_night (vec3 0.36 0.35 0.36) inky_night (vec3 0.006 0.008 0.014)
	mint (vec3 0.3 0.7 0.52) mint_night (vec3 0.06 0.4 0.3) top (vec3 0.6 0.57 0.5) top_night (vec3 0.2 0.22 0.28)
	chrome (vec3 0.85 0.88 0.92))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;a face's normal, leant as a picture has it
(defun leant :vec3 (:vec3 n :vec4 w :float much)
	(defq x (* much (- (:x w) 0.5)) y (* much (- (:y w) 0.5)))
	(normalize (+ n (if (> (abs (:y n)) 0.6) (vec3 x 0.0 y) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 y x) (vec3 x y 0.0))))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) bent n shine 0.35 gloss 60.0 polish 0.0)
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq w (texture tiles (/ at floor_cells)))
			(setq bent (leant n w 0.7) tint (mix (mix inky pale (:z w)) (mix inky_night pale_night (:z w)) dark) shine 0.7 gloss 90.0 polish 0.16))
		((is-kind (:x skin) +skin_pit)
			(defq w (texture tiles (/ (vec2 (+ (:x local) (:z local)) (:y local)) floor_cells)))
			(return (vec4 (min (* lit_up (lit (mix (mix inky pale (:z w)) (mix inky_night pale_night (:z w)) dark) n to_eye
				sun sun_light (* sky 1.15 (down-dim (:y local))) reach 1.0 0.1 30.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			;boards, a warm brown, the kitchen's own floor being the board's
			(defq board (floor (* 1.4 (:x at))) grain (noise2 (vec2 (* 14.0 (:x at)) (+ (* 0.8 (:y at)) (* 7.0 board)))) gap (ease 0.0 0.03 (abs (- (fract (* 1.4 (:x at))) 0.5))))
			(setq tint (* (mix (vec3 0.36 0.2 0.1) (vec3 0.07 0.08 0.14) dark) (+ 0.7 (* 0.4 grain)) (+ 0.8 (* 0.2 (lattice2 (vec2 board 3.0)))) (+ 0.5 (* 0.5 gap)))))
		((and (> (:y n) 0.6) (is-kind (:x skin) +skin_frame))
			;the worktop all round, a little speckled
			(defq fleck (noise2 (* at 60.0)))
			(setq tint (* (mix top top_night dark) (- 1.0 (* 0.14 (ease 0.6 0.8 fleck)))) polish 0.08))
		(:t ;a unit, a strip of chrome round the top of it
			(if (and (< (:y n) 0.6) (> (:y local) 0.4)) (return (vec4 (min (* lit_up (metal chrome n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
			(setq tint (mix mint mint_night dark) polish 0.1)))
	(defq colour (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss))
	(if (> polish 0.0) (setq colour (+ colour (* polish (:y skin) (metal (vec3 0.9 0.95 1.0) bent to_eye sun sun_light shone reach)))))
	(vec4 (min (* lit_up colour) (vec3 1.0)) shown))
