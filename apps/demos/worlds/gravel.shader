;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a garden maze, a theme's pixel shader, ./theme.shader: paths of
; pale chips of stone between clipped hedges, on a lawn. In the dark world
; it is under the moon, the stones slate and the leaves near blue.
;
; Its pictures are ./bake_gravel.lisp's, the stones four cells across and
; the leaves two, how each leans in red and green, and how pale it is in blue.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(deftexture gravel :mip)
(deftexture leaves :mip)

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

(defconst path_cells 4.0 hedge_cells 2.0
	chip (vec3 0.86 0.78 0.64) chip_deep (vec3 0.24 0.19 0.14)
	slate (vec3 0.3 0.36 0.47) slate_deep (vec3 0.035 0.045 0.08)
	leaf (vec3 0.5 0.78 0.2) leaf_deep (vec3 0.04 0.13 0.025)
	night (vec3 0.3 0.8 0.72) night_deep (vec3 0.02 0.08 0.11)
	earth (vec3 0.34 0.22 0.13) earth_night (vec3 0.07 0.07 0.11))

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
		tint (vec3 0.0) bent n shine 0.06 gloss 18.0)
	(cond
		((is-kind (:x skin) +skin_floor)
			;raked thin and thick, a little, some of it greyer and some redder
			(defq w (texture gravel (/ at path_cells)) thick (+ 0.88 (* 0.24 (noise2 (* at 1.7)))))
			(setq bent (leant n w 1.5) tint (* thick (mix (vec3 0.82 0.9 1.02) (vec3 1.1 0.97 0.88) (noise2 (* at 9.0))) (mix (mix chip_deep chip (:z w)) (mix slate_deep slate (:z w)) dark)) shine 0.1))
		((is-kind (:x skin) +skin_pit)
			(defq w (texture gravel (vec2 (* 0.35 (+ (:x local) (:z local))) (* 0.5 (:y local)))))
			(return (vec4 (min (* lit_up (lit (* (mix earth earth_night dark) (+ 0.35 (* 0.9 (:z w)))) n to_eye sun sun_light (* sky 1.15 (down-dim (:y local))) reach 1.0 0.05 15.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq w (texture leaves (/ at 1.3)))
			(setq bent (leant n w 0.8) tint (* 0.7 (mix (mix leaf_deep leaf (+ 0.3 (* 0.6 (:z w)))) (mix night_deep night (:z w)) dark))))
		(:t ;a hedge, some of it newer and yellower
			(defq w (texture leaves (/ at hedge_cells)) new (noise2 (* at 5.0)))
			(setq bent (leant n w 1.7) shine 0.16 gloss 24.0
				tint (mix (* (mix leaf_deep leaf (:z w)) (mix (vec3 0.75 0.85 1.0) (vec3 1.25 1.1 0.9) new)) (* (mix night_deep night (:z w)) (+ 0.7 (* 0.6 new))) dark))))
	(vec4 (min (* lit_up (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss)) (vec3 1.0)) shown))
