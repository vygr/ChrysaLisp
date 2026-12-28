;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the bridges over the walls of a level, a pixel shader for
; ./level_vertex.shader: planks, no two of a tone, their grain along them,
; boards down the sides painted, each bridge its own colour, and posts of
; brass. The same in every
; theme, as what is on the floor is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "./theme.shader")

;what every shader of a level is given, ./look.inc's: the way to the light,
;its colour, the light from all round, the eye; the ball, its place and how
;big it is; the fade, how much there is of what is drawn and how lit the
;level is, ./theme.shader; and the light's map
(definput :vec3 sun sun_light sky_light eye)
(definput :vec4 ball)
(definput :float phase dark_from dark_to cover lit_up)
(definput :float sun_on sun_texels sun_bias)
;the lamps there are, how far east and south each is, four and four, how
;high they all are, and their light, ./theme.shader's (lamps-at)
(definput :vec4 lamps_x lamps_z more_x more_z)
(definput :float lamps_y)
(definput :vec3 lamp_light)

(defvarying :vec3 place facing local skin sun_at)

(defconst plank_dark (vec3 0.42 0.25 0.12) plank_pale (vec3 0.78 0.56 0.32) brass (vec3 0.75 0.56 0.27))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias)
		dim (* (:y skin) (ball-dim place n ball)) out (vec3 0.0))
	(cond
		((is-kind (:x skin) +skin_wall)
			;its tone, and under 1 it runs across, from 1 along
			(defq tone (fract (:z skin)) q (if (> (:z skin) 0.99) (:xz local) (:zx local))
				streak (noise2 (+ (* q (vec2 5.0 90.0)) (vec2 (* 37.0 tone) (* 11.0 tone))))
				tint (* (mix plank_dark plank_pale (+ (* 0.65 tone) (* 0.35 streak))) (+ 0.85 (* 0.15 streak))))
			(setq out (lit tint n to_eye sun sun_light sky reach dim 0.25 24.0)))
		((is-kind (:x skin) +skin_gold)
			(setq out (metal brass n to_eye sun sun_light shone reach)))
		(:t (defq paint (vec3 0.55 0.3 0.9))
			;set, not picked by an (if) of an (if) from three constants: Metal
			;makes that black
			(if (< (:z skin) 1.5) (setq paint (vec3 0.05 0.62 0.6)) (if (< (:z skin) 2.5) (setq paint (vec3 0.95 0.62 0.08))))
			(setq out (+ (lit paint n to_eye sun sun_light sky reach dim 0.6 50.0) (* 0.25 paint)))))
	(vec4 (min (* lit_up out) (vec3 1.0)) cover))
