;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a chip off a wall, a pixel shader for
; lib/gpu/shaders/particle_vertex.shader's puffs, ./puff.inc's +puff_stone:
; five sides to it and a flat top, turning as it flies, of what the wall is
; of, and in the light the wall is in, the sun and what shades it and the
; lamps.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(definput :mat4 sun_lens)
(definput :vec3 sun sun_light sky_light eye right up)
(definput :float sun_on sun_texels sun_bias)
(definput :vec4 lamps_x lamps_z more_x more_z)
(definput :float lamps_y)
(definput :vec3 lamp_light)
;the wall's colours, a chip near the one or the other, and how much of its light
;is its own, 0 to 1
(definput :vec3 deep pale)
(definput :float own)

(defvarying :vec3 place facing local)
(defvarying :float shade fade)

;how far out a side of it a place is, that side's way out before it
(defun side-of :vec3 (:vec3 best :vec2 at way)
	(defq far (dot at way))
	(if (> far (:z best)) (vec3 (:x way) (:y way) far) best))

(defun main :vec4 (:vec2 frag)
	(defq turn (+ (* 6.2832 shade) (* (- shade 0.5) 14.0 fade)) c (cos turn) s (sin turn)
		at (vec2 (+ (* c (:x local)) (* s (:y local))) (- (* c (:y local)) (* s (:x local))))
		side (side-of (vec3 0.0 0.0 -1.0) at (vec2 1.0 0.0)))
	(setq side (side-of side at (vec2 0.31 0.95)) side (side-of side at (vec2 -0.81 0.59))
		side (side-of side at (vec2 -0.6 -0.8)) side (side-of side at (vec2 0.5 -0.87)))
	(defq wide (* 0.38 (+ 0.75 (* 0.3 shade))) edge (ease 0.0 0.04 (- wide (:z side))))
	;its top looks at the eye, its sides out, each the way it is turned
	(defq away (vec2 (- (* c (:x side)) (* s (:y side))) (+ (* s (:x side)) (* c (:y side)))) top (normalize facing)
		n (if (> (:z side) (* 0.5 wide)) (normalize (+ (* 0.75 top) (* (:x away) right) (* (:y away) up))) top)
		tint (mix deep pale (ease 0.38 0.62 (fract (* 7.0 shade))))
		sky (+ sky_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place n) (lamps-at more_x more_z lamps_y place n)))))
	(vec4 (min (+ (* tint own) (lit (* tint (- 1.0 own)) n (normalize (- eye place)) sun sun_light sky
		(sun-part (:xyz (* sun_lens (vec4 place 1.0))) n sun sun_on sun_texels sun_bias) 1.0 0.25 30.0)) (vec3 1.0)) (* edge (ease 0.0 0.35 fade))))
