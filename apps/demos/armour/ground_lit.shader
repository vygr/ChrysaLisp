;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the city's ground and the badlands round it, a pixel shader.
; It goes with ground_vertex.shader.
;
; Each kind of ground painted as ground_paint.shader has it.
;
; Lit by the day, lib/gpu/day.inc: the light the land is lit by from its
; way, the sun's or the moon's, the sky's from above, and into the haze
; far off.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "apps/demos/armour/ground_paint.shader")
(import "apps/demos/armour/shade.shader")

;the way the light comes from and its colour, the sky above, the haze and
;the eye; how big a pixel is at a distance of 1
(definput :vec3 sun daylight above haze eye)
;the light's maps, shade.shader: on or not, and each one's pixels across
;and bias
(definput :float sun_on 0.0)
(definput :float sun_texels 4096.0)
(definput :float sun_bias 0.0001)
(definput :float near_texels 4096.0)
(definput :float near_bias 0.0001)
(definput :float pixel)

(defvarying :vec3 place facing sun_at near_at)
(defvarying :vec4 marks)
(defvarying :float apart far)

;where the haze begins and is whole
(defconst haze_near 1500.0 haze_far 7500.0)

(defun main :vec4 (:vec2 frag)
	(defq kind (:x marks) foot (* pixel far)
		colour (ground-colour kind (:yzw marks) apart foot))
	;lit by the day: the light from its way, the sky's from above, a little
	;thrown back off the ground, and into the haze
	(defq n (normalize facing) lit_by (* (max (dot n sun) 0.0)
			(shade sun_at near_at n sun sun_on sun_texels sun_bias near_texels near_bias))
		grey (mix (vec3 (dot above (vec3 0.3 0.59 0.11))) above 0.4)
		all (+ (* daylight (* 0.9 lit_by)) (* grey (* 0.7 (+ 0.55 (* 0.45 (:y n))))) (vec3 0.04)))
	(vec4 (mix (* colour all) haze (ease haze_near haze_far far)) 1.0))
