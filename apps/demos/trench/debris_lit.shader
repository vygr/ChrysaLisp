;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, the debris of blasts, a pixel shader. It goes with
; lib/gpu/shaders/particle_vertex.shader, the shards and the sparks of
; lib/gpu/particles.inc.
;
; A shard is metal of its tone, lit as all the trench's metal is,
; ./trench.shader, the sky and the sun's glint seen in it, so it glints
; as it turns. A spark glows of itself, hot, white where it faces the eye,
; as a bolt does, lib/gpu/shaders/bolt_lit.shader, dimming as it fades.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/space_sky_map.shader")
(import "lib/gpu/shaders/noise.shader")
(import "./trench.shader")

;the way to the sun here, in the world, its light, the nebula's way and
;light, the eye, a shard's tone and a spark's colour; the sky's map's size
;and its turn, and the time
(definput :vec3 sun sun_light pillars_at pillars_light eye tone hot)
(definput :vec2 sky_pixels)
(definput :vec3 sky_x sky_y sky_z)
(definput :float seconds)

;what ./trench.shader is given: the ring's radius, the half width of the
;trench and of the ring's band; which beacons are out
(definput :float ring_radius half_wide band)
(definput :vec3 beacons_off)

(defvarying :vec3 place facing)
(defvarying :float fade form)

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) to_eye (normalize (- eye place)))
	(if (> form 0.5)
		(progn
			(defq glow (* hot fade) face (abs (dot n to_eye))
				most (max (max (:x glow) (:y glow)) (:z glow))
				white (mix (* glow 1.3) (vec3 1.0) (* most most most most)))
			(vec4 (min (mix (* glow 1.3) white (* face face)) (vec3 1.0)) 1.0))
		(progn
			(defq face (max (dot n to_eye) 0.0)
				lit (mouth place sun ring_radius half_wide)
				bounce (reflect (- to_eye) n)
				sky_way (+ (* sky_x (:x bounce)) (* sky_y (:y bounce)) (* sky_z (:z bounce)))
				seen (+ (* (sky-in sky_way sky_pixels) (leaves place bounce ring_radius half_wide band))
					(* sun_light (* lit 6.0 (pow (max (dot bounce sun) 0.0) 120.0))))
				light (metal_light place n sun sun_light pillars_at pillars_light seconds ring_radius half_wide beacons_off))
			(vec4 (min (+ (* tone light) (* seen (+ 0.05 (* 0.25 (pow (- 1.0 face) 4.0))))) (vec3 1.0)) 1.0))))
