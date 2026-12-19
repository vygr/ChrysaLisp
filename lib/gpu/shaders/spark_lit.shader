;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A shower of sparks, lib/gpu/sparks.inc, a pixel shader for
; particle_vertex.shader and particle_reversed_vertex.shader: the shards
; metal of their tone, lit by the sun and the sky above and glinting as
; they turn, the streaks' glow spark.shader's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/spark.shader")

;the way to the sun and its light, the sky's above, the eye, a shard's
;tone and a streak's colour
(definput :vec3 sun daylight above eye tone hot)

(defvarying :vec3 place facing)
(defvarying :float fade form)

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) to_eye (normalize (- eye place)))
	(if (> form 0.5) (return (vec4 (spark-glow hot n to_eye fade) 1.0)))
	(defq glint (pow (max (dot (reflect (- to_eye) n) sun) 0.0) 60.0)
		lit (+ (* daylight (+ (max (dot n sun) 0.0) (* 4.0 glint))) (* above (+ 0.5 (* 0.3 (:y n)))) (vec3 0.04)))
	(vec4 (min (* tone lit) (vec3 1.0)) 1.0))
