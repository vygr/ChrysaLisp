;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A shower of sparks, lib/gpu/sparks.inc, a pixel shader for
; particle_vertex.shader and particle_reversed_vertex.shader: the shards
; metal of their tone, lit by the sun and the sky above and glinting as
; they turn, the streaks' glow spark.shader's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/spark.shader")
(import "lib/gpu/shaders/kind.shader")
(import "lib/gpu/kinds.inc")

;the way to the sun and its light, the sky's above, the eye, a shard's
;tone and a streak's colour
(definput :vec3 sun daylight above eye tone hot)
;a shard's corners rounded, 0 a triangle to 0.5 a disc, and how soft its
;edge, (shard-cover)
(definput :float rounded 0.3 0.0 0.5)
(definput :float soft 0.0 0.0 0.5)

(defvarying :vec3 place facing local)
(defvarying :float fade form)

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) to_eye (normalize (- eye place)))
	(if (kind-from form +particle_streak) (return (vec4 (spark-glow hot n to_eye fade) 1.0)))
	(defq glint (pow (max (dot (reflect (- to_eye) n) sun) 0.0) 60.0)
		lit (+ (* daylight (+ (max (dot n sun) 0.0) (* 4.0 glint))) (* above (+ 0.5 (* 0.3 (:y n)))) (vec3 0.04)))
	(vec4 (min (* tone lit) (vec3 1.0)) (shard-cover (:xy local) rounded soft)))
