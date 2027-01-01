;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the light walls that glow throw on the floor by them, a pixel
; shader for ./level_vertex.shader and ./shape.inc's (shape-spill): skin is
; how far to a side of a straight of them it is, how far along that, and how
; long that is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./neon.shader")

(defseen)

;how much of it there is, is it of the dark world, and the time
(definput :float cover dusk seconds)

(defvarying :vec3 place facing local skin shade_at)

(defun main :vec4 (:vec2 frag)
	(defq far (length (vec2 (:x skin) (max (max (- (:y skin)) (- (:y skin) (:z skin))) 0.0))) left (max 0.0 (- 1.0 (/ far 0.45)))
		hum (+ 0.92 (* 0.08 (sin (+ (* 5.0 seconds) (* 1.3 (:x local)))))))
	(vec4 (mix (neon-at (:xz local) dusk) (vec3 1.0) (* 0.25 left left)) (* cover hum (mix 0.6 0.72 dusk) left left)))
