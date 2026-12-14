;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What the fields of the craft's parts share, apps/demos/flight/craft.inc:
; the distance fields of lib/gpu/shaders/sdf.shader, and the cosine of
; eight times the angle round, of the cosine of it, no angle.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sdf.shader")

;cos 8a as a polynomial of cos a, its coefficients
(defconst cos8_c2 -32.0 cos8_c4 160.0 cos8_c6 -256.0 cos8_c8 128.0)

(defun lobes8 :float (:float x z)
	(defq c (/ x (+ (length (vec2 x z)) "0.000001")) c2 (* c c))
	(+ 1.0 (* c2 (+ cos8_c2 (* c2 (+ cos8_c4 (* c2 (+ cos8_c6 (* c2 cos8_c8)))))))))
