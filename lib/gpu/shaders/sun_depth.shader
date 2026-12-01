;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The sun's map, a pixel shader, lib/gpu/sun.inc: how far from the sun
; what is nearest it at a pixel is, 0 to 1, packed in the red and green,
; 1 less it, so a pixel nothing is drawn on, cleared to 0 by the GPU or
; filled black by the nodes, is as far as can be. Its vertex shader is
; any that says where a vertex is in the sun's view, (sun-lens), and its
; depth there as the varying sun_depth. sun.shader reads it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvarying :float sun_depth)

(defun main :vec4 (:vec2 frag)
	(defq k (floor (* (- 1.0 (clamp sun_depth 0.0 1.0)) 65535.0)) hi (floor (/ k 256.0)))
	(vec4 (/ hi 255.0) (/ (- k (* hi 256.0)) 255.0) 0.0 1.0))
