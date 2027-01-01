;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A map of the shade, a pixel shader, lib/gpu/shadows.inc: how far from
; the light what is nearest it at a pixel is, 0 to 1, packed in the
; red, green and blue, 1 less it, so a pixel nothing is drawn on, cleared to 0, is
; as far as can be. Its vertex shader is any that puts a place by
; (shadow-cast), ./shadow_cast.shader, its depth there the varying
; cast_depth. ./shadow_read.shader reads it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvarying :float cast_depth)
;a number, not a colour: a sample a pixel, never the mean of four, which of
;what is near and what is far is neither
(defexact)

(defun main :vec4 (:vec2 frag)
	(defq k (* (- 1.0 (clamp cast_depth 0.0 1.0)) 255.0) a (floor k) m (* (- k a) 255.0) b (floor m))
	(vec4 (/ a 255.0) (/ b 255.0) (- m b) 1.0))
