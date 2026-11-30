;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The shades of a frame laid on it, a pixel shader. It goes with
; frame_vertex.shader, over all of a frame, drawn after the shades.
;
; A shade, a pixel shader of (defblend :shade), leaves the colour of a
; frame alone and keeps in its alpha the darkest of the shades over each
; pixel, 1 less how dark it is. This darkens each pixel's colour by that
; alpha and makes the alpha whole again, so shades that overlap are one
; shade, as dark as the darkest of them, not darker for each.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defblend :darken)

(defun main :vec4 ((frag :vec2))
	(vec4 0.0 0.0 0.0 1.0))
