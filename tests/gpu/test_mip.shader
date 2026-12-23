;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A picture read filtered over all of a frame, for lib/gpu/shader_mip.lisp, with
; frame_vertex.shader: across it once, its pixels blended where the
; frame's fall between them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftexture pic :mip)

;the frame's size, pixels
(definput :vec2 size)

(defun main :vec4 (:vec2 frag)
	(texture pic (/ frag size)))
