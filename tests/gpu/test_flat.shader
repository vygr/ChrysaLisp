;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A pixel shader of one colour, for lib/gpu/render_pairs.lisp, with
; frame_vertex.shader: a draw whose pair and vertex are not those of
; the render it is drawn by.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :vec3 tint)

(defun main :vec4 (:vec2 frag)
	(vec4 tint 1.0))
