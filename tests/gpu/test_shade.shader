;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A shade of one darkness, for test_shade_blend.lisp, with
; frame_vertex.shader: into the frame's alpha, the darkest of the
; shades over a pixel kept, (defblend :shade).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defblend :shade)

(definput :float dark 0.5)

(defun main :vec4 (:vec2 frag)
	(vec4 0.0 0.0 0.0 dark))
