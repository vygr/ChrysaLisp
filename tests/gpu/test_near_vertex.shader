;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The corners of a frame, as frame_vertex.shader, but nearer the eye,
; for test_shade_blend.lisp: a shade over another, in front of it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defattr :vec2 corner)

(defun main :vec4 ()
	(vec4 (:x corner) (:y corner) -0.5 1.0))
