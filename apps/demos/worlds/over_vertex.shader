;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what is written on the view, a vertex shader: two triangles over
; all of the frame, lib/gpu/shapes.inc's (sky-verts), in front of all else.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defattr :vec2 corner)

(defvarying :vec2 screen)

(defun main :vec4 ()
	(setq screen corner)
	(vec4 (:x corner) (:y corner) -0.9999 1.0))
