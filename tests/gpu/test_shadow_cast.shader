;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What casts in the scene of tests/lib/gpu/shadows.lisp, a vertex shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")
(defattr :vec3 position normal)
(defvarying :float cast_depth)
(defun main :vec4 ()
	(defq at (shadow-at position))
	(setq cast_depth (:z at))
	(shadow-cast at))
