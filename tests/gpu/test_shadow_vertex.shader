;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The scene of tests/lib/gpu/shadows.lisp, a vertex shader, for
; test_shadow_judge.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 lens)
(defattr :vec3 position normal)
(defvarying :vec3 place facing)
(defun main :vec4 ()
	(setq place position facing normal)
	(* lens (vec4 position 1.0)))
