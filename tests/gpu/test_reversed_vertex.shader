;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A mesh's vertices, as mesh_vertex.shader but lit the same however far,
; for tests/lib/gpu/render_reversed.lisp: its depth reversed, 1 near to 0 far.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defreversed)

(definput :mat4 model lens)

(defattr :vec4 position)
(defattr :vec3 normal)

(defvarying :vec3 facing)
(defvarying :float fade)

(defglobal both (* lens model))

(defun main :vec4 ()
	(setq facing (* model normal) fade 0.5)
	(* both position))
