;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, the trench and the station's face, a vertex shader, for
; trench_lit.shader.
;
; A chunk's corners as ring.inc makes them: where it is, 1, its normal,
; and its marks, how far along the ring, how far round the section and
; its kind. The pixel shader is handed where it is, its normal and its
; marks, and how far it is from the eye.
; All of it moved by shift, a building as it falls, else none.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 lens)
(definput :vec3 eye)
(definput :vec3 shift)

(defattr :vec4 position)
(defattr :vec3 normal mark)

(defvarying :vec3 place facing marks)
(defvarying :float far)

(defun main :vec4 ()
	(defq at (+ (:xyz position) shift))
	(setq place at facing normal marks mark far (length (- at eye)))
	(* lens (vec4 at 1.0)))
