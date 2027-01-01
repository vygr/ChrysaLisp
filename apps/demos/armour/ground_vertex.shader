;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the city's ground and the badlands round it, a vertex
; shader, for ground_lit.shader.
;
; A corner as city.inc makes it: where it is, 1, its normal and its
; marks, its kind and four more. The pixel shader is handed where it is,
; its normal, its marks and how far it is from the eye.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;its depth reversed, (view-lens) :reversed
(defreversed)

(definput :mat4 lens)
(definput :vec3 eye)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec4 mark)
(defattr :float away)

(defvarying :vec3 place facing)
(defvarying :vec4 marks)
(defvarying :float apart far)

(defun main :vec4 ()
	(defq at (:xyz position))
	(setq place at facing normal marks mark apart away far (length (- at eye)))
	(* lens (vec4 at 1.0)))
