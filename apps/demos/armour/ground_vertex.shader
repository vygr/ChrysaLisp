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
;the views of the light's three maps, wide, near and close, shade.shader,
;and how
;far out from a face, along its normal, each is looked up, a pixel of it
;and a half, so a face slanted to the light is not in its own shade
(definput :mat4 sun_lens near_lens close_lens)
(definput :float sun_push 0.0)
(definput :float near_push 0.0)
(definput :float close_push 0.0)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec4 mark)
(defattr :float away)

(defvarying :vec3 place facing sun_at near_at close_at)
(defvarying :vec4 marks)
(defvarying :float apart far)

(defun main :vec4 ()
	(defq at (:xyz position))
	(setq place at facing normal marks mark apart away far (length (- at eye))
		sun_at (:xyz (* sun_lens (vec4 (+ at (* normal sun_push)) 1.0)))
		near_at (:xyz (* near_lens (vec4 (+ at (* normal near_push)) 1.0)))
		close_at (:xyz (* close_lens (vec4 (+ at (* normal close_push)) 1.0))))
	(* lens (vec4 at 1.0)))
