;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the city's buildings, a vertex shader, for
; building_lit.shader.
;
; As ground_vertex.shader, and a building seen far off, its corners
; marked 1 last, is let go inside the hole, (x0 z0 x1 z1), where the
; near buildings are drawn instead, each as one object, the top of its
; tree: all its corners put at one place, so none of its triangles is
; drawn.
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
(definput :vec4 hole)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec4 mark)
(defattr :float away)

(defvarying :vec3 place facing sun_at near_at close_at)
;where it is as it stood, so a pattern on it moves and turns with it
(defvarying :vec3 stood)
(defvarying :vec4 marks)
(defvarying :float apart far)

(defun main :vec4 ()
	(defq at (:xyz position))
	;far off, 1, let go in the hole; of a building made live, 2, nowhere
	(if (> away 0.5) (if (< away 1.5)
		(if (> (:x at) (:x hole))
			(if (< (:x at) (:z hole))
				(if (> (:z at) (:y hole))
					(if (< (:z at) (:w hole))
						(setq at (vec3 0.0 -10000.0 0.0))))))))
	(setq place at stood at facing normal marks mark apart away far (length (- at eye))
		sun_at (:xyz (* sun_lens (vec4 (+ at (* normal sun_push)) 1.0)))
		near_at (:xyz (* near_lens (vec4 (+ at (* normal near_push)) 1.0)))
		close_at (:xyz (* close_lens (vec4 (+ at (* normal close_push)) 1.0))))
	(* lens (vec4 at 1.0)))
