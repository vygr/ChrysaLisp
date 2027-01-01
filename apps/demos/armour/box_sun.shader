;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the pieces of a live building in a map of the light, a vertex
; shader, for lib/gpu/shaders/shadow_depth.shader: placed as
; box_vertex.shader places them, and its depth in the light's view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")
(import "apps/demos/armour/live.shader")

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec2 across)
(defattr :vec3 way_u way_v)
(definstance :vec4 at turn dims off)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq p (shadow-at (+ (:xyz at) (quat-turn turn (* (:xyz position) (:xyz dims))))))
	(setq cast_depth (:z p))
	(shadow-cast p))
