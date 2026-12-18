;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the pieces of a live building in a map of the light, a vertex
; shader, for lib/gpu/shaders/sun_depth.shader: placed as
; box_vertex.shader places them, and its depth in the light's view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/armour/live.shader")

(definput :mat4 sun_lens)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec2 across)
(defattr :vec3 way_u way_v)
(definstance :vec4 at turn dims off)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq p (* sun_lens (vec4 (+ (:xyz at) (quat-turn turn (* (:xyz position) (:xyz dims)))) 1.0)))
	(setq sun_depth (:z p))
	p)
