;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, what still stands of a live building far off in a map of the
; light, a vertex shader, for lib/gpu/shaders/sun_depth.shader: placed
; as stand_vertex.shader places it, and its depth in the light's view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 sun_lens)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec2 across)
(defattr :vec3 way_u way_v)
(definstance :vec4 at dims grid bays)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq p (* sun_lens (vec4 (+ (:xyz at) (* (:xyz position) (:xyz dims))) 1.0)))
	(setq sun_depth (:z p))
	p)
