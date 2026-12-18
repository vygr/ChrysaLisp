;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, a leaf of a building in a map of the light, a vertex shader,
; for lib/gpu/shaders/sun_depth.shader: as leaf_vertex.shader places it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/armour/live.shader")

(definput :mat4 sun_lens)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec4 mark)
(defattr :float away)
(definstance :vec4 at turn size start own)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq p (* sun_lens (vec4 (+ (:xyz at) (quat-turn turn (* (:xyz position) (:xyz size)))) 1.0)))
	(setq sun_depth (:z p))
	p)
