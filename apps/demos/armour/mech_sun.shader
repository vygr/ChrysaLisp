;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, a mech's or a tank's bone made into a map of the light,
; mech_vertex.shader's place seen from the light, a vertex shader, for
; lib/gpu/shaders/sun_depth.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/armour/live.shader")

(definput :mat4 sun_lens)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :float kind)
(definstance :vec4 at turn coat second)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq p (* sun_lens (vec4 (+ (:xyz at) (quat-turn turn (:xyz position))) 1.0)))
	(setq sun_depth (:z p))
	p)
