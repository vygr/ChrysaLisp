;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, a mech's or a tank's bone made into a map of the light,
; mech_vertex.shader's place seen from the light, a vertex shader, for
; lib/gpu/shaders/shadow_depth.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")
(import "apps/demos/armour/live.shader")

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :float kind)
(definstance :vec4 at turn coat second)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq p (shadow-at (+ (:xyz at) (quat-turn turn (:xyz position)))))
	(setq cast_depth (:z p))
	(shadow-cast p))
