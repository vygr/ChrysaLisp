;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of a turret that is live in a wreck drawn from the sun into
; its map, lib/gpu/shadows.inc, a vertex shader: each of its instances, as
; ./turret_vertex.shader has them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")
(import "lib/gpu/shaders/quat.shader")

(definput :mat4 model)
(definput :float drop 0.0)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)
(definstance :vec4 at turn size start own)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq l (- (+ (:xyz at) (quat-turn turn (* (:xyz position) (:xyz size)))) (vec3 0.0 drop 0.0))
		p (shadow-at (:xyz (* model (vec4 l 1.0)))))
	(setq cast_depth (:z p))
	(shadow-cast p))
