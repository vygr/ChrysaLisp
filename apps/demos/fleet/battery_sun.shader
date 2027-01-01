;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a battery's house or guns drawn from the sun into its map,
; lib/gpu/shadows.inc, a vertex shader: each of its instances, as
; ./battery_vertex.shader has them, seen by the sun's lens, (shadow-lens),
; what is nearer the sun than the map flattened onto its near face, as
; ./station_sun.shader. It goes with lib/gpu/shaders/shadow_depth.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")
(import "lib/gpu/shaders/quat.shader")

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)
(definstance :vec4 at turn)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq p (shadow-at (+ (:xyz at) (quat-turn turn (* (:xyz position) (:w at))))))
	(setq cast_depth (:z p))
	(shadow-cast p))
