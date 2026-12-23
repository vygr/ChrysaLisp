;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a battery's house or guns drawn from the sun into its map,
; lib/gpu/sun.inc, a vertex shader: each of its instances, as
; ./battery_vertex.shader has them, seen by the sun's lens, (sun-lens),
; what is nearer the sun than the map flattened onto its near face, as
; ./station_sun.shader. It goes with lib/gpu/shaders/sun_depth.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")

(definput :mat4 sun_lens)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)
(definstance :vec4 at turn)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq p (* sun_lens (vec4 (+ (:xyz at) (quat-turn turn (* (:xyz position) (:w at)))) 1.0)))
	(setq sun_depth (:z p))
	(vec4 (:x p) (:y p) (max (:z p) 0.01) (:w p)))
