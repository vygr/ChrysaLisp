;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of a turret that is live in a wreck drawn from the sun into
; its map, lib/gpu/sun.inc, a vertex shader: each of its instances, as
; ./turret_vertex.shader has them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")

(definput :mat4 model sun_lens)
(definput :float drop 0.0)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)
(definstance :vec4 at turn size start own)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq l (- (+ (:xyz at) (quat-turn turn (* (:xyz position) (:xyz size)))) (vec3 0.0 drop 0.0))
		p (* sun_lens (* model (vec4 l 1.0))))
	(setq sun_depth (:z p))
	(vec4 (:x p) (:y p) (max (:z p) 0.01) (:w p)))
