;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of a turret that is live in a wreck, ./turret.inc, a
; vertex shader for ./station_lit.shader: a shape as
; ./battery_vertex.shader has them, each placed by its instance as
; lib/wreck/ keeps it, turned, then so large, its panels with it, in the
; frame of the wreck, then by model in the world.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")

(defreversed)

(definput :mat4 model lens)
(definput :float drop 0.0)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)
(definstance :vec4 at turn size start own)

(defvarying :vec3 place facing marks way)

(defun main :vec4 ()
	(defq p (- (+ (:xyz at) (quat-turn turn (* (:xyz position) (:x size)))) (vec3 0.0 drop 0.0))
		world (:xyz (* model (vec4 p 1.0))) n (:xyz (* model (vec4 (quat-turn turn normal) 0.0))))
	(setq place world facing n marks (vec3 (* (:x mark) (:x size)) (* (:y mark) (:x size)) (:z mark))
		way (:xyz (* model (vec4 (quat-turn turn tangent) 0.0))))
	(* lens (vec4 world 1.0)))
