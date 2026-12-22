;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of a turret that is live in a wreck, ./turret.inc, a
; vertex shader for ./station_lit.shader: a shape as
; ./battery_vertex.shader has them, each placed by its instance as
; lib/wreck/ keeps it, turned, then so large, its panels with it, in the
; frame of the wreck, then by model in the world.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")
(import "lib/gpu/shaders/sun_place.shader")

(defreversed)

(definput :mat4 model lens sun_lens close_lens)
(definput :float sun_push 0.0)
(definput :float close_push 0.0)
(definput :float drop 0.0)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)
(definstance :vec4 at turn size start own)

(defvarying :vec3 place facing marks sun_at close_at way)

(defun main :vec4 ()
	(defq p (- (+ (:xyz at) (quat-turn turn (* (:xyz position) (:x size)))) (vec3 0.0 drop 0.0))
		world (:xyz (* model (vec4 p 1.0))) n (:xyz (* model (vec4 (quat-turn turn normal) 0.0))) out (normalize n))
	(setq place world facing n marks (vec3 (* (:x mark) (:x size)) (* (:y mark) (:x size)) (:z mark))
		way (:xyz (* model (vec4 (quat-turn turn tangent) 0.0)))
		sun_at (:xyz (* sun_lens (sun-place world out sun_push)))
		close_at (:xyz (* close_lens (sun-place world out close_push))))
	(* lens (vec4 world 1.0)))
