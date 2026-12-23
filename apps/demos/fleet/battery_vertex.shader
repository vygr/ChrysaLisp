;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a battery's house or guns, ./battery.inc, a vertex shader for
; ./station_lit.shader, as ./station_vertex.shader, each of its
; instances, (battery-insts), where it is, how big, and its turn, x y z w, so
; every battery's of one mesh is one draw.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")
(import "lib/gpu/shaders/sun_place.shader")

(defreversed)

(definput :mat4 lens sun_lens close_lens)
(definput :float sun_push 0.0)
(definput :float close_push 0.0)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)
(definstance :vec4 at turn)

(defvarying :vec3 place facing marks sun_at close_at way)

(defun main :vec4 ()
	(defq world (+ (:xyz at) (quat-turn turn (* (:xyz position) (:w at)))) n (quat-turn turn normal) out (normalize n))
	(setq place world facing n marks mark way (quat-turn turn tangent)
		sun_at (:xyz (* sun_lens (sun-place world out sun_push)))
		close_at (:xyz (* close_lens (sun-place world out close_push))))
	(* lens (vec4 world 1.0)))
