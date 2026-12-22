;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a battery's house or guns, ./battery.inc, a vertex shader for
; ./station_lit.shader, as ./station_vertex.shader, each of its
; instances, (battery-insts), where it is and its turn, x y z w, so
; every battery's of one mesh is one draw.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")

(defreversed)

(definput :mat4 lens sun_lens)
(definput :float sun_push 0.0)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)
(definstance :vec4 at turn)

(defvarying :vec3 place facing marks sun_at way)

(defun main :vec4 ()
	(defq world (+ (:xyz at) (quat-turn turn (:xyz position))) n (quat-turn turn normal))
	(setq place world facing n marks mark way (quat-turn turn tangent)
		sun_at (:xyz (* sun_lens (vec4 (+ world (* (normalize n) sun_push)) 1.0))))
	(* lens (vec4 world 1.0)))
