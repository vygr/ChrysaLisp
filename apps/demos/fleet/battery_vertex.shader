;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a battery's house or guns, ./battery.inc, a vertex shader for
; ./station_lit.shader, as ./station_vertex.shader, each of its
; instances, (battery-insts), where it is, how big, and its turn, x y z w, so
; every battery's of one mesh is one draw.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")

(defreversed)

(definput :mat4 lens)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)
(definstance :vec4 at turn)

(defvarying :vec3 place facing marks way)

(defun main :vec4 ()
	(defq world (+ (:xyz at) (quat-turn turn (* (:xyz position) (:w at)))) n (quat-turn turn normal))
	(setq place world facing n marks mark way (quat-turn turn tangent))
	(* lens (vec4 world 1.0)))
