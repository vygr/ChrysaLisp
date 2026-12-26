;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The droid, its vertex shader: a corner of a mesh of ./droid.inc, where it
; is in the world and on its part, and what it is made of there. Its instance
; is a bone, (droid-instances): where it is, how long it is made along its z,
; and how it is turned, a quaternion, x y z w.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")
(import "lib/gpu/shaders/sun_place.shader")

(definput :mat4 lens sun_lens)
(definput :float sun_push)

;the last is not used, it is there for the corners to be the course's size
(defattr :vec3 position normal mark spare)
(definstance :vec4 stands turn)

(defvarying :vec3 place facing made sun_at stood ahead)

(defun main :vec4 ()
	(defq at (+ (:xyz stands) (quat-turn turn (vec3 (:x position) (:y position) (* (:z position) (:w stands))))))
	(setq place at made mark stood position
		facing (quat-turn turn normal) ahead (quat-turn turn (vec3 0.0 0.0 1.0))
		sun_at (:xyz (* sun_lens (sun-place place (normalize facing) sun_push))))
	(* lens (vec4 at 1.0)))
