;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The droid, its vertex shader: a corner of a mesh of ./droid.inc, where it
; is in the world and on its part, and what it is made of there. Its instance
; is a bone, (droid-instances): where it is, how long it is made along its z,
; how it is turned, a quaternion, x y z w, and then what is the same for all of a
; robot, its lamps and its paint, so those of all robots of a kind are one draw.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")
(import "lib/gpu/shaders/sun_place.shader")

(definput :mat4 lens sun_lens)
(definput :float sun_push)

;the last is not used, it is there for the corners to be the course's size
(defattr :vec3 position normal mark spare)
(definstance :vec4 stands turn)
;the lamps that light it, (lamps-row)
(definstance :vec4 by_lamp0 by_lamp1 by_lamp2 by_lamp3)
(definstance :vec3 by_tone0 by_tone1 by_tone2 by_tone3)
;its paint, how its eye glows and how wide that is, (look-row)
(definstance :vec3 by_coat)
(definstance :vec4 by_eye)

(defvarying :vec3 place facing made sun_at stood ahead)
(defvarying :vec4 lamp0 lamp1 lamp2 lamp3)
(defvarying :vec3 tone0 tone1 tone2 tone3)
(defvarying :vec3 coat_tint)
;how its eye glows, and how wide it is
(defvarying :vec4 eye_look)

(defun main :vec4 ()
	(defq at (+ (:xyz stands) (quat-turn turn (vec3 (:x position) (:y position) (* (:z position) (:w stands))))))
	(setq place at made mark stood position
		facing (quat-turn turn normal) ahead (quat-turn turn (vec3 0.0 0.0 1.0))
		sun_at (:xyz (* sun_lens (sun-place place (normalize facing) sun_push))))
	(setq lamp0 by_lamp0 lamp1 by_lamp1 lamp2 by_lamp2 lamp3 by_lamp3 tone0 by_tone0 tone1 by_tone1 tone2 by_tone2 tone3 by_tone3)
	(setq coat_tint by_coat eye_look by_eye)
	(* lens (vec4 at 1.0)))
