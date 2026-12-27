;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Robots, anything made of boxes, a vertex shader: a piece of a course, the
; ground, ./course.inc's (boxes-verts), and looked up in the light's map,
; lib/gpu/sun.inc. mark is what a corner is made of and where on its face it
; is, metres. Its instance is where it is, how much higher it is made, how it is
; turned, a quaternion, x y z w, and the lamps by it, (boxes-row), so all of a
; ground is one draw.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")
(import "lib/gpu/shaders/sun_place.shader")

(definput :mat4 lens sun_lens)
(definput :float sun_push)

(defattr :vec3 position normal mark across)
(definstance :vec4 stands turn)
;the lamps that light it, (lamps-row)
(definstance :vec4 by_lamp0 by_lamp1 by_lamp2 by_lamp3)
(definstance :vec3 by_tone0 by_tone1 by_tone2 by_tone3)

(defvarying :vec3 place facing made sun_at along_u)
(defvarying :vec4 lamp0 lamp1 lamp2 lamp3)
(defvarying :vec3 tone0 tone1 tone2 tone3)

(defun main :vec4 ()
	(defq at (+ (:xyz stands) (quat-turn turn (vec3 (:x position) (* (:y position) (:w stands)) (:z position)))))
	(setq place at made mark along_u (quat-turn turn across) facing (quat-turn turn normal)
		sun_at (:xyz (* sun_lens (sun-place place (normalize facing) sun_push))))
	(setq lamp0 by_lamp0 lamp1 by_lamp1 lamp2 by_lamp2 lamp3 by_lamp3 tone0 by_tone0 tone1 by_tone1 tone2 by_tone2 tone3 by_tone3)
	(* lens (vec4 at 1.0)))
