;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Robots, anything made of boxes in the light's map, a vertex shader, for
; lib/gpu/shaders/shadow_depth.shader, lib/gpu/shadows.inc: a corner as
; ./robot_vertex.shader has it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")
(import "lib/gpu/shaders/quat.shader")

(defattr :vec3 position normal mark across)
(definstance :vec4 stands turn)
;not used here, an instance is the same for both
(definstance :vec4 by_lamp0 by_lamp1 by_lamp2 by_lamp3)
(definstance :vec3 by_tone0 by_tone1 by_tone2 by_tone3)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq at (shadow-at (+ (:xyz stands) (quat-turn turn (vec3 (:x position) (* (:y position) (:w stands)) (:z position))))))
	(setq cast_depth (:z at))
	(shadow-cast at))
