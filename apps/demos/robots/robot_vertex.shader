;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Robots, anything made of boxes, a vertex shader: a piece of a course, the
; ground, a robot, ./course.inc's (boxes-verts), placed by model, and looked
; up in the light's map, lib/gpu/sun.inc. mark is what a corner is made of
; and where on its face it is, metres.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun_place.shader")

(definput :mat4 model lens sun_lens)
(definput :float sun_push)

(defattr :vec3 position normal mark across)

(defvarying :vec3 place facing made sun_at along_u)

(defun main :vec4 ()
	(defq at (* model (vec4 position 1.0)))
	(setq place (:xyz at) made mark along_u (:xyz (* model (vec4 across 0.0)))
		facing (:xyz (* model (vec4 normal 0.0)))
		sun_at (:xyz (* sun_lens (sun-place place (normalize facing) sun_push))))
	(* lens at))
