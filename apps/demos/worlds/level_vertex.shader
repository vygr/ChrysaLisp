;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, anything of a level, a vertex shader: its floor, its walls and
; what is on them, ./shape.inc's meshes, placed by model, and looked up in
; the light's map, lib/gpu/sun.inc. mark is what a corner is part of, how
; much of the light from all round reaches it, and which way its grain
; runs, ./theme.shader's skin.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun_place.shader")

(definput :mat4 model lens sun_lens)
(definput :float sun_push)

(defattr :vec3 position normal mark)

(defvarying :vec3 place facing local skin sun_at)

(defun main :vec4 ()
	(defq at (* model (vec4 position 1.0)))
	(setq place (:xyz at) local position skin mark
		facing (:xyz (* model (vec4 normal 0.0)))
		sun_at (:xyz (* sun_lens (sun-place place (normalize facing) sun_push))))
	(* lens at))
