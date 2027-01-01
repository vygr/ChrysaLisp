;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, anything of a level in the light's map, a vertex shader, for
; lib/gpu/shaders/shadow_depth.shader, lib/gpu/shadows.inc: a corner as
; ./level_vertex.shader has it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")

(definput :mat4 model)

(defattr :vec3 position normal mark)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq at (shadow-at (:xyz (* model (vec4 position 1.0)))))
	(setq cast_depth (:z at))
	(shadow-cast at))
