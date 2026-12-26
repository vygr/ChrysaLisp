;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Robots, anything made of boxes in the light's map, a vertex shader, for
; lib/gpu/shaders/sun_depth.shader, lib/gpu/sun.inc: a corner as
; ./robot_vertex.shader has it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 model sun_lens)

(defattr :vec3 position normal mark across)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (* sun_lens model (vec4 position 1.0)))
	(setq sun_depth (:z at))
	at)
