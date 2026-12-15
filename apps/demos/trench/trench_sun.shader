;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, the trench and the station in the sun's map, a vertex shader,
; for lib/gpu/shaders/sun_depth.shader, lib/gpu/sun.inc: a corner of a
; chunk, a spoke's shaft or the hub, as trench_vertex.shader has it,
; where it is in the sun's view, moved by shift as there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 sun_lens)
(definput :vec3 shift)

(defattr :vec4 position)
(defattr :vec3 normal mark)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (* sun_lens (vec4 (+ (:xyz position) shift) 1.0)))
	(setq sun_depth (:z at))
	at)
