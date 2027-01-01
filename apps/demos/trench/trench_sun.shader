;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, the trench and the station in a map of the shade, a vertex
; shader, for lib/gpu/shaders/shadow_depth.shader, lib/gpu/shadows.inc: a
; corner of a chunk, a spoke's shaft or the hub, as trench_vertex.shader
; has it, where it is in the sun's view, moved by shift as there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")

(definput :vec3 shift)

(defattr :vec4 position)
(defattr :vec3 normal mark)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq at (shadow-at (+ (:xyz position) shift)))
	(setq cast_depth (:z at))
	(shadow-cast at))
