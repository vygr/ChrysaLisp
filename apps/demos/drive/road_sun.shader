;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The road in a map of the shade, a vertex shader, for
; lib/gpu/shaders/shadow_depth.shader, lib/gpu/shadows.inc: a vertex of a piece
; of the road, its bridges and tunnels, as road_vertex.shader has it,
; where it is in the sun's view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")

(defattr :vec4 position)
(defattr :vec3 normal mark)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq at (shadow-at (:xyz position)))
	(setq cast_depth (:z at))
	(shadow-cast at))
