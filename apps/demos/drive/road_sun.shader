;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The road in the sun's map, a vertex shader, for
; lib/gpu/shaders/sun_depth.shader, lib/gpu/sun.inc: a vertex of a piece
; of the road, its bridges and tunnels, as road_vertex.shader has it,
; where it is in the sun's view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 sun_lens)

(defattr :vec4 position)
(defattr :vec3 normal mark)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (* sun_lens position))
	(setq sun_depth (:z at))
	at)
