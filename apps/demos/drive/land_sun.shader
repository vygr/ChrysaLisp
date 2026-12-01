;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The land in the sun's map, a vertex shader, for
; lib/gpu/shaders/sun_depth.shader, lib/gpu/sun.inc: a vertex of a chunk
; of land, as land_vertex.shader has it, where it is in the sun's view.
; The map is near the eye, where a chunk is not yet brought to the level
; up, so a vertex is where it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 sun_lens)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec2 paint)
(defattr :vec4 coarse)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (* sun_lens position))
	(setq sun_depth (:z at))
	at)
