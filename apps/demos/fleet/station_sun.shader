;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of the station drawn from the sun into its map,
; lib/gpu/sun.inc, a vertex shader: its mesh, ./station.inc, as
; ./station_vertex.shader has it, placed by its matrix and seen by the
; sun's lens, (sun-lens), what is nearer the sun than the map flattened
; onto its near face, so it still shades all of the map however far it
; is. It goes with lib/gpu/shaders/sun_depth.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 model sun_lens)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (* sun_lens (* model position)) z (max (:z at) 0.0))
	(setq sun_depth z)
	(vec4 (:x at) (:y at) z (:w at)))
