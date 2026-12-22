;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of the station drawn from the sun into its map,
; lib/gpu/sun.inc, a vertex shader: its mesh, ./station.inc, as
; ./station_vertex.shader has it, placed by its matrix and seen by the
; sun's lens, (sun-lens), what is nearer the sun than the map flattened
; onto its near face, so it still shades all of the map however far it
; is: a hundredth of its depth in from the face, where on exactly the
; face the GPU drew none of it; its place there, so none of it is cut
; off, but its depth as it is, each pixel's put on the face by
; lib/gpu/shaders/sun_depth.shader, so a long part, a spoke from in
; front of the map to behind it, is as deep as it is all along it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 model sun_lens)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (* sun_lens (* model position)))
	(setq sun_depth (:z at))
	(vec4 (:x at) (:y at) (max (:z at) 0.01) (:w at)))
