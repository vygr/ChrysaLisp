;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of the station drawn from the sun into its map,
; lib/gpu/shadows.inc, a vertex shader: its mesh, ./station.inc, as
; ./station_vertex.shader has it, placed by its matrix and seen by the
; sun's lens, (shadow-lens), what is nearer the sun than the map flattened
; onto its near face, so it still shades all of the map however far it
; is: a hundredth of its depth in from the face, where on exactly the
; face the GPU drew none of it; its place there, so none of it is cut
; off, but its depth as it is, each pixel's put on the face by
; lib/gpu/shaders/shadow_depth.shader, so a long part, a spoke from in
; front of the map to behind it, is as deep as it is all along it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")

(definput :mat4 model)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq at (shadow-at (:xyz (* model position))))
	(setq cast_depth (:z at))
	(shadow-cast at))
