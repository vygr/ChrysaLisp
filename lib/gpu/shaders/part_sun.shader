;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A part placed by its matrix in a map of the shade, lib/gpu/shadows.inc, a
; vertex shader: the mesh of a thing, a corner where it is, 1, and its
; normal, placed by its matrix, model. It goes with ./shadow_depth.shader.
; Trench's turrets, fighters, rocks and catwalks.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")

;where the part is
(definput :mat4 model)

(defattr :vec4 position)
(defattr :vec3 normal)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq at (shadow-at (:xyz (* model position))))
	(setq cast_depth (:z at))
	(shadow-cast at))
