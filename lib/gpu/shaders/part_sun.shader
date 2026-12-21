;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A part placed by its matrix drawn from the sun into its map,
; lib/gpu/sun.inc, a vertex shader: the mesh of a thing, a corner where
; it is, 1, and its normal, placed by its matrix, model, and seen by the
; sun's lens, (sun-lens). It goes with lib/gpu/shaders/sun_depth.shader.
; Trench's turrets, fighters, rocks and catwalks, Fleet's station.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;where the part is, and the sun's lens
(definput :mat4 model sun_lens)

(defattr :vec4 position)
(defattr :vec3 normal)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (* sun_lens (* model position)))
	(setq sun_depth (:z at))
	at)
