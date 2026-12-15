;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, a part placed by its matrix drawn from the sun into its map, a
; vertex shader. It goes with lib/gpu/shaders/sun_depth.shader, as
; trench_sun.shader does for the chunks, whose corners are where they are.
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
