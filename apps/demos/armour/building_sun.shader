;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the city's buildings in a map of the light, a vertex shader,
; for lib/gpu/shaders/sun_depth.shader, lib/gpu/sun.inc: a corner where
; it is in the light's view, (sun-lens), and its depth there. A building
; seen far off is let go inside the hole where the near objects are, as
; building_vertex.shader lets it go, so the one there casts its shade
; and not both.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 sun_lens)
(definput :vec4 hole)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec4 mark)
(defattr :float away)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (:xyz position))
	;far off, 1, let go in the hole; of a building made live, 2, nowhere
	(if (> away 0.5) (if (< away 1.5)
		(if (> (:x at) (:x hole))
			(if (< (:x at) (:z hole))
				(if (> (:z at) (:y hole))
					(if (< (:z at) (:w hole))
						(setq at (vec3 0.0 -10000.0 0.0))))))))
	(defq p (* sun_lens (vec4 at 1.0)))
	(setq sun_depth (:z p))
	p)
