;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The land in the sun's map, a vertex shader, for
; lib/gpu/shaders/sun_depth.shader, lib/gpu/sun.inc: a vertex of a chunk
; of land, as land_vertex.shader has it, where it is in the sun's view:
; brought to the level up and eased flat as seen from eye, the eye the
; map is drawn from, land_morph.shader, so a chunk changing level for
; one of its finer ones changes no shade.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/land_morph.shader")

(definput :mat4 sun_lens)
(definput :vec3 eye)
(definput :vec2 morph)
(definput :float flat_from 1000000000.0)
(definput :float flat_to 2000000000.0)
(definput :float flat_y 0.0)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec2 paint)
(defattr :vec4 coarse)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (* sun_lens (morph-place position coarse (morph-blend position eye morph) (morph-flat position eye flat_from flat_to) flat_y)))
	(setq sun_depth (:z at))
	at)
