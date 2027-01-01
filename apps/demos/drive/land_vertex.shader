;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The land, a vertex shader, for land_lit.shader.
;
; A vertex of a chunk of land, chunk.inc, where it is in the world,
; its normal, and how much it is gravel and verge. The pixel shader is
; handed those, and how far into the haze it is. Between how far off
; morph says, it is brought from its own height and normal to those
; of the chunk a level up there, coarse, so the chunk is the same as
; that one by where the two change places, and none changes at once.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")
(import "apps/demos/drive/land_morph.shader")

;how the world is seen; and where it is seen from
(definput :mat4 lens)
(definput :vec3 eye)
;the eye the wide map of the shade was drawn from, the land in it brought to the
;level up as seen from there, land_sun.shader
(definput :vec3 shade_eye)
;how far off, across the land, a vertex begins to be brought to the
;level up, and is all of it
(definput :vec2 morph)
;past the trees, the land eased flat, from how far to how far across the
;land, at the track's mean height, so the horizon is where a flat land's
;is: none but the haze sees what it loses
(definput :float flat_from 1000000000.0)
(definput :float flat_to 2000000000.0)
(definput :float flat_y 0.0)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec2 paint)
(defattr :vec4 coarse)

(defvarying :vec3 place facing shade_at)
(defvarying :vec2 marks)
(defvarying :float fade)

(defun main :vec4 ()
	(defq blend (morph-blend position eye morph) level (morph-flat position eye flat_from flat_to)
		at (morph-place position coarse blend level flat_y)
		;as the wide map of the shade has it, brought to the level up as seen from the
		;eye it was drawn from, so it is looked up where it was drawn and a
		;chunk changing level changes no shade
		shade_blend (morph-blend position shade_eye morph) shade_level (morph-flat position shade_eye flat_from flat_to))
	(setq place (:xyz at) facing (morph-facing normal coarse blend level) marks paint
		shade_at (:xyz (morph-place position coarse shade_blend shade_level flat_y))
		fade (ease haze_near haze_far (length (- place eye))))
	(* lens at))
