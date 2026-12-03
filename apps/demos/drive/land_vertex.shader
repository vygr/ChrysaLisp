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

;how the world is seen, and the sun's view, lib/gpu/sun.inc; and where
;it is seen from
(definput :mat4 lens sun_lens)
(definput :vec3 eye)
;how far off, across the land, a vertex begins to be brought to the
;level up, and is all of it
(definput :vec2 morph)
;how far out from a face, along its normal, the sun's map is looked up,
;a pixel and a half of it, so a face slanted along the light does not
;fall into its own place in the map, stripes of shade that ripple as the
;sun moves
(definput :float sun_push 0.0)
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

(defvarying :vec3 place facing sun_at)
(defvarying :vec2 marks)
(defvarying :float fade)

(defun main :vec4 ()
	(defq off (length (- (:xz position) (:xz eye)))
		blend (min 1.0 (max 0.0 (/ (- off (:x morph)) (- (:y morph) (:x morph)))))
		level (ease flat_from flat_to off)
		at (vec4 (:x position) (mix (mix (:y position) (:x coarse) blend) flat_y level) (:z position) 1.0))
	(setq place (:xyz at) facing (normalize (mix (mix normal (:yzw coarse) blend) (vec3 0.0 1.0 0.0) level)) marks paint
		;the sun's map is of the chunk as it is, not brought to the level
		;up: looked up where it was drawn, or a face brought lower than
		;it is would be in its own shade, a hill dark till near
		sun_at (:xyz (* sun_lens (vec4 (+ (:xyz position) (* normal sun_push)) 1.0)))
		fade (ease haze_near haze_far (length (- place eye))))
	(* lens at))
