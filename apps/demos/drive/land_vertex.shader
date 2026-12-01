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

;how the world is seen, and where from
(definput :mat4 lens)
(definput :vec3 eye)
;how far off, across the land, a vertex begins to be brought to the
;level up, and is all of it
(definput :vec2 morph)
;the sun's view, lib/gpu/sun.inc
(definput :mat4 sun_lens)
;how far out from a face, along its normal, the sun's map is looked up,
;a pixel and a half of it, so a face slanted along the light does not
;fall into its own place in the map, stripes of shade that ripple as the
;sun moves
(definput :float sun_push 0.0)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec2 paint)
(defattr :vec4 coarse)

(defvarying :vec3 place facing)
(defvarying :vec2 marks)
(defvarying :float fade)
(defvarying :vec3 sun_at)

(defun main :vec4 ()
	(defq off (length (- (:xz position) (:xz eye)))
		blend (min 1.0 (max 0.0 (/ (- off (:x morph)) (- (:y morph) (:x morph)))))
		at (vec4 (:x position) (mix (:y position) (:x coarse) blend) (:z position) 1.0))
	(setq place (:xyz at) facing (normalize (mix normal (:yzw coarse) blend)) marks paint
		;the sun's map is of the chunk as it is, not brought to the level
		;up: looked up where it was drawn, or a face brought lower than
		;it is would be in its own shade, a hill dark till near
		sun_at (:xyz (* sun_lens (vec4 (+ (:xyz position) (* normal sun_push)) 1.0)))
		fade (ease haze_near haze_far (length (- place eye))))
	(* lens at))
