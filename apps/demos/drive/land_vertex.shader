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
(definput lens :mat4)
(definput eye :vec3)
;how far off, across the land, a vertex begins to be brought to the
;level up, and is all of it
(definput morph :vec2)

(defattr position :vec4)
(defattr normal :vec3)
(defattr paint :vec2)
(defattr coarse :vec4)

(defvarying place :vec3)
(defvarying facing :vec3)
(defvarying marks :vec2)
(defvarying fade :float)

(defun main :vec4 ()
	(defq off (length (- (:xz position) (:xz eye)))
		blend (min 1.0 (max 0.0 (/ (- off (:x morph)) (- (:y morph) (:x morph)))))
		at (vec4 (:x position) (mix (:y position) (:x coarse) blend) (:z position) 1.0))
	(setq place (:xyz at) facing (normalize (mix normal (:yzw coarse) blend)) marks paint
		fade (ease haze_near haze_far (length (- place eye))))
	(* lens at))
