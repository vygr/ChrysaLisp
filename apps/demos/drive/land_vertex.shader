;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The land, a vertex shader, for land_lit.shader.
;
; A vertex of a chunk of land, chunk.inc, where it is in the world,
; its normal, and how much it is gravel and verge. The pixel shader is
; handed those, and how far into the haze it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

;how the world is seen, and where from
(definput lens :mat4)
(definput eye :vec3)

(defattr position :vec4)
(defattr normal :vec3)
(defattr paint :vec2)

(defvarying place :vec3)
(defvarying facing :vec3)
(defvarying marks :vec2)
(defvarying fade :float)

(defun main :vec4 ()
	(setq place (:xyz position) facing normal marks paint
		fade (ease haze_near haze_far (length (- place eye))))
	(* lens position))
