;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The road, a vertex shader, for road_lit.shader.
;
; A vertex of a piece of the road, chunk.inc, where it is in the
; world, its normal, how far along the road and across it, and 1 for
; the concrete of a bridge. The pixel shader is handed those, and how
; far into the haze it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

(definput lens :mat4)
(definput eye :vec3)

(defattr position :vec4)
(defattr normal :vec3)
(defattr mark :vec3)

(defvarying place :vec3)
(defvarying facing :vec3)
(defvarying marks :vec3)
(defvarying fade :float)

(defun main :vec4 ()
	(setq place (:xyz position) facing normal marks mark
		fade (ease haze_near haze_far (length (- place eye))))
	(* lens position))
