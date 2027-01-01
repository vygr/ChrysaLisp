;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The road, a vertex shader, for road_lit.shader.
;
; A vertex of a piece of the road, chunk.inc, where it is in the
; world, its normal, how far along the road and across it, and its
; kind, kinds.inc. The pixel shader is handed those, how far
; into the haze it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

;how the world is seen; and where it is seen from
(definput :mat4 lens)
(definput :vec3 eye)

(defattr :vec4 position)
(defattr :vec3 normal mark)

(defvarying :vec3 place facing marks)
(defvarying :float fade)

(defun main :vec4 ()
	(setq place (:xyz position) facing normal marks mark
		fade (ease haze_near haze_far (length (- place eye))))
	(* lens position))
