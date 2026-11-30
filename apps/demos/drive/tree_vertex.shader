;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trees, a vertex shader, for tree_lit.shader.
;
; A vertex of a chunk's trees, trees.inc, where it is in the world,
; its normal, and its paint, the tree's tint for its crown and 2 and
; more for its trunk. The pixel shader is handed those, and how far
; into the haze it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

(definput lens :mat4)
(definput eye :vec3)

(defattr position :vec4)
(defattr normal :vec3)
(defattr paint :float)

(defvarying place :vec3)
(defvarying facing :vec3)
(defvarying tint :float)
(defvarying fade :float)

(defun main :vec4 ()
	(setq place (:xyz position) facing normal tint paint
		fade (ease haze_near haze_far (length (- place eye))))
	(* lens position))
