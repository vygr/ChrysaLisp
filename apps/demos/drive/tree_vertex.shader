;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trees, a vertex shader, for tree_lit.shader.
;
; A vertex of a chunk's trees, trees.inc, where it is in the world,
; its normal, and its paint, the tree's tint for its crown, 2 and more
; for its trunk, and less than -1 for its shadow: a disc at its foot,
; cast away from the light, the further the lower the light and the
; taller the tree, its normal's up the tree's size, a little over the
; land. The pixel shader is handed those, and how far into the haze it
; is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

(definput lens :mat4)
(definput eye :vec3)
;the way to the light, the sun's or the moon's
(definput sun :vec3)

(defattr position :vec4)
(defattr normal :vec3)
(defattr paint :float)

(defvarying place :vec3)
(defvarying facing :vec3)
(defvarying tint :float)
(defvarying fade :float)

;how far a shadow is cast at most, of a tree's size, how low the light is
;taken to be at least, and how far over the land the disc is
(defconst cast_most 3.0)
(defconst light_least 0.3)
(defconst lift 0.4)

(defun main :vec4 ()
	(setq place (:xyz position) facing normal tint paint)
	(when (< paint -0.5)
		(defq k (:y normal) way (/ (:xz sun) (max (:y sun) light_least)) shift (* way (- k)))
		(if (> (length shift) (* k cast_most)) (setq shift (* (normalize shift) (* k cast_most))))
		(setq place (+ place (vec3 (:x shift) lift (:y shift)))))
	(setq fade (ease haze_near haze_far (length (- place eye))))
	(* lens (vec4 place 1.0)))
