;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trees, a vertex shader, for tree_lit.shader.
;
; A vertex of a chunk's trees, trees.inc, where it is in the world,
; its normal, its paint, the tree's tint for its crown and 2 and more
; for its trunk, and its place and normal on the tree a level coarser.
; Between how far off morph says, it is brought from its own to those,
; as the land under it is, land_vertex.shader, so a tree is the shape of
; the one that takes its place by where the two change places. The pixel
; shader is handed those, and how far into the haze it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

(definput lens :mat4)
(definput eye :vec3)
;how far off, across the land, a vertex begins to be brought to the
;level up, and is all of it
(definput morph :vec2)

(defattr position :vec4)
(defattr normal :vec3)
(defattr paint :float)
(defattr coarse :vec3)
(defattr coarse_normal :vec3)

(defvarying place :vec3)
(defvarying facing :vec3)
(defvarying tint :float)
(defvarying fade :float)

(defun main :vec4 ()
	(defq off (length (- (:xz position) (:xz eye)))
		blend (min 1.0 (max 0.0 (/ (- off (:x morph)) (- (:y morph) (:x morph)))))
		at (mix (:xyz position) coarse blend))
	(setq place at facing (normalize (mix normal coarse_normal blend)) tint paint
		fade (ease haze_near haze_far (length (- place eye))))
	(* lens (vec4 at 1.0)))
