;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive's trees: a few kinds, each a field, made a mesh by (Mesh-iso) at
; a few levels of detail, its crown green and its trunk a six sided post,
; in the cube -1 to 1, its foot at -1; each vertex of a level's crown
; with its place and normal on the crown a level coarser, the nearest of
; its surface, lib/mesh/morph.inc, for the vertex shader to bring it to
; that shape as the chunk nears the one a level up, so none pops as they
; change places. A chunk's trees are of the kinds, each a list of where
; each tree is, its size, turn, tint and kind, its instances, and its
; kind's mesh at the chunk's level is drawn as each of them,
; tree_vertex.shader, moved, turned and sized there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/mesh/surface.inc")
(import "lib/mesh/mesh.inc")
(import "lib/mesh/morph.inc")
(import "lib/math/scene.inc")
(import "lib/gpu/vp.inc")

;the kinds, and how many
(enums +tree 0
	(enum conifer broadleaf poplar bush))
(defq +tree_kinds 4
	;a vertex of a kind's mesh: x y z, its normal, 0 for the crown or 1 for
	;the trunk, one more, and its place and normal a level coarser; a tree,
	;an instance of its kind's mesh: x y z, its size, the cosine and sine
	;of its turn, its tint, its kind, how wide it is of its height, and how
	;far it leans across of up, x and z
	+tree_unit 14 +tree_place 11)

;module
(env-push)

;the conifer's tiers, how many, its crown's width at its foot, where its
;crown starts and how much a tier draws in at its top; the broadleaf's
;crown, balls run together, their blend and how lumpy it is; the
;poplar's crown, an egg, how wide and how tall; how big each kind's
;field is, of the levels of detail, odd, so a sample is on the tree's
;axis and a thin top is not lost between samples; and its trunk, how
;tall of the cube, into its crown, and how thick, none for the bush,
;a broadleaf's crown on the land; and how many sides a trunk has, of
;the levels of detail
(defq +conifer_tiers (n2d 4) +conifer_wide (n2d 0.5) +conifer_foot (n2d -0.75) +conifer_draw (n2d 0.3)
	+crown_balls ''((0 0.3 0 0.45) (0.3 0.15 0.1 0.32) (-0.25 0.2 -0.2 0.33) (0.05 0.5 -0.25 0.3) (-0.1 0.0 0.3 0.3))
	+crown_blend (n2d 0.15) +crown_lumps (n2d 0.04) +crown_lump_size (n2d 9)
	+poplar_wide (n2d 0.24) +poplar_tall (n2d 0.62) +poplar_mid (n2d 0.2)
	+tree_sizes ''(13 5 3)
	+trunk_tops ''(-0.6 -0.05 -0.25 -1) +trunk_wide ''(0.07 0.09 0.06 0) +trunk_sides ''(6 6 3)
	;a cone's distance less across its slope; a trunk's foot, well under
	;the land, so it meets the land of a coarser chunk, lower in a dip
	+conifer_slant (n2d 0.85) +trunk_foot (n2f -1.4)
	;how high any crown reaches, well inside the cube, whose field is sampled
	;a step short of its faces, and would cut off a top that reached them
	+crown_top (n2d 0.82))

(defclass Iso-conifer (size) (Iso-field size)
	; (Iso-conifer size) -> iso
	;a cone in tiers, each drawn in at its top

	(defmethod :field (x y z)
		; (. iso :field x y z) -> double
		(defq h (max +double_0 (min +double_1 (/ (- y +conifer_foot) (- +crown_top +conifer_foot))))
			tier (* h +conifer_tiers) tier (- tier (floor tier))
			r (* +conifer_wide (- +double_1 h) (- +double_1 (* +conifer_draw tier))))
		(max (* (- (iso-len2 x z) r) +conifer_slant) (- +conifer_foot y) (- y +crown_top))))

(defclass Iso-crown (size) (Iso-field size)
	; (Iso-crown size) -> iso
	;a broadleaf's crown, balls run together, a little lumpy

	(defmethod :field (x y z)
		; (. iso :field x y z) -> double
		(defq d +double_1)
		(each (lambda ((bx by bz br))
				(setq d (iso-smooth-min d (- (iso-len3 (- x (n2d bx)) (- y (n2d by)) (- z (n2d bz))) (n2d br)) +crown_blend)))
			+crown_balls)
		(+ d (* +crown_lumps (sin (* x +crown_lump_size)) (sin (* y +crown_lump_size)) (sin (* z +crown_lump_size))))))

(defclass Iso-poplar (size) (Iso-field size)
	; (Iso-poplar size) -> iso
	;a poplar's crown, a tall thin egg

	(defmethod :field (x y z)
		; (. iso :field x y z) -> double
		(* (- (iso-len3 (/ x +poplar_wide) (/ (- y +poplar_mid) +poplar_tall) (/ z +poplar_wide)) +double_1) +poplar_wide)))

(defun tree-crown (kind size)
	; (tree-crown kind size) -> iso
	(case kind
		(+tree_conifer (Iso-conifer size))
		(+tree_broadleaf (Iso-crown size))
		(+tree_poplar (Iso-poplar size))
		;a bush is a broadleaf's crown, with no trunk
		(:t (Iso-crown size))))

(defun crown-corners (kind fine)
	; (crown-corners kind fine) -> floats
	;a kind's crown at a level of detail, its triangles' corners, each x y
	;z w and a normal, seven
	(push (floats) (mesh-corners-smooth (Mesh-iso (tree-crown kind (elem-get +tree_sizes fine)) +double_0))))

(defun tree-unit (kind fine)
	; (tree-unit kind fine) -> floats
	;the mesh of a kind at a level of detail, 0 the finest: its crown, a
	;vertex x y z, its normal, 0 and 0, and its place and normal on the
	;crown a level coarser, the same at the coarsest; and its trunk, a post
	;of so many sides from its foot into its crown, 1 and 0, the same at
	;every level
	(defq crown (mesh-morph (crown-corners kind fine)
			(if (< fine (dec (length +tree_sizes))) (crown-corners kind (inc fine))))
		out (floats) top (n2f (elem-get +trunk_tops kind)) r (n2f (elem-get +trunk_wide kind)) part (floats +float_0 +float_0))
	;the crown's corners, lib/mesh/morph.inc, x y z w, a normal and their
	;place and normal on the coarser crown, w left out
	(each! (lambda ()
			(defq at (* (!) 13))
			(push out (slice crown at (+ at 3)) (slice crown (+ at 4) (+ at 7)) part (slice crown (+ at 7) (+ at 13))))
		'() 0 (/ (length crown) 13))
	(when (> r +float_0)
		(defq foot +trunk_foot sides (map! (lambda ()
				(defq a (/ (* +double_2pi (n2d (!))) (n2d (elem-get +trunk_sides fine))))
				(list (n2f (cos a)) (n2f (sin a)))) '() 0 (elem-get +trunk_sides fine)))
		(each (lambda ((ca sa) (cb sb))
				(defq nx (+ ca cb) nz (+ sa sb) k (n2f (recip (sqrt (n2d (+ (* nx nx) (* nz nz))))))
					nx (* nx k) nz (* nz k))
				(each (lambda ((c s y))
						(push out (* c r) y (* s r) nx +float_0 nz +float_1 +float_0 (* c r) y (* s r) nx +float_0 nz))
					(list (list ca sa foot) (list cb sb foot) (list cb sb top)
						(list ca sa foot) (list cb sb top) (list ca sa top))))
			sides (cat (rest sides) (list (first sides)))))
	out)

;module
(export-symbols '(tree-unit))
(export-classes '(Iso-conifer Iso-crown Iso-poplar))
(env-pop)
