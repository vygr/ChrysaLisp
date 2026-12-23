;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive's trees: a few kinds, each a field, a file of the shader language
; of its own, parts/, made a mesh by lib/mesh/field.inc on the GPU of the
; node at a few levels of detail, its crown green and its trunk a six sided post,
; in the cube -1 to 1, its foot at -1; each vertex of a level's crown
; with its place and normal on the crown a level coarser, the nearest of
; its surface, lib/mesh/morph.inc, for the vertex shader to bring it to
; that shape as the chunk nears the one a level up, so none pops as they
; change places. A chunk's trees are of the kinds, each a list of where
; each tree is, its size, turn, tint and kind, its instances, and its
; kind's mesh at the chunk's level is drawn as each of them,
; tree_vertex.shader, moved, turned and sized there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/mesh/field.inc")
(import "lib/mesh/mesh.inc")
(import "lib/mesh/morph.inc")
(import "lib/math/scene.inc")
(import "lib/gpu/vp.inc")

;the kinds, and how many
(enums +tree 0
	(enum conifer broadleaf poplar bush pine birch))
(defq +tree_kinds 6
	;a vertex of a kind's mesh: x y z, its normal, 0 for the crown or 1 for
	;the trunk, one more, and its place and normal a level coarser; a tree,
	;an instance of its kind's mesh: x y z, its size, the cosine and sine
	;of its turn, its tint, its kind, how wide it is of its height, and how
	;far it leans across of up, x and z
	+tree_unit 14 +tree_place 11)

;module
(env-push)

;the crowns' shapes are in their shaders, parts/. How big each kind's
;field is, of the levels of detail, odd, so a sample is on the tree's
;axis and a thin top is not lost between samples, a pine's flat crown
;finer far off, or it is; and its trunk, how
;tall of the cube, into its crown, and how thick, none for the bush,
;a crown on the land; and how many sides a trunk has, of
;the levels of detail
(defq +tree_sizes ''((15 7 3) (15 7 3) (13 7 3) (13 5 3) (15 7 5) (15 7 3))
	+trunk_tops ''(-0.6 -0.05 -0.25 -1 0.45 0.1) +trunk_wide ''(0.07 0.09 0.06 0 0.055 0.035) +trunk_sides ''(6 6 3)
	;a trunk's foot, well under the land, so it meets the land of a
	;coarser chunk, lower in a dip
	+trunk_foot (n2f -1.4))

(defun crown-corners (kind fine)
	; (crown-corners kind fine) -> floats
	;a kind's crown at a level of detail, its triangles' corners, each x y
	;z w and a normal, seven: the field of its shader, parts/,
	;lib/mesh/field.inc, each written whole so what
	;keeps the mesh, lib/files/cache.inc, knows it as a source
	(field-corners (case kind
			(+tree_conifer (field-load "apps/demos/drive/parts/conifer.shader"))
			(+tree_poplar (field-load "apps/demos/drive/parts/poplar.shader"))
			(+tree_pine (field-load "apps/demos/drive/parts/pine.shader"))
			(+tree_birch (field-load "apps/demos/drive/parts/birch.shader"))
			(+tree_bush (field-load "apps/demos/drive/parts/bush.shader"))
			(:t (field-load "apps/demos/drive/parts/broadleaf.shader")))
		(elem-get (elem-get +tree_sizes kind) fine)))

(defun tree-unit (kind fine)
	; (tree-unit kind fine) -> floats
	;the mesh of a kind at a level of detail, 0 the finest: its crown, a
	;vertex x y z, its normal, 0 and 0, and its place and normal on the
	;crown a level coarser, the same at the coarsest; and its trunk, a post
	;of so many sides from its foot into its crown, 1 and 0, the same at
	;every level
	(defq crown (mesh-morph (crown-corners kind fine)
			(if (< fine (dec (length (first +tree_sizes)))) (crown-corners kind (inc fine))))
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
(env-pop)
