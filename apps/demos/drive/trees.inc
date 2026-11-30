;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive's trees: a few kinds, each a field, made a mesh by (Mesh-iso) at
; a few levels of detail, its crown green and its trunk a six sided post,
; in the cube -1 to 1, its foot at -1, and its shadow, a disc at its foot
; that its shaders cast away from the light. A chunk's trees are of the kinds,
; each put in place by a kernel, trees.shader: moved, turned, sized and
; tinted, all of them one mesh, as the world is still.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/surface.inc")
(import "lib/math/mesh.inc")
(import "lib/math/scene.inc")
(import "lib/gpu/vp.inc")

;the kinds, and how many
(enums +tree 0
	(enum conifer broadleaf poplar bush))
(defq +tree_kinds 4
	;a vertex of a kind's mesh: x y z, its normal, 0 for the crown, 1 for
	;the trunk or -1 for the shadow, and one more to make eight; a tree to place: x y z, its
	;size, the cosine and sine of its turn, its tint, and one more; a
	;placed vertex as the shaders want it, x y z 1, its normal, its paint
	+tree_unit 8 +tree_place 8 +tree_floats 8)

;module
(env-push)

;the conifer's tiers, how many, its crown's width at its foot, where its
;crown starts and how much a tier draws in at its top; the broadleaf's
;crown, balls run together, their blend and how lumpy it is; the
;poplar's crown, an egg, how wide and how tall; how big each kind's
;field is, of the levels of detail, odd, so a sample is on the tree's
;axis and a thin top is not lost between samples; and its trunk, how
;tall of the cube, into its crown, and how thick, none for the bush,
;a broadleaf's crown on the land
(defq +conifer_tiers (n2d 4) +conifer_wide (n2d 0.5) +conifer_foot (n2d -0.75) +conifer_draw (n2d 0.3)
	+crown_balls ''((0 0.3 0 0.45) (0.3 0.15 0.1 0.32) (-0.25 0.2 -0.2 0.33) (0.05 0.5 -0.25 0.3) (-0.1 0.0 0.3 0.3))
	+crown_blend (n2d 0.15) +crown_lumps (n2d 0.04) +crown_lump_size (n2d 9)
	+poplar_wide (n2d 0.24) +poplar_tall (n2d 0.62) +poplar_mid (n2d 0.2)
	+tree_sizes ''(13 5)
	+trunk_tops ''(-0.6 -0.05 -0.25 -1) +trunk_wide ''(0.07 0.09 0.06 0) +trunk_sides 6
	;a cone's distance less across its slope; a trunk's foot, well under
	;the land, so it meets the land of a coarser chunk, lower in a dip
	+conifer_slant (n2d 0.85) +trunk_foot (n2f -1.4)
	;how high any crown reaches, well inside the cube, whose field is sampled
	;a step short of its faces, and would cut off a top that reached them
	+crown_top (n2d 0.82)
	;the shadow's disc, how many sides and how wide, of the cube
	+shadow_sides 10 +shadow_wide (n2d 0.45))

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

(defun tree-unit (kind fine)
	; (tree-unit kind fine) -> floats
	;the mesh of a kind at a level of detail, 0 the finest: its crown, a
	;vertex x y z, its normal, 0 and 0, and its trunk, a post of so many
	;sides from its foot into its crown, 1 and 0
	(defq crown (push (floats) (mesh-corners-smooth (Mesh-iso (tree-crown kind (elem-get +tree_sizes fine)) +double_0)))
		out (floats) top (n2f (elem-get +trunk_tops kind)) r (n2f (elem-get +trunk_wide kind)))
	;the crown's vertices are x y z w and a normal, seven, w left out
	(times (/ (length crown) 7)
		(defq at (* (!) 7))
		(push out (elem-get crown at) (elem-get crown (+ at 1)) (elem-get crown (+ at 2))
			(elem-get crown (+ at 4)) (elem-get crown (+ at 5)) (elem-get crown (+ at 6)) +float_0 +float_0))
	(when (> r +float_0)
		(defq foot +trunk_foot sides (map! (lambda ()
				(defq a (/ (* +double_2pi (n2d (!))) (n2d +trunk_sides)))
				(list (n2f (cos a)) (n2f (sin a)))) '() 0 +trunk_sides))
		(each (lambda ((ca sa) (cb sb))
				(defq nx (+ ca cb) nz (+ sa sb) k (n2f (recip (sqrt (n2d (+ (* nx nx) (* nz nz))))))
					nx (* nx k) nz (* nz k))
				(each (lambda ((c s y))
						(push out (* c r) y (* s r) nx +float_0 nz +float_1 +float_0))
					(list (list ca sa foot) (list cb sb foot) (list cb sb top)
						(list ca sa foot) (list cb sb top) (list ca sa top))))
			sides (cat (rest sides) (list (first sides)))))
	;the shadow, a disc at the foot, flat, its normal where across it a
	;vertex is, its middle 0 0 and its rim 1 away, for the pixel shader to
	;soften it out to its rim
	(defq rim (map! (lambda ()
			(defq a (/ (* +double_2pi (n2d (!))) (n2d +shadow_sides)))
			(list (n2f (cos a)) (n2f (sin a)))) '() 0 +shadow_sides)
		w (n2f +shadow_wide) foot +float_-1)
	(each (lambda ((ca sa) (cb sb))
			(push out +float_0 foot +float_0 +float_0 +float_0 +float_0 +float_-1 +float_0
				(* ca w) foot (* sa w) ca +float_0 sa +float_-1 +float_0
				(* cb w) foot (* sb w) cb +float_0 sb +float_-1 +float_0))
		rim (cat (rest rim) (list (first rim))))
	out)

(defun tree-kernel ()
	; (tree-kernel) -> (program native)
	;the kernel that places the trees, for a child to make the once and keep
	(defq prog (shader-load "apps/demos/drive/trees.shader"))
	(list prog (shader-vp-kernel prog)))

(defun tree-place (kernel unit trees)
	; (tree-place kernel unit trees) -> floats
	;every tree of a kind, (x y z size cos sin tint 0) each, its mesh
	;moved, turned, sized and tinted, one mesh of them all
	(bind '(prog native) kernel)
	(defq count (/ (length unit) +tree_unit) n (* count (/ (length trees) +tree_place))
		out (fill (floats) (* n +tree_floats) +float_0))
	(if (> n 0)
		(shader-vp-run prog native (shader-vp-frame prog native (list (list 'count count))) 0 n (list unit trees out)))
	out)

;module
(export-symbols '(tree-unit tree-kernel tree-place))
(export-classes '(Iso-conifer Iso-crown Iso-poplar))
(env-pop)
