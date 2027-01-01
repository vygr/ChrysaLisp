(report-header "Bsp: binary space partitions of the plane, leaves, order and cells")

(import "lib/math/bsp.inc")

;a box 0 0 to 8 8 cut by x = 4, the line going up, its front its right,
;x over 4, leaf 0; its back, x under 4, cut by y = 4 going left, whose
;front, its right, is y over 4, leaf 1, and back y under 4, leaf 2
(defq +tb_half 32d +tb_quarter 16d)

(defq tb_lines (doubles 4d 0d 0d 1d
		4d 4d -1d 0d)
	tb_kids (nums (bsp-leaf-kid 0) 1 (bsp-leaf-kid 1) (bsp-leaf-kid 2))
	tb_bsp (list tb_lines tb_kids 0)
	tb_box (list 0d 0d 8d 8d))

(defun tb-area (poly)
	; (tb-area poly) -> double
	;the area of a polygon of corners x y, counter clockwise positive
	(defq n (/ (length poly) 2) sum 0d)
	(times n
		(defq i (* (!) 2) j (* (% (inc (!)) n) 2))
		(setq sum (+ sum (- (* (elem-get poly i) (elem-get poly (inc j)))
			(* (elem-get poly j) (elem-get poly (inc i)))))))
	(* sum 0.5d))

(assert-eq "a leaf's kid and back" 3 (bsp-kid-leaf (bsp-leaf-kid 3)))
(assert-eq "right of x = 4, leaf 0" 0 (bsp-leaf tb_bsp 6d 1d))
(assert-eq "left and down, leaf 2" 2 (bsp-leaf tb_bsp 1d 1d))
(assert-eq "on the line is its back" 1 (bsp-leaf tb_bsp 4d 6d))

(assert-list-eq "from leaf 0, it first, then the lower of the others" '(0 2 1) (bsp-order tb_bsp 6d 1d))
(assert-list-eq "from leaf 2, it first, then its sibling" '(2 1 0) (bsp-order tb_bsp 1d 1d))

(defq tb_cells (bsp-cells tb_bsp tb_box))
(assert-list-eq "a cell a leaf, half the box and two quarters" (list +tb_half +tb_quarter +tb_quarter) (map tb-area tb_cells))
(assert-eq "leaf 0 four corners" 8 (length (first tb_cells)))

;a triangle cut through a corner, and one wholly behind a line
(defq tb_tri (doubles 0d 0d 4d 0d 0d 4d))
(assert-eq "cut by x = 2 going down, its front x under 2" 6d
	(tb-area (bsp-cut tb_tri 2d 0d 0d -1d)))
(assert-eq "all behind, empty" 0
	(length (bsp-cut tb_tri 8d 0d 0d 1d)))
(assert-eq "all in front, the same" (length tb_tri)
	(length (bsp-cut tb_tri 8d 0d 0d -1d)))
(assert-eq "a line along an edge keeps it whole" 8d
	(tb-area (bsp-cut tb_tri 0d 0d 0d 1d)))
(assert-eq "and on the other side, nothing" 0
	(length (bsp-cut tb_tri 0d 0d 0d -1d)))
(assert-eq "an empty polygon cut, empty" 0
	(length (bsp-cut (doubles) 0d 0d 0d 1d)))
;the order is of what hides what, not of how far: x = 1 going up, its front
;x over 1, leaf 2; its back cut by y = 100 going along x, its front under
;it, leaf 0, its back over it, leaf 1. From 0 0 leaf 1, a hundred off,
;comes before leaf 2, one off, the point being on the back of x = 1
(defq tb_far (list (doubles 1d 0d 0d 1d 0d 100d 1d 0d)
	(nums (bsp-leaf-kid 2) 1 (bsp-leaf-kid 0) (bsp-leaf-kid 1)) 0))
(assert-list-eq "the order a point sees them, not by how far" '(0 1 2) (bsp-order tb_far 0d 0d))
