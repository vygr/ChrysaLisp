(report-header "Bsp: binary space partitions of the plane, leaves, order and cells")

(import "lib/math/bsp.inc")
(import "lib/consts/numbers.inc")

;a box 0 0 to 8 8 cut by x = 4, the line going up, its front its right,
;x over 4, leaf 0; its back, x under 4, cut by y = 4 going left, whose
;front, its right, is y over 4, leaf 1, and back y under 4, leaf 2
(defq +tb_half (n2d 32) +tb_quarter (n2d 16))

(defq tb_lines (doubles +double_4 +double_0 +double_0 +double_1
		+double_4 +double_4 +double_-1 +double_0)
	tb_kids (nums (bsp-leaf-kid 0) 1 (bsp-leaf-kid 1) (bsp-leaf-kid 2))
	tb_bsp (list tb_lines tb_kids 0)
	tb_box (list +double_0 +double_0 +double_8 +double_8))

(defun tb-area (poly)
	; (tb-area poly) -> double
	;the area of a polygon of corners x y, counter clockwise positive
	(defq n (/ (length poly) 2) sum +double_0)
	(times n
		(defq i (* (!) 2) j (* (% (inc (!)) n) 2))
		(setq sum (+ sum (- (* (elem-get poly i) (elem-get poly (inc j)))
			(* (elem-get poly j) (elem-get poly (inc i)))))))
	(* sum +double_1/2))

(assert-eq "a leaf's kid and back" 3 (bsp-kid-leaf (bsp-leaf-kid 3)))
(assert-eq "right of x = 4, leaf 0" 0 (bsp-leaf tb_bsp +double_6 +double_1))
(assert-eq "left and up, leaf 1" 1 (bsp-leaf tb_bsp +double_1 +double_6))
(assert-eq "left and down, leaf 2" 2 (bsp-leaf tb_bsp +double_1 +double_1))
(assert-eq "on the line is its back" 1 (bsp-leaf tb_bsp +double_4 +double_6))

(assert-list-eq "from leaf 0, it first, then the lower of the others" '(0 2 1) (bsp-order tb_bsp +double_6 +double_1))
(assert-list-eq "from leaf 2, it first, then its sibling" '(2 1 0) (bsp-order tb_bsp +double_1 +double_1))

(defq tb_cells (bsp-cells tb_bsp tb_box))
(assert-eq "a cell a leaf" 3 (length tb_cells))
(assert-eq "leaf 0 half the box" +tb_half (tb-area (first tb_cells)))
(assert-eq "leaf 1 a quarter" +tb_quarter (tb-area (second tb_cells)))
(assert-eq "leaf 2 a quarter" +tb_quarter (tb-area (third tb_cells)))
(assert-eq "leaf 0 four corners" 8 (length (first tb_cells)))

;a triangle cut through a corner, and one wholly behind a line
(defq tb_tri (doubles +double_0 +double_0 +double_4 +double_0 +double_0 +double_4))
(assert-eq "cut by x = 2 going down, its front x under 2" +double_6
	(tb-area (bsp-cut tb_tri +double_2 +double_0 +double_0 +double_-1)))
(assert-eq "all behind, empty" 0
	(length (bsp-cut tb_tri +double_8 +double_0 +double_0 +double_1)))
(assert-eq "all in front, the same" (length tb_tri)
	(length (bsp-cut tb_tri +double_8 +double_0 +double_0 +double_-1)))
(assert-eq "a line along an edge keeps it whole" +double_8
	(tb-area (bsp-cut tb_tri +double_0 +double_0 +double_0 +double_1)))
(assert-eq "and on the other side, nothing" 0
	(length (bsp-cut tb_tri +double_0 +double_0 +double_0 +double_-1)))
(assert-eq "an empty polygon cut, empty" 0
	(length (bsp-cut (doubles) +double_0 +double_0 +double_0 +double_1)))
;the order is of what hides what, not of how far: x = 1 going up, its front
;x over 1, leaf 2; its back cut by y = 100 going along x, its front under
;it, leaf 0, its back over it, leaf 1. From 0 0 leaf 1, a hundred off,
;comes before leaf 2, one off, the point being on the back of x = 1
(defq tb_far (list (doubles +double_1 +double_0 +double_0 +double_1 +double_0 (const (n2d 100)) +double_1 +double_0)
	(nums (bsp-leaf-kid 2) 1 (bsp-leaf-kid 0) (bsp-leaf-kid 1)) 0))
(assert-list-eq "the order a point sees them, not by how far" '(0 1 2) (bsp-order tb_far +double_0 +double_0))
