;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Binary space partitions of the plane.
;
; A bsp is a tree of lines, each cutting what is under it in two, a front
; and a back, down to the leaves, each a convex piece of the plane, a cell.
; The front of a line is its right, looking along it, the back its left;
; a point on the line is of its back.
;
; A bsp is (lines kids root): lines a doubles, four a node, a point the
; line goes through and its way along, x y dx dy; kids a nums, two a node,
; what is in front of it and what is behind, each a node by its index, or
; a leaf by (bsp-leaf-kid leaf), a number under 0; and root, the kid the
; tree starts at. A map of a game made by a node builder is one, its
; nodes so, apps/games/loom/wad.inc.
;
; What leaf a point is in, (bsp-leaf); the leaves in turn from a point, as
; an eye sees them, none behind one after it, (bsp-order); and each leaf's
; cell, a box cut by the lines down to it, (bsp-cells), each a convex
; polygon, the doubles of its corners, x y, counter clockwise, as
; (bsp-cut) cuts one by a line. No function here calls itself: a (list)
; is the stack.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./vector.inc")

;module
(env-push)

;how near a line a corner is taken to be on it, and how near two corners
;of a cell are the one corner, in the units of the plane
(defq +bsp_on (n2d 0.01))

(defun bsp-leaf-kid (leaf)
	; (bsp-leaf-kid leaf) -> kid
	;a leaf as a kid of a node, a number under 0
	(- -1 leaf))

(defun bsp-kid-leaf (kid)
	; (bsp-kid-leaf kid) -> leaf
	;the leaf a kid under 0 is
	(- -1 kid))

(defun bsp-front? (lines node x y)
	; (bsp-front? lines node x y) -> :t | :nil
	;a point in front of a node's line, on its right
	(defq i (* node 4))
	(< (- (* (elem-get lines (+ i 2)) (- y (elem-get lines (inc i))))
			(* (elem-get lines (+ i 3)) (- x (elem-get lines i))))
		+double_0))

(defun bsp-leaf (bsp x y)
	; (bsp-leaf bsp x y) -> leaf
	;the leaf a point is in, x and y doubles
	(bind '(lines kids kid) bsp)
	(while (>= kid 0)
		(setq kid (elem-get kids (+ (* kid 2) (if (bsp-front? lines kid x y) 0 1)))))
	(bsp-kid-leaf kid))

(defun bsp-order (bsp x y)
	; (bsp-order bsp x y) -> nums
	;every leaf, in the order a point sees them: at each node the side the
	;point is on before the other, so a leaf is never behind one after it,
	;as seen from there. Not by how far: a leaf far off on the point's side
	;of a line comes before one just over it
	(bind '(lines kids root) bsp)
	(defq stack (list root) out (nums))
	(while (nempty? stack)
		(if (< (defq kid (pop stack)) 0)
			(push out (bsp-kid-leaf kid))
			(defq at (* kid 2) near (if (bsp-front? lines kid x y) 0 1))
			(push stack (elem-get kids (+ at (- 1 near))) (elem-get kids (+ at near)))))
	out)

(defun bsp-near? (ax ay bx by)
	; (bsp-near? ax ay bx by) -> :t | :nil
	(and (<= (abs (- ax bx)) +bsp_on) (<= (abs (- ay by)) +bsp_on)))

(defun bsp-corner (out x y)
	; (bsp-corner out x y) -> out
	;a corner put on the end of a polygon made, unless it is the one before
	(if (or (< (length out) 2) (not (bsp-near? x y (elem-get out -3) (last out))))
		(push out x y) out))

(defun bsp-cut-poly (poly x y dx dy)
	; (bsp-cut-poly poly x y dx dy) -> doubles
	;(bsp-cut) of a polygon with corners
	(defq out (doubles) n (/ (length poly) 2)
		on (* +bsp_on (sqrt (+ (* dx dx) (* dy dy))))
		px (elem-get poly -3) py (last poly)
		ps (- (* dx (- py y)) (* dy (- px x))))
	(each! (lambda ()
			(defq qx (elem-get poly (* (!) 2)) qy (elem-get poly (inc (* (!) 2)))
				qs (- (* dx (- qy y)) (* dy (- qx x))))
			;where the edge from the corner before crosses the line
			(when (or (and (< ps (neg on)) (> qs on)) (and (> ps on) (< qs (neg on))))
				(defq cut (/ ps (- ps qs)))
				(bsp-corner out (+ px (* cut (- qx px))) (+ py (* cut (- qy py)))))
			(if (<= qs on) (bsp-corner out qx qy))
			(setq px qx py qy ps qs))
		'() 0 n)
	;the last corner the first
	(when (>= (length out) 4)
		(if (bsp-near? (first out) (second out) (elem-get out -3) (last out))
			(setq out (slice out 0 -3))))
	(if (< (length out) 6) (doubles) out))

(defun bsp-cut (poly x y dx dy)
	; (bsp-cut poly x y dx dy) -> doubles
	;what of a convex polygon, the doubles of its corners, x y, is in front
	;of a line, of a point x y and a way dx dy: a corner within +bsp_on of
	;the line is kept, one a line crosses made where it crosses, and two
	;within +bsp_on of each other are the one. Empty if less than three
	;corners are left, or it was empty
	(if (empty? poly) poly (bsp-cut-poly poly x y dx dy)))

(defun bsp-cells (bsp box)
	; (bsp-cells bsp (x0 y0 x1 y1)) -> (doubles ...)
	;the cell of every leaf, by its index: the box cut by each line on the
	;way down to it, the side the leaf is on, a convex polygon of corners
	;x y, counter clockwise, or empty where a leaf has none in the box
	(bind '(lines kids root) bsp)
	(bind '(x0 y0 x1 y1) box)
	(defq cells (map! (lambda () (doubles)) '() 0
			(neg (reduce (const min) kids -1)))
		stack (list root (doubles x0 y0 x1 y0 x1 y1 x0 y1)))
	(while (nempty? stack)
		(defq poly (pop stack) kid (pop stack))
		(cond
			((< kid 0) (elem-set cells (bsp-kid-leaf kid) poly))
			((empty? poly)
				(push stack (elem-get kids (* kid 2)) poly (elem-get kids (inc (* kid 2))) poly))
			(:t (defq i (* kid 4) x (elem-get lines i) y (elem-get lines (inc i))
					dx (elem-get lines (+ i 2)) dy (elem-get lines (+ i 3)))
				(push stack (elem-get kids (* kid 2)) (bsp-cut poly x y dx dy)
					(elem-get kids (inc (* kid 2))) (bsp-cut poly x y (neg dx) (neg dy))))))
	cells)

;module
(export-symbols '(bsp-leaf-kid bsp-kid-leaf bsp-front? bsp-leaf bsp-order bsp-cut bsp-cells))
(env-pop)
