;the crowns of Drive's trees, each a field in the cube -1 to 1, asked on the
;CPU as a function, where (field-load) would have the node's GPU do it

(import "lib/mesh/field.inc")
(import "lib/consts/numbers.inc")

;the finest size Drive samples a crown at, the floats of a corner, x y z 1
;and its normal, and the places a side of the grid of (pk-open?)
(defq +pk_size 15 +pk_corner 7 +pk_faces 9)

(defun pk-field (file)
	; (pk-field file) -> func
	;(func (doubles x y z)) -> double
	(shader-vp-func (shader-load file) 'field))

(defun pk-grid (field from step side)
	; (pk-grid field from step side) -> floats
	;the field on a cube of places, x fastest, the first at from each way
	(defq grid (cap (* side side side) (floats)) along (map! (lambda () (+ from (* (n2d (!)) step))) '() 0 side))
	(each (lambda (z) (each (lambda (y) (each (lambda (x)
			(push grid (n2f (field (doubles x y z))))) along)) along)) along)
	grid)

(defun pk-open? (field)
	; (pk-open? field) -> :t | :nil
	;does any place on the faces of the cube lie in it: its mesh would have
	;a hole there
	(defq side +pk_faces ends (list 0 (dec side)))
	(some (lambda (v)
			(defq i (!))
			(and (<= v +float_0)
				(or (find (% i side) ends) (find (% (/ i side) side) ends) (find (/ i (* side side)) ends)) :t))
		(pk-grid field +double_-1 +double_1/4 side)))

(defun pk-crown (field)
	; (pk-crown field) -> (islands (x0 x1) (y0 y1) (z0 z1))
	;its mesh as (field-corners) samples it: how many pieces it is, and how
	;far it goes each way
	(defq step (recip (n2d +pk_size)) side (+ +pk_size 2) x (neg (inc +pk_size))
		corners (field-march (pk-grid field (* (n2d x) step) (* +double_2 step) side) side x x x 2 step)
		n (/ (length corners) +pk_corner))
	(cat (list (length (mesh-islands corners)))
		(map (lambda (axis)
				(defq along (map! (# (n2d (elem-get corners (+ axis (* (!) +pk_corner))))) '() 0 n))
				(list (reduce (const min) along) (reduce (const max) along)))
			'(0 1 2))))

(defun pk-long ((from to))
	; (pk-long (from to)) -> double
	(- to from))
