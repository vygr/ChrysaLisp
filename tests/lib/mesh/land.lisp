(report-header "Land: a chunk of a height field meshed whole, its slope, its cuts and what is along a line of it")
(import "lib/mesh/land.inc")
(import "lib/mesh/check.inc")
(import "lib/consts/numbers.inc")

(defq la_tiny (/ 1d 1000000d))
(defun la-near? (a b) (every (# (< (abs (- %0 %1)) la_tiny)) a b))

;the 2 by 2 in the middle of a 4 by 4
(assert-list-eq "a grid cropped" '(5 6 9 10)
	(map (const n2i) (land-crop (apply (const doubles) (map! (# (n2d (!))) '() 0 16)) 4 1 2)))

;what stands along a face, to its left 1 high at the middle and 3 at 2 out
(defq la_edges (list (list (list 0d 1d) (list 2d 3d)) (list)))
(assert-list-eq "between two of its heights, at its end, past it, to the right, and of nothing, none" (list 2d 3d '(:nil :nil :nil)) (list
	(land-edge la_edges 1d)
	(land-edge la_edges 2d)
	(list (land-edge la_edges 4d) (land-edge la_edges -1d) (land-edge :nil 1d))))

(defq +la_cells 4 +la_v (+ +la_cells 3) +la_stride (+ +solid_vert_size +land_up_size))
(defun la-heights (fn)
	; (la-heights fn) -> doubles
	;(fn x z) at each place of the chunk, 0 to 4, and one more all round
	(defq out (doubles))
	(times +la_v (defq z (n2d (dec (!)))) (times +la_v (push out (fn (n2d (dec (!))) z))))
	out)
(defun la-mesh (hs faces edge flat)
	(land-mesh (land-normals hs +la_v 1d) hs :nil 0d 0d 1d +la_cells (list)
		(fill (doubles) (* +la_v +la_v) -100d) faces 10d edge 0d 1d flat))
(defun la-top (verts)
	; (la-top verts) -> doubles
	;its triangles less the skirts, each of which has a corner a metre or
	;more under the least height
	(apply (const cat) (cat (list (doubles)) (filter (lambda (tri)
		(notany (# (< (second %0) -0.5d)) (partition tri +la_stride))) (partition verts (* 3 +la_stride))))))
(defun la-tris (verts) (/ (length verts) (* 3 +la_stride)))
(defun la-open (verts) (mesh-open-inside verts +la_stride 0d 0d 4d 4d))

;a slope of a half along x: its normal is 2 of up to 1 back
(defq la_hill (la-heights (lambda (x z) (* x 0.5d))) la_ups (land-normals la_hill +la_v 1d))
(assert-true "a half up along x leans a half back" (la-near? (slice la_ups 0 4)
	(doubles 0d (neg (recip (sqrt 5d))) (* 2d (recip (sqrt 5d))) 0d)))
(bind '(la_verts la_lo la_hi) (la-mesh la_hill (list) 0d 0d))
(assert-list-eq "two triangles a cell and two to hang each edge of the sides, its least and its most, closed but at its border" (list (+ 32 32) '(0.0 2.0) 0) (list
	(la-tris la_verts)
	(list (n2q la_lo) (n2q la_hi))
	(la-open la_verts)))
;the skirts come after the land
(assert-list-eq "each faces as it is lit, of the slope it is of" '(0 :t) (list
	(mesh-misturned (slice la_verts 0 (* 32 3 +la_stride)) +la_stride)
	(if (some! (# (< (abs (- (mesh-slope la_verts (!) +la_stride) 0.5d)) la_tiny)) '() :t 0 32) :t)))
;as few as hold it: the 16 places of its border kept, a fan of 14
(defq la_few (first (la-mesh la_hill (list) 0d (/ 1d 100d))))
(assert-list-eq "a flat slope, the triangles its border needs, and closed" (list (+ 14 32) 0) (list
	(la-tris la_few)
	(la-open la_few)))

;a step, 0 to x 2 and 1 from 3, cut at 2.5 by a face that looks back
;along x and has a wall of 1 each way: flat land each side, an upright between
(defq la_step (la-heights (lambda (x z) (if (> x 2.5d) 1d 0d)))
	la_wall (list (list 0d 1d) (list 10d 1d))
	la_face (list 2.5d 2d 1d 0d 10d (list la_wall la_wall)))
(assert-eq "not cut, a cell's slope across it, 8 triangles" 8
	(length (mesh-steep (la-top (first (la-mesh la_step (list) 0d 0d))) +la_stride 0.1d)))
(defq la_cut (la-top (first (la-mesh la_step (list la_face) 0d 0d))))
(assert-list-eq "cut, none of it slopes, the step closed by a wall, each place 0 or 1 high" '(0 0 :t) (list
	(length (mesh-steep la_cut +la_stride 0.1d))
	(la-open la_cut)
	(if (every (# (or (= (second %0) 0d) (= (second %0) 1d))) (partition la_cut +la_stride)) :t)))
;its mouth, 1 each side of its middle, open: the edges of the land there
(assert-true "its mouth is open" (> (la-open (first (la-mesh la_step (list la_face) 1d 0d))) 0))

;a line that goes round a circle 10 out, 40 places of it, and a slab of 2
;each side of it over a part of the plane
(defq la_n 40 la_xs (doubles) la_zs (doubles) la_txs (doubles) la_tzs (doubles) la_seen (Fset 101) la_true :t)
(times la_n
	(defq a (/ (* +double_2pi (n2d (!))) (n2d la_n)))
	(push la_xs (* 10d (cos a))) (push la_zs (* 10d (sin a)))
	(push la_txs (neg (sin a))) (push la_tzs (cos a)))
(land-slabs 5d -6d 1d 13 la_xs la_zs la_txs la_tzs (fill (doubles) la_n 0.1d)
	(/ +double_2pi 4d) 0.6d 0.9d (lambda (i) 2d) (lambda (i) i)
	(lambda (ctx i q a d ad dx dz)
		(. la_seen :insert q)
		;along and across are how far it is, by another pair of axes, and
		;across is to the left, in toward the middle of a line that goes round so
		(unless (and (= ctx i) (= ad (abs d)) (< (abs (- (+ (* a a) (* d d)) (+ (* dx dx) (* dz dz)))) la_tiny)
				(nand (> d 0.1d) (>= (+ (* dx (elem-get la_xs i)) (* dz (elem-get la_zs i))) 0d)))
			(setq la_true :nil))))
(assert-true "each place told how far along and across it is" la_true)
(defun la-out (q) (vec-length (doubles (+ 5d (n2d (% q 13))) (+ -6d (n2d (/ q 13))))))
(assert-list-eq "every place 2 from the line is had, and none well past it" '(:t :t) (list
	(if (some! (# (or (. la_seen :find (!)) (> (abs (- (la-out (!)) 10d)) 1.95d))) '() :t 0 169) :t)
	(if (some! (# (or (not (. la_seen :find (!))) (< (abs (- (la-out (!)) 10d)) 2.1d))) '() :t 0 169) :t)))
