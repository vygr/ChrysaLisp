(report-header "Land: a chunk of a height field meshed whole, its slope, its cuts and what is along a line of it")
(import "lib/mesh/land.inc")
(import "lib/mesh/check.inc")
(import "lib/consts/numbers.inc")

(defq la_tiny (/ +double_1 (const (n2d 1000000))))
(defun la-near? (a b) (every (# (< (abs (- %0 %1)) la_tiny)) a b))

;the 2 by 2 in the middle of a 4 by 4
(assert-list-eq "a grid cropped" '(5 6 9 10)
	(map (const n2i) (land-crop (apply (const doubles) (map! (# (n2d (!))) '() 0 16)) 4 1 2)))

;what stands along a face, to its left 1 high at the middle and 3 at 2 out
(defq la_edges (list (list (list +double_0 +double_1) (list +double_2 +double_3)) (list)))
(assert-eq "between two of its heights" +double_2 (land-edge la_edges +double_1))
(assert-eq "at its end" +double_3 (land-edge la_edges +double_2))
(assert-list-eq "past it, to the right, and of nothing, none" '(:nil :nil :nil)
	(list (land-edge la_edges +double_4) (land-edge la_edges +double_-1) (land-edge :nil +double_1)))

(defq +la_cells 4 +la_v (+ +la_cells 3) +la_stride (+ +solid_vert_size +land_up_size))
(defun la-heights (fn)
	; (la-heights fn) -> doubles
	;(fn x z) at each place of the chunk, 0 to 4, and one more all round
	(defq out (doubles))
	(times +la_v (defq z (n2d (dec (!)))) (times +la_v (push out (fn (n2d (dec (!))) z))))
	out)
(defun la-mesh (hs faces edge flat)
	(land-mesh (land-normals hs +la_v +double_1) hs :nil +double_0 +double_0 +double_1 +la_cells (list)
		(fill (doubles) (* +la_v +la_v) (const (n2d -100))) faces +double_10 edge +double_0 +double_1 flat))
(defun la-top (verts)
	; (la-top verts) -> doubles
	;its triangles less the skirts, each of which has a corner a metre or
	;more under the least height
	(apply (const cat) (cat (list (doubles)) (filter (lambda (tri)
		(notany (# (< (second %0) +double_-1/2)) (partition tri +la_stride))) (partition verts (* 3 +la_stride))))))
(defun la-tris (verts) (/ (length verts) (* 3 +la_stride)))
(defun la-open (verts) (mesh-open-inside verts +la_stride +double_0 +double_0 +double_4 +double_4))

;a slope of a half along x: its normal is 2 of up to 1 back
(defq la_hill (la-heights (lambda (x z) (* x +double_1/2))) la_ups (land-normals la_hill +la_v +double_1))
(assert-eq "a height and a normal each inner place" (* 25 4) (length la_ups))
(assert-true "a half up along x leans a half back" (la-near? (slice la_ups 0 4)
	(doubles +double_0 (neg (recip (sqrt +double_5))) (* +double_2 (recip (sqrt +double_5))) +double_0)))
(bind '(la_verts la_lo la_hi) (la-mesh la_hill (list) +double_0 +double_0))
(assert-eq "two triangles a cell and two to hang each edge of the sides" (+ 32 32) (la-tris la_verts))
(assert-list-eq "its least and its most" '(0.0 2.0) (list (n2q la_lo) (n2q la_hi)))
(assert-eq "closed but at its border" 0 (la-open la_verts))
;the skirts come after the land
(assert-eq "each faces as it is lit" 0 (mesh-misturned (slice la_verts 0 (* 32 3 +la_stride)) +la_stride))
(assert-true "of the slope it is of" (some! (# (< (abs (- (mesh-slope la_verts (!) +la_stride) +double_1/2)) la_tiny)) '() :t 0 32))
;as few as hold it: the 16 places of its border kept, a fan of 14
(defq la_few (first (la-mesh la_hill (list) +double_0 (/ +double_1 (const (n2d 100))))))
(assert-eq "a flat slope, the triangles its border needs" (+ 14 32) (la-tris la_few))
(assert-eq "and closed" 0 (la-open la_few))

;a step, 0 to x 2 and 1 from 3, cut at 2.5 by a face that looks back
;along x and has a wall of 1 each way: flat land each side, an upright between
(defq la_step (la-heights (lambda (x z) (if (> x (const (n2d 2.5))) +double_1 +double_0)))
	la_wall (list (list +double_0 +double_1) (list +double_10 +double_1))
	la_face (list (const (n2d 2.5)) +double_2 +double_1 +double_0 +double_10 (list la_wall la_wall)))
(assert-eq "not cut, a cell's slope across it, 8 triangles" 8
	(length (mesh-steep (la-top (first (la-mesh la_step (list) +double_0 +double_0))) +la_stride +double_1/10)))
(defq la_cut (la-top (first (la-mesh la_step (list la_face) +double_0 +double_0))))
(assert-eq "cut, none of it slopes" 0 (length (mesh-steep la_cut +la_stride +double_1/10)))
(assert-eq "the step closed by a wall" 0 (la-open la_cut))
(assert-true "each place 0 or 1 high" (every (# (or (= (second %0) +double_0) (= (second %0) +double_1))) (partition la_cut +la_stride)))
;its mouth, 1 each side of its middle, open: the edges of the land there
(assert-true "its mouth is open" (> (la-open (first (la-mesh la_step (list la_face) +double_1 +double_0))) 0))

;a line that goes round a circle 10 out, 40 places of it, and a slab of 2
;each side of it over a part of the plane
(defq la_n 40 la_xs (doubles) la_zs (doubles) la_txs (doubles) la_tzs (doubles) la_seen (Fset 101) la_true :t)
(times la_n
	(defq a (/ (* +double_2pi (n2d (!))) (n2d la_n)))
	(push la_xs (* +double_10 (cos a))) (push la_zs (* +double_10 (sin a)))
	(push la_txs (neg (sin a))) (push la_tzs (cos a)))
(land-slabs +double_5 +double_-6 +double_1 13 la_xs la_zs la_txs la_tzs (fill (doubles) la_n +double_1/10)
	(/ +double_2pi +double_4) (const (n2d 0.6)) (const (n2d 0.9)) (lambda (i) +double_2) (lambda (i) i)
	(lambda (ctx i q a d ad dx dz)
		(. la_seen :insert q)
		;along and across are how far it is, by another pair of axes, and
		;across is to the left, in toward the middle of a line that goes round so
		(unless (and (= ctx i) (= ad (abs d)) (< (abs (- (+ (* a a) (* d d)) (+ (* dx dx) (* dz dz)))) la_tiny)
				(nand (> d +double_1/10) (>= (+ (* dx (elem-get la_xs i)) (* dz (elem-get la_zs i))) +double_0)))
			(setq la_true :nil))))
(assert-true "each place told how far along and across it is" la_true)
(defun la-out (q) (vec-length (doubles (+ +double_5 (n2d (% q 13))) (+ +double_-6 (n2d (/ q 13))))))
(assert-true "every place 2 from the line is had" (some! (# (or (. la_seen :find (!)) (> (abs (- (la-out (!)) +double_10)) (const (n2d 1.95))))) '() :t 0 169))
(assert-true "and none well past it" (some! (# (or (not (. la_seen :find (!))) (< (abs (- (la-out (!)) +double_10)) (const (n2d 2.1))))) '() :t 0 169))
