(report-header "Mesh morph: each corner's nearest place on a coarser mesh, and its normal there")

(import "lib/mesh/morph.inc")
(import "lib/mesh/mesh.inc")
(import "lib/math/scene.inc")
(import "lib/consts/numbers.inc")

;a square of two triangles, 0 to 2 across x and y at z 0, facing up; and
;how many thousandths an answer is given to
(defq +tm_k (n2d 1000) +tm_tiny (/ +double_1 (n2d 1000000))
	square (apply (const floats) (map (const n2f) (map (const n2d) '(
		0 0 0 1 0 0 1  2 0 0 1 0 0 1  2 2 0 1 0 0 1
		0 0 0 1 0 0 1  2 2 0 1 0 0 1  0 2 0 1 0 0 1)))))

(defun tm-corners (points)
	; (tm-corners points) -> floats
	;points as corners of a mesh, seven floats, w 1 and facing up
	(apply (const floats) (map (const n2f) (reduce (lambda (out (x y z))
		(push out (n2d x) (n2d y) (n2d z) +double_1 +double_0 +double_0 +double_1)) points (list)))))

(defun tm-targets (morphed)
	; (tm-targets morphed) -> ((x y z nx ny nz) ...)
	;the place and normal each corner is morphed to, in thousandths
	(map! (lambda () (map! (# (n2i (* (n2d %0) +tm_k))) (list morphed) (+ (* (!) 13) 7) (* (inc (!)) 13)))
		'() 0 (/ (length morphed) 13)))

;over the square, off its edges and corners, under it
(assert-list-eq "the nearest of the square to each, and its normal"
	'((1000 1000 0 0 0 1000) (2000 1000 0 0 0 1000) (0 0 0 0 0 1000)
		(500 1500 0 0 0 1000) (2000 2000 0 0 0 1000) (1000 0 0 0 0 1000))
	(tm-targets (mesh-morph (tm-corners '((1 1 5) (3 1 1) (-1 -1 0) (0.5 1.5 -2) (5 5 5) (1 -3 0))) square)))

;a place met again, a mesh's corner in each triangle round it, is given
;what the first vertex there was: the same as each alone, in any order,
;and a place that differs only in the sign of a 0 looked for as its own
(assert-list-eq "a place met again, as when alone"
	(cat (tm-targets (mesh-morph (tm-corners '((3 1 1))) square))
		(tm-targets (mesh-morph (tm-corners '((-1 -1 0))) square))
		(tm-targets (mesh-morph (tm-corners '((3 1 1))) square))
		(tm-targets (mesh-morph (tm-corners '((-1 -1 0))) square))
		(tm-targets (mesh-morph (tm-corners '((3 1 1))) square)))
	(tm-targets (mesh-morph (tm-corners '((3 1 1) (-1 -1 0) (3 1 1) (-1 -1 0) (3 1 1))) square)))
(assert-list-eq "a 0 of either sign"
	(tm-targets (mesh-morph (tm-corners '((0 1 1))) square))
	(slice (tm-targets (mesh-morph (tm-corners (list '(0 1 1) (list (neg +double_0) 1 1))) square)) 1 2))

;the coarsest, no coarser: its own place and normal
(assert-list-eq "the coarsest morphs to itself"
	'((1000 1000 5000 0 0 1000))
	(tm-targets (mesh-morph (tm-corners '((1 1 5))) :nil)))

;a mesh morphed onto itself: every corner its own place, to the bit, its
;nearest place being its own corner, the grid round it of a mesh's
;triangles of many sizes; and its own normal, but for the rounding of
;making one already whole whole again
(defq ball (mesh-corners-smooth (Mesh-sphere +double_1 12)) on_itself (mesh-morph ball ball))
(assert-true "a mesh morphed onto itself, each corner its own place and normal"
	(not (some! (lambda ()
			(defq at (* (!) 13))
			(nand (eql (slice on_itself at (+ at 3)) (slice on_itself (+ at 7) (+ at 10)))
			(every (lambda (a b) (< (abs (- (n2d a) (n2d b))) +tm_tiny))
				(slice on_itself (+ at 4) (+ at 7)) (slice on_itself (+ at 10) (+ at 13)))))
		'() :nil 0 (/ (length on_itself) 13))))

;the grid: each triangle once, in its cell, cell by cell
(bind '(starts order place dims) (mesh-grid ball))
(assert-eq "the grid has every triangle once" (/ (length ball) 21) (length order))
(assert-eq "the grid's starts end at all of them" (length order) (last starts))
(assert-eq "a start for each cell and one more" (inc (apply (const *) dims)) (length starts))

;what the native is given, checked: a vertex of 7 has no room for the
;six after its x y z, nor any six before its x y z; the others of 13
;corners of an app's own layout, x y z, the normal and a part, 7 and 3:
;each as it was, then the six the same mesh gives as x y z w and the normal
(defq tm_own (floats) tm_fine (slice ball 0 (* 7 30)) tm_std (mesh-morph tm_fine ball))
(each! (lambda ()
		(defq at (* (!) 7))
		(push tm_own (slice tm_fine at (+ at 3)) (slice tm_fine (+ at 4) (+ at 7)) (floats (n2f (!)))))
	'() 0 30)
(defq tm_ball_own (floats))
(each! (lambda ()
		(defq at (* (!) 7))
		(push tm_ball_own (slice ball at (+ at 3)) (slice ball (+ at 4) (+ at 7)) (floats +float_0)))
	'() 0 (/ (length ball) 7))
(defq tm_got (mesh-morph tm_own tm_ball_own 7 3))
(assert-eq "an own layout: thirteen floats a corner" (* 13 30) (length tm_got))
(assert-true "each corner as it was given, its part too, then the six of the mesh as x y z w and its normal"
	(not (some! (lambda ()
			(defq at (* (!) 13))
			(nand (eql (slice tm_got at (+ at 7)) (slice tm_own (* (!) 7) (+ (* (!) 7) 7)))
				(eql (slice tm_got (+ at 7) (+ at 13)) (slice tm_std (+ at 7) (+ at 13)))))
		'() :nil 0 30)))
(undef (env) 'tm_own 'tm_fine 'tm_std 'tm_ball_own 'tm_got)

(defq seven (tm-corners '((1 1 1) (2 2 2))) thirteen (mesh-morph seven :nil))
(assert-error "no room for the six" (mesh-nearest seven 7 3 ball starts order place dims)
	{(mesh-nearest verts stride at corners starts order place dims) wrong_types})
(assert-error "the six over the x y z" (mesh-nearest thirteen 13 2 ball starts order place dims)
	{wrong_types})
(assert-error "not whole vertices" (mesh-nearest (slice thirteen 0 20) 13 7 ball starts order place dims)
	{wrong_types})
(assert-error "corners not whole triangles" (mesh-nearest thirteen 13 7 (slice ball 0 20) starts order place dims)
	{wrong_types})
(assert-error "starts not a cell each and one more" (mesh-nearest thirteen 13 7 ball (slice starts 1 -1) order place dims)
	{wrong_types})
(assert-error "a triangle that is not there" (mesh-nearest thirteen 13 7 square starts order place dims)
	{wrong_types})
