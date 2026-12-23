(report-header "Triangulate: polygons with holes cut into triangles")

(import "lib/math/triangulate.inc")
(import "lib/consts/numbers.inc")

;points by index, xs and ys; a polygon's triangles: how many, their area,
;twice it, all counter clockwise
(defq tt_xs (doubles) tt_ys (doubles))

(defun tt-point (x y)
	; (tt-point x y) -> index
	(push tt_xs (n2d x))
	(push tt_ys (n2d y))
	(dec (length tt_xs)))

(defun tt-ring (&rest xys)
	; (tt-ring x y ...) -> nums
	(defq out (nums))
	(each! (lambda () (push out (tt-point (elem-get xys (* 2 (!))) (elem-get xys (inc (* 2 (!))))))) '() 0 (/ (length xys) 2))
	out)

(defun tt-cut (rings)
	; (tt-cut rings) -> (count area all_left)
	(defq tris (tri-rings tt_xs tt_ys rings) area +double_0 left :t)
	(each! (lambda ()
			(defq turn (tri-turn tt_xs tt_ys (elem-get tris (* 3 (!))) (elem-get tris (inc (* 3 (!)))) (elem-get tris (+ 2 (* 3 (!))))))
			(setq area (+ area turn))
			(if (<= turn +double_0) (setq left :nil)))
		'() 0 (/ (length tris) 3))
	(list (/ (length tris) 3) (n2i area) left))

(assert-list-eq "a square, two triangles, twice its area 200" '(2 200 :t) (tt-cut (list (tt-ring 0 0 10 0 10 10 0 10))))
(assert-list-eq "an L, six corners, four triangles" '(4 600 :t) (tt-cut (list (tt-ring 0 0 20 0 20 10 10 10 10 20 0 20))))
(assert-eq "the area of a clockwise ring, under 0" -200 (n2i (tri-area tt_xs tt_ys (tt-ring 0 0 0 10 10 10 10 0))))
(assert-list-eq "a square with a square hole, the area between, eight triangles" '(8 2400 :t)
	(tt-cut (list (tt-ring 0 0 40 0 40 40 0 40) (tt-ring 10 10 10 30 30 30 30 10))))
(assert-list-eq "two holes, each bridged" '(14 3200 :t)
	(tt-cut (list (tt-ring 0 0 60 0 60 30 0 30) (tt-ring 10 10 10 20 20 20 20 10) (tt-ring 40 10 40 20 50 20 50 10))))
(assert-list-eq "two outers apart" '(4 400 :t)
	(tt-cut (list (tt-ring 0 0 10 0 10 10 0 10) (tt-ring 20 0 30 0 30 10 20 10))))
(assert-list-eq "a corner in a line kept a corner, so a neighbour meets it" '(3 200 :t) (tt-cut (list (tt-ring 0 0 5 0 10 0 10 10 0 10))))
(assert-list-eq "a hole in no outer, left out" '(2 200 :t)
	(tt-cut (list (tt-ring 0 0 10 0 10 10 0 10) (tt-ring 20 20 20 30 30 30 30 20))))
(assert-list-eq "a hole with a corner on its outer's edge, no flat triangle" '(6 3000 :t)
	(tt-cut (list (tt-ring 0 0 40 0 40 40 0 40) (tt-ring 30 10 30 30 40 20))))
(assert-list-eq "a second hole bridged to where the first bridge left the ring, the side it is on" '(13 19360 :t)
	(tt-cut (list (tt-ring 0 0 100 0 100 100 0 100) (tt-ring 60 50 80 60 80 40) (tt-ring 20 52 20 58 40 58 40 52))))
(assert-eq "a line right from a hole meeting a corner, a corner turning in on the line behind" 19400
	(second (tt-cut (list (tt-ring 0 0 100 0 100 50 100 100 0 100 0 60 10 50 0 40) (tt-ring 40 50 50 60 60 50 50 40)))))
(assert-eq "a hole touching its outer at the outer's corner, its rightmost" 2800
	(second (tt-cut (list (tt-ring 0 0 40 0 40 40 0 40) (tt-ring 20 20 40 40 40 20)))))
(assert-eq "a square hole sharing its outer's top right corner, a worker's case" 2400
	(second (tt-cut (list (tt-ring 0 0 40 0 40 40 0 40) (tt-ring 20 20 20 40 40 40 40 20)))))
