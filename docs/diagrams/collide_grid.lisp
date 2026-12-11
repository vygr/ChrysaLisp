;docs/lisp/collide.md: the grid of the broad phase, and the three tests a pair goes through
(defq s (dia-scene) dim 0xff9aa4ae
	deep 0xff5b8fc7 amber 0xffe0a030 cell 50 cols 7 rows 5 top 30)

(defun shape-put (d fill stroke)
	(dia-shape s d :fill fill :stroke stroke :width 1.2))

(defun turned (cx cy pts)
	;points about a middle
	(defq out (list))
	(each (lambda ((x y)) (push out (+ cx x) (+ cy y))) (partition pts 2))
	out)

;the grid, the cells the gold body's box covers shaded
(each (lambda ((c r)) (shape-put (cwb-d-rect (* c cell) (+ top (* r cell)) (* (inc c) cell) (+ top (* (inc r) cell))) 0xfffff4d6 0))
	'((2 1) (3 1) (2 2) (3 2)))
(each (lambda (c) (push (second s) (cwb-shape (cwb-d-line (* c cell) top (* c cell) (+ top (* rows cell))) :stroke dim :width 0.8)))
	'(0 1 2 3 4 5 6 7))
(each (lambda (r) (push (second s) (cwb-shape (cwb-d-line 0 (+ top (* r cell)) (* cols cell) (+ top (* r cell))) :stroke dim :width 0.8)))
	'(0 1 2 3 4 5))
;its box, square to the world, and the body turned in it
(shape-put (cwb-d-rect 115 95 185 150) 0 amber)
(shape-put (cwb-d-points (turned 150.0 122.5 '(-35.0 -10.0 12.0 -27.5 35.0 10.0 -12.0 27.5)) :t) +dia_gold +dia_line)
;the two that share a cell with it, and the rest, not looked at
(shape-put (cwb-d-ellipse 215 105 18) +dia_blue +dia_line)
(shape-put (cwb-d-ellipse 172 168 10) +dia_blue +dia_line)
(each (lambda ((x y r)) (shape-put (cwb-d-ellipse x y r) +dia_grey dim))
	'((140 215 14) (290 245 22) (318 70 14) (45 245 12) (300 160 9)))
(shape-put (cwb-d-rect 45 50 82 68) +dia_grey dim)
(dia-say s "the grid" 0 18 12 :t +dia_ink)
(dia-say s "A body is filed in every cell its box covers, so two whose boxes" 0 (+ top (* rows cell) 22) 11)
(dia-say s "meet share a cell. The sweep looks for the gold body only in its" 0 (+ top (* rows cell) 38) 11)
(dia-say s "own four cells: at the two blue, never at the grey." 0 (+ top (* rows cell) 54) 11)

;a pair, the three tests, each only if the one before passes
(defq px 450.0 qx 490.0 rows_at '(30.0 130.0 230.0)
	p_pts '(18.5 28.0 33.5 2.0 -18.5 -28.0 -33.5 -2.0))
(dia-say s "a pair, three tests" 420 18 12 :t +dia_ink)
(each (lambda (y n)
		(defq my (+ y 40.0))
		(case n
			(0 (shape-put (cwb-d-rect (- px 33.5) (- my 28.0) (+ px 33.5) (+ my 28.0)) 0xfffff4d6 amber)
				(shape-put (cwb-d-rect (- qx 20.0) (- my 20.0) (+ qx 20.0) (+ my 20.0)) 0xffeaf2fb deep))
			(1 (shape-put (cwb-d-ellipse px my 33.5) 0xfffff4d6 amber)
				(shape-put (cwb-d-ellipse qx my 28.3) 0xffeaf2fb deep)))
		(shape-put (cwb-d-points (turned px my p_pts) :t) (if (= n 2) 0xc0ffe08a 0) +dia_line)
		(shape-put (cwb-d-rect (- qx 20.0) (- my 20.0) (+ qx 20.0) (+ my 20.0)) (if (= n 2) 0xa0b8d4f0 0) +dia_line)
		(when (= n 2)
			(push (second s) (dia-arrow px (+ my 45.0) qx (+ my 45.0)))
			(dia-say s "way" (- (* 0.5 (+ px qx)) 12.0) (+ my 40.0) 10 :nil +dia_ink)))
	rows_at '(0 1 2))
(dia-say s "1. Their boxes square to the" 550 50 11 :nil +dia_ink)
(dia-say s "world meet, tested with no branch." 550 66 11 :nil +dia_ink)
(dia-say s "2. They are no further apart than" 550 150 11 :nil +dia_ink)
(dia-say s "both reach round their middles." 550 166 11 :nil +dia_ink)
(dia-say s "3. Their bounds meet: two balls," 550 250 11 :nil +dia_ink)
(dia-say s "a ball and a box, or two boxes by" 550 266 11 :nil +dia_ink)
(dia-say s "the fifteen ways that could part" 550 282 11 :nil +dia_ink)
(dia-say s "them. The depth and the way." 550 298 11 :nil +dia_ink)
(diagram "collide_grid" (dia-scene-doc s))
