(report-header "Grid: cells all of one size, and every pixel of it in one")
;nothing before it, so what it needs and does not import is an error here
(import "gui/grid/lisp.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "././ctx/draws.inc")

(defun gd-grid (width height kids)
	; (gd-grid width height kids) -> grid
	;a grid of views, the least each may be (w h)
	(def (defq grid (Grid)) :grid_width width :grid_height height :paper 0)
	(each (lambda ((w h))
			(def (defq view (View)) :min_width w :min_height h)
			(. grid :add_child view))
		kids)
	grid)

(defun gd-laid (grid w h)
	; (gd-laid grid w h) -> ((x y w h) ...)
	(. grid :change 0 0 w h :t)
	(map (# (. %0 :get_bounds)) (. grid :children)))

(defun gd-kids (num)
	; (gd-kids num) -> ((w h) ...)
	(map! (lambda () (list (+ 5 (!)) 4)) '() 0 num))

;a cell is as wide as the widest and as high as the highest
(assert-list-eq "three across, two down" '(90 40) (. (gd-grid 3 2 '((10 20) (30 5) (1 1) (1 1) (1 1) (1 1))) :pref_size))
;the way not said is as many as hold them all
(each (lambda ((num width height size))
		(assert-list-eq (cat (str num) " in a grid of " (str width) " by " (str height)) size
			(. (gd-grid width height (map! (const (lambda () '(10 7))) '() 0 num)) :pref_size)))
	'((7 3 0 (30 21)) (6 3 0 (30 14)) (1 3 0 (30 7)) (7 0 2 (40 14)) (8 0 2 (40 14)) (9 0 2 (50 14)) (0 3 0 (0 0))))

;in rows, and what a side is not a whole number of goes round the cells
(assert-list-eq "a row at a time" '((0 0 20 10) (20 0 20 10) (0 10 20 10) (20 10 20 10))
	(gd-laid (gd-grid 2 0 (gd-kids 4)) 40 20))
(assert-list-eq "100 in three is 33 33 34, 50 in three 16 17 17"
	'((0 0 33 16) (33 0 33 16) (66 0 34 16) (0 16 33 17) (33 16 33 17) (66 16 34 17) (0 33 33 17))
	(gd-laid (gd-grid 3 0 (gd-kids 7)) 100 50))
(each (lambda ((cols rows w h))
		(assert-true (cat (str cols) " by " (str rows) " in " (str w) " by " (str h) ", each pixel in one cell")
			(every (# (= %0 1)) (draws-counts (gd-laid (gd-grid cols rows (gd-kids (* cols rows))) w h) w h))))
	'((3 4 37 41) (7 1 13 5) (1 6 9 31) (5 5 5 5)))
