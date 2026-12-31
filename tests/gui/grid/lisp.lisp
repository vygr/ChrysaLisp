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
(assert-list-eq "7 and 6 in a grid 3 across, 9 in one 2 down, none, and 4 with neither side said" '((30 21) (30 14) (50 14) (0 0) (40 7))
	(map (lambda ((num width height)) (. (gd-grid width height (map! (const (lambda () '(10 7))) '() 0 num)) :pref_size))
		'((7 3 0) (6 3 0) (9 0 2) (0 3 0) (4 0 0))))

;in rows, and what a side is not a whole number of goes round the cells
(assert-list-eq "a row at a time" '((0 0 20 10) (20 0 20 10) (0 10 20 10) (20 10 20 10))
	(gd-laid (gd-grid 2 0 (gd-kids 4)) 40 20))
(assert-list-eq "in one row, neither side said" '((0 0 20 10) (20 0 20 10)) (gd-laid (gd-grid 0 0 (gd-kids 2)) 40 10))
(assert-list-eq "100 in three is 33 33 34, 50 in three 16 17 17"
	'((0 0 33 16) (33 0 33 16) (66 0 34 16) (0 16 33 17) (33 16 33 17) (66 16 34 17) (0 33 33 17))
	(gd-laid (gd-grid 3 0 (gd-kids 7)) 100 50))
(assert-list-eq "3 by 4 in 37 by 41, and 1 by 6 in 9 by 31, each pixel in one cell" '(:t :t)
	(map (lambda ((cols rows w h)) (every (# (= %0 1)) (draws-counts (gd-laid (gd-grid cols rows (gd-kids (* cols rows))) w h) w h)))
		'((3 4 37 41) (1 6 9 31))))
