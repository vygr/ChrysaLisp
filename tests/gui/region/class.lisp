(report-header "Region: boxes put on and taken off, each pixel in one box or none")
;nothing before it, so what it needs and does not import is an error here
(import "././ctx/draws.inc")
(import "gui/lisp.inc")

;a view's opaque region, against a grid of what should be in it
(defq rg_size 24)
(defun rg-counts (view)
	; (rg-counts view) -> (num ...)
	(draws-counts (draws-region view +view_opaque_region) rg_size rg_size))
(defun rg-mark (grid x y w h val)
	; (rg-mark grid x y w h val) -> grid
	;each pixel of a box, as much of it as is on the grid, made val
	(each! (lambda ()
			(defq row (* (!) rg_size))
			(each! (lambda (&ignore) (elem-set grid (!) val)) (list grid)
				(+ row (max 0 (min rg_size x))) (+ row (max 0 (min rg_size (+ x w))))))
		'() (max 0 (min rg_size y)) (max 0 (min rg_size (+ y h))))
	grid)
(defun rg-none () (fill (nums) (* rg_size rg_size) 0))

(defq rg_view (View))
(assert-list-eq "none as it is made" '() (draws-region rg_view +view_opaque_region))
(. rg_view :add_opaque 3 4 5 6)
(assert-list-eq "a box put on is that box" '((3 4 5 6)) (draws-region rg_view +view_opaque_region))
(. rg_view :add_opaque 3 4 5 6)
(assert-list-eq "put on again there is one" '((3 4 5 6)) (draws-region rg_view +view_opaque_region))
(.-> rg_view (:add_opaque 1 1 0 9) (:add_opaque 1 1 9 0) (:add_opaque 9 9 -4 -4))
(assert-list-eq "one of no size, or less, is none" '((3 4 5 6)) (draws-region rg_view +view_opaque_region))
(. rg_view :sub_opaque 0 0 rg_size rg_size)
(assert-list-eq "all of it taken off is none" '() (draws-region rg_view +view_opaque_region))

;each way a box can lie over another, each of its sides in it or past it:
;those taken off, and those put on, that are not what a grid of them is
(defq rg_off (list) rg_on (list))
(each (lambda (x)
		(each (lambda (x1)
				(each (lambda (y)
						(each (lambda (y1)
								(defq w (- x1 x) h (- y1 y))
								(. (defq off (View)) :add_opaque 5 5 10 10)
								(. off :sub_opaque x y w h)
								(if (nql (rg-mark (rg-mark (rg-none) 5 5 10 10 1) x y w h 0) (rg-counts off)) (push rg_off (list x y x1 y1)))
								(. (defq on (View)) :add_opaque 5 5 10 10)
								(. on :add_opaque x y w h)
								(if (nql (rg-mark (rg-mark (rg-none) 5 5 10 10 1) x y w h 1) (rg-counts on)) (push rg_on (list x y x1 y1))))
							'(12 20)))
					'(2 8)))
			'(12 20)))
	'(2 8))
(assert-list-eq "taken off (5 5 15 15), each of these boxes that left it wrong" '() rg_off)
(assert-list-eq "put on over it, each of these" '() rg_on)
;beside it, touching a side or a corner, it is as it was
(assert-true "one that only touches it takes nothing off"
	(every (lambda ((x y)) (. (defq view (View)) :add_opaque 5 5 10 10)
			(eql (str (draws-region (. view :sub_opaque x y 5 5) +view_opaque_region)) "((5 5 10 10))"))
		'((0 0) (0 8) (0 15) (8 0) (8 15) (15 0) (15 8) (15 15))))

;boxes at random, on and off, off the edges too
(defq rg_many (View) rg_grid (rg-none) rg_bad 0)
(times 60
	(defq x (- (random 30) 4) y (- (random 30) 4) w (random 14) h (random 14))
	(cond
		((= (random 3) 0) (. rg_many :sub_opaque x y w h) (rg-mark rg_grid x y w h 0))
		(:t (. rg_many :add_opaque x y w h) (rg-mark rg_grid x y w h 1)))
	(if (nql rg_grid (rg-counts rg_many)) (++ rg_bad)))
(assert-eq "sixty boxes on and off at random, none in two boxes, none lost" 0 rg_bad)
(. rg_many :clr_opaque)
(assert-list-eq "cleared, there are none" '() (draws-region rg_many +view_opaque_region))

;what is to be drawn again, moved
(defq rg_dirty (View))
(.-> rg_dirty (:add_dirty 1 2 3 4) (:add_dirty 10 10 2 2) (:trans_dirty 5 -6))
(assert-list-eq "moved, each box by as much" '((6 -4 3 4) (15 4 2 2))
	(sort (draws-region rg_dirty +view_dirty_region) (lambda (a b) (- (first a) (first b)))))
