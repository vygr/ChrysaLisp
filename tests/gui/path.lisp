(report-header "Path: filtered, simplified and dashed, an SVG path's numbers, arcs of an ellipse, a rectangle with corners")

(import "gui/lisp.inc")

(defun pa-box (p)
	;the bounds of a path, as whole numbers
	(defq lo_x 100000.0 hi_x -100000.0 lo_y 100000.0 hi_y -100000.0)
	(each (lambda ((x y)) (setq lo_x (min lo_x x) hi_x (max hi_x x) lo_y (min lo_y y) hi_y (max hi_y y)))
		(partition p 2))
	(map (const n2i) (list lo_x hi_x lo_y hi_y)))

(defq pa_circle (path-gen-arc 96.0 96.0 0.0 +fp_2pi 80.0 (path))
	pa_count (length pa_circle)
	pa_line (path 0.0 0.0 10.0 0.1 20.0 0.0 30.0 10.0 40.0 0.0))

;the filter, points nearer than the tolerance to the one before are let go
(defq pa_self (path-filter 0.5 (cat pa_circle) (cat pa_circle)))
(assert-true "a filter lets go of points" (< (length pa_self) pa_count))
(assert-list-eq "into an empty path, a smaller and a bigger, is the same as onto itself" (list pa_self pa_self pa_self)
	(map (# (path-filter 0.5 pa_circle %0)) (list (path) (path 1.0 2.0) (cat pa_circle pa_circle))))
(assert-list-eq "one point is that point" '(1.0 2.0) (path-filter 0.5 (path 1.0 2.0) (path 9.0 9.0 8.0 8.0)))
(assert-list-eq "no points is none" '() (path-filter 0.5 (path) (path 9.0 9.0)))
(assert-list-eq "a point on top of the last goes" '(0.0 0.0 5.0 0.0)
	(path-filter 0.5 (path 0.0 0.0 0.1 0.0 5.0 0.0) (path)))
;many times over, a write past the end of a path is found by what is next to it
(each! (lambda () (path-filter 0.5 pa_circle (path))) '() 0 200)
(assert-eq "it does not write past the end, and the source is as it was" pa_count (length pa_circle))

;simplify, a point is kept if it is further than the tolerance from the line without it
(defq pa_simple (path-simplify 0.5 pa_circle (path)))
(assert-true "simplify lets go of points" (< (length pa_simple) pa_count))
(assert-list-eq "and keeps the whole of a round shape" '(16 176 16 176) (pa-box pa_simple))
(assert-list-eq "a point off the line is kept, one on it is not" '(0.0 0.0 20.0 0.0 30.0 10.0 40.0 0.0)
	(path-simplify 1.0 pa_line (path)))
(assert-list-eq "with a tolerance bigger than all of it only the ends are" '(0.0 0.0 40.0 0.0)
	(path-simplify 20.0 pa_line (path)))
(assert-list-eq "two points are those two" '(1.0 2.0 3.0 4.0) (path-simplify 1.0 (path 1.0 2.0 3.0 4.0) (path)))
;a big shape, the squares of its distances do not fit in 32 bits of fixed
(defq pa_big (path-gen-arc 2000.0 2000.0 0.0 +fp_2pi 1500.0 (path)))
(assert-list-eq "a big shape is kept whole" '(500 3500 500 3500) (pa-box (path-simplify 0.5 pa_big (path))))

;a line as dashes: 100 long, dashes of 10 with gaps of 5, from its start
(defq pa_dashes (path-dash (path 0.0 0.0 100.0 0.0) 10.0 5.0))
(assert-list-eq "7 dashes of 10 with gaps of 5, the first from the start, the last cut by the end" '(7 (0 0 10 0) (15 0 25 0) (90 0 100 0))
	(cat (list (length pa_dashes)) (map (# (map (# (n2i (+ %0 0.5))) %0)) (list (first pa_dashes) (second pa_dashes) (last pa_dashes)))))
;a dash goes round a corner, its points the corner's too
(defq pa_corner (path-dash (path 0.0 0.0 8.0 0.0 8.0 8.0) 10.0 5.0))
(assert-list-eq "a dash round a corner keeps the corner" '(0 0 8 0 8 2) (map (# (n2i (+ %0 0.5))) (first pa_corner)))
;closed, round back to the start: a square of side 10, dashes of 10 and gaps of 10
(defq pa_square (path-dash (path 0.0 0.0 10.0 0.0 10.0 10.0 0.0 10.0) 10.0 10.0 :t))
(assert-list-eq "a square closed, 40 round, is two dashes of 10 and two gaps, the last side dashed too" '((0 0 10 0) (10 10 0 10))
	(map (# (map (# (n2i (+ %0 0.5))) %0)) pa_square))
(assert-eq "a single point is no dashes" 0 (length (path-dash (path 1.0 1.0) 4.0 4.0)))

;what took a node down, 2026-11-23, now refused by the bindings: an arc of
;a radius less than 0 divided without end, and an odd number of numbers
;read or wrote past the path's end
(assert-error "an arc of a radius less than 0 is refused" (path-gen-arc 10.0 10.0 0.0 +fp_2pi -4.0 (path)) {(path-gen-arc cx cy start end radius dst) wrong_types})
(assert-true "and of 0, a point, is made" (> (length (path-gen-arc 10.0 10.0 0.0 +fp_2pi 0.0 (path))) 0))
(assert-error "a matrix over an odd path is refused" (mat3x2-vec2-mul (mat3x2 1.0 0.0 10.0 0.0 1.0 20.0) (path 1.0 2.0 3.0) (path 1.0 2.0 3.0)) {(mat3x2-vec2-mul m3x2 src dst) wrong_types})
(assert-error "and into a dst shorter than its src" (mat3x2-vec2-mul (mat3x2 1.0 0.0 10.0 0.0 1.0 20.0) (path 1.0 2.0 3.0 4.0) (path 1.0 2.0)) {(mat3x2-vec2-mul m3x2 src dst) wrong_types})
(assert-error "simplify of an odd path is refused" (path-simplify 0.1 (path 0.0 0.0 1.0 3.0 2.0 0.0 3.0 3.0 4.0 0.0 9.0) (path)) {(path-simplify tol src dst) wrong_types})
(assert-error "a filter of one" (path-filter 0.1 (path 0.0 0.0 1.0 3.0 2.0 0.0 9.0) (path)) {(path-filter tol src dst) wrong_types})

;an SVG path's d as SVG has it, 2026-11-23: its numbers of every form, an
;arc's flags of one character each, and drawn up to its first error
(defun pa-differ (make pairs) (filter (lambda ((a b)) (nql (str (make a)) (str (make b)))) pairs))
(assert-list-eq "a number from a point, a second point or a sign begins the next, a plus, and an exponent" '()
	(pa-differ path-svg '(("M 0.5 0.5" "M.5.5") ("M 5.5 .3" "M5.5.3") ("M 10 -20" "M10-20") ("M 3 4" "M+3 4") ("M 100 -25 0.1" "M1e2-2.5E+1 1e-1"))))
(assert-list-eq "arc flags written together, an arc of all of them, and what ends it: a flag not 0 or 1, a character not of a path" '()
	(pa-differ path-svg '(("a 25 25 0 1 1 25 25" "a25 25 0 1125 25") ("M 10 -20 A 5.5 .3 -4 0 1 0 -.1" "M10-20A5.5.3-4 010-.1")
		("a 25 25 0" "a 25 25 0 6 0 -25 25") ("M 0 0 L 5" "M 0 0 L 5 # 7"))))
(assert-list-eq "a set that is not whole is not drawn, nor what is after it, nor a command of no set, and numbers after a close end it" '()
	(pa-differ path-gen-paths '(("M 10 10 L 20 20" "M 10 10 L 20 20 30 L 40 40") ("M 10 10 L 20 20" "M 10 10 L 20 20 L")
		("M 0 0 L 9 9 Z" "M 0 0 L 9 9 Z 4 4 L 1 1"))))
(assert-list-eq "a path not begun by a move is nothing" '() (path-gen-paths "L 5 5"))
(assert-eq "after a close, a new path from where it began"
	(str (list (list :t (path 0.0 0.0 10.0 0.0 0.0 0.0)) (list :nil (path 0.0 0.0 0.0 10.0))))
		(str (path-gen-paths "M 0 0 L 10 0 Z L 0 10")))

;the angle of a vector, and the A of an SVG path, an arc of an ellipse from
;one point to another
(defun pa-off (wants gots tol)
	; (pa-off wants gots tol) -> list, what was wanted and got where they differ by more
	(filter (lambda ((want got)) (> (abs (- want got)) tol)) (map (const list) wants gots)))
(assert-list-eq "the angle of a vector, round from the x axis to the y axis, and of none at all, none" '()
	(pa-off '(0.0 0.7854 1.5708 2.3562 3.1416 -1.5708 -0.7854 0.9273 0.0)
		(map (lambda ((x y)) (path-angle x y))
			'((1.0 0.0) (1.0 1.0) (0.0 1.0) (-1.0 1.0) (-1.0 0.0) (0.0 -1.0) (1.0 -1.0) (300.0 400.0) (0.0 0.0))) 0.0002))
;from (100 0) to (0 100) with a radius of 100 there are four arcs, two
;circles and two ways round each, and the middle of each, large by sweep, is
;known
(assert-list-eq "the small arc and the large, each way round" '(() () () ())
	(map (lambda ((large sweep mid))
			(defq pts (partition (path-gen-earc 100.0 0.0 100.0 100.0 0.0 large sweep 0.0 100.0 (path 100.0 0.0)) 2))
			(pa-off (list mid mid) (elem-get pts (/ (length pts) 2)) 0.05))
		'((0.0 1.0 70.71) (0.0 0.0 29.29) (1.0 1.0 170.71) (1.0 0.0 -70.71))))
(defun pa-worst (cx cy r p)
	; (pa-worst cx cy r p) -> fixed, the furthest a point of it is off a circle
	(reduce (lambda (worst (x y)) (max worst (abs (- (sqrt (+ (* (- x cx) (- x cx)) (* (- y cy) (- y cy)))) r)))) (partition p 2) 0.0))
(assert-true "every point of half a circle of 500 is within a fiftieth of a pixel of it"
	(<= (pa-worst 0.0 0.0 500.0 (path-gen-earc -500.0 0.0 500.0 500.0 0.0 0.0 1.0 500.0 0.0 (path -500.0 0.0))) 0.02))
;short arcs of a big circle, a few thousandths of a turn each, as a pen
;draws on its way round
(defun pa-short (r)
	(defq worst 0.0)
	(each! (lambda () (defq a0 (* (n2q (!)) 0.0731) a1 (+ a0 (* (n2q (inc (% (!) 7))) 0.004))
			x0 (+ 400.0 (* r (cos a0))) y0 (+ 300.0 (* r (sin a0))))
		(setq worst (max worst (pa-worst 400.0 300.0 r
			(path-gen-earc x0 y0 r r 0.0 0.0 1.0 (+ 400.0 (* r (cos a1))) (+ 300.0 (* r (sin a1))) (path x0 y0)))))) '() 0 80)
	worst)
(assert-list-eq "eighty short arcs round a circle of 600, and of 30, are on it" '(:t :t) (list (< (pa-short 600.0) 0.1) (< (pa-short 30.0) 0.05)))
(assert-list-eq "it ends on the very point it was to: radii too small to reach, next to nowhere to go, nowhere, and no radius, a line"
	'((70.0 80.0) (179.99999 0.01) (3.0 4.0) (7.0 8.0))
	(map (lambda ((x1 y1 rx ry phi large sweep x2 y2))
			(defq p (path-gen-earc x1 y1 rx ry phi large sweep x2 y2 (path x1 y1)))
			(list (elem-get p -3) (last p)))
		'((0.0 0.0 5.0 6.0 0.5 1.0 0.0 70.0 80.0) (180.0 0.0 180.0 180.0 0.0 0.0 1.0 179.99999 0.01)
			(3.0 4.0 5.0 5.0 0.0 0.0 1.0 3.0 4.0) (0.0 0.0 0.0 6.0 0.0 1.0 0.0 7.0 8.0))))
(assert-list-eq "a radius below 0 is as one above" (path-gen-earc 0.0 0.0 5.0 6.0 0.5 1.0 0.0 7.0 8.0 (path))
	(path-gen-earc 0.0 0.0 -5.0 -6.0 0.5 1.0 0.0 7.0 8.0 (path)))
(defq pa_as (path-gen-paths "M 100 0 A 100 100 0 0 1 0 100 a 100 100 0 0 1 -100 -100 Z"))
(assert-list-eq "a path with an A and an a in it is one closed line, through where each ends" '(1 :t :t :t)
	(cat (list (length pa_as) (first (first pa_as))) (map (lambda (at) (if (some (# (empty? (pa-off at %0 0.01))) (partition (second (first pa_as)) 2)) :t))
		'((0.0 100.0) (-100.0 0.0)))))

;a rectangle with corners, the same radius both ways or not, onto what is there
(defq pa_rect (path-gen-rect 0.0 0.0 100.0 60.0 30.0 10.0 (path)))
(assert-list-eq "corners of an ellipse keep to the rectangle" '(0 100 0 60) (pa-box pa_rect))
(assert-true "each begins its own radius along and down" (every (lambda ((x y)) (some (lambda ((px py)) (and (< (abs (- x px)) 0.1) (< (abs (- y py)) 0.1))) (partition pa_rect 2)))
	'((30.0 0.0) (0.0 10.0) (0.0 50.0) (30.0 60.0) (70.0 60.0) (100.0 50.0) (100.0 10.0) (70.0 0.0))))
(assert-list-eq "with no radii it is put on the path given" '(9.0 9.0 0.0 0.0 0.0 5.0 5.0 5.0 5.0 0.0)
	(path-gen-rect 0.0 0.0 5.0 5.0 :nil :nil (path 9.0 9.0)))
