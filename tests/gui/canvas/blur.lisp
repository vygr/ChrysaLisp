(report-header "Clip blur: three boxes across and three down, against the same worked out a pixel at a time")
;nothing before it, so what it needs and does not import is an error here
(import "gui/canvas/lisp.inc")

(ffi "gui/canvas/lisp_clip_blur" cb-blur)
(defq cb_none '(1 0 1 0 1 0))

(defun cb-runs (grid width x y)
	; (cb-runs grid width x y) -> runs
	;a run set of a grid of coverages, its corner at x y, a run a pixel
	(defq rec (nums))
	(each (lambda (cover) (if (/= cover 0)
				(push rec (+ y (/ (!) width)) (defq at (+ x (% (!) width))) (inc at) cover))) grid)
	(canvas-clip-runs rec))
(defun cb-grid (runs width height x y)
	; (cb-grid runs width height x y) -> (coverage ...)
	(defq out (fill (nums) (* width height) 0))
	(each! (lambda ()
			(defq row (!) run (canvas-clip-row runs (+ y row)))
			(each! (lambda ()
					(defq at (* (!) 3) cover (elem-get run (+ at 2)))
					(each! (lambda (&ignore) (elem-set out (!) cover)) (list out)
						(+ (* row width) (- (elem-get run at) x)) (+ (* row width) (- (elem-get run (inc at)) x))))
				'() 0 (/ (length run) 3)))
		'() 0 height)
	out)
(defun cb-box (line wide back)
	; (cb-box line wide back) -> line
	;each the mean of as many as the box is wide, from as far back as it
	;reaches, nothing off either end. A box of one is passed by
	(if (= wide 1) (setq back 0))
	(map! (lambda ()
			(defq from (- (!) back) sum 0)
			(each! (# (setq sum (+ sum %0))) (list line) (max 0 (min from (length line))) (max 0 (min (+ from wide) (length line))))
			(/ (+ sum (/ wide 2)) wide))
		'() 0 (length line)))
(defun cb-three (line boxes)
	(reduce (lambda (line (wide back)) (cb-box line wide back)) (partition boxes 2) line))
(defun cb-turn (grid width)
	; (cb-turn grid width) -> grid
	;its columns as rows
	(defq height (/ (length grid) width) out (list))
	(each! (lambda () (defq x (!)) (each! (lambda () (push out (elem-get grid (+ (* (!) width) x)))) '() 0 height)) '() 0 width)
	out)
(defun cb-lines (grid width boxes)
	(apply (const cat) (map (# (cb-three %0 boxes)) (partition grid width))))
(defun cb-want (grid width across down)
	; (cb-want grid width across down) -> (coverage ...)
	;coverage by 65536 as it is worked out
	(defq height (/ (length grid) width))
	(map (# (>> %0 16))
		(cb-turn (cb-lines (cb-turn (cb-lines (map (# (<< %0 16)) grid) width across) width) height down) height)))
(defun cb-made (grid width x y across down)
	(cb-grid (cb-blur (cb-runs grid width x y) x y width (/ (length grid) width) (apply (const nums) (cat (list) across down)))
		width (/ (length grid) width) x y))

;by hand, one pixel in the middle of seven
(defq cb_one '(0 0 0 126 0 0 0))
(assert-eq "a box of three, a third to each side" (nums 0 0 42 42 42 0 0) (cb-made cb_one 7 0 0 '(3 1 1 0 1 0) cb_none))
(assert-eq "a box of two that reaches back is on to the next" (nums 0 0 0 63 63 0 0) (cb-made cb_one 7 0 0 '(2 1 1 0 1 0) cb_none))
(assert-eq "one that does not, to the one before" (nums 0 0 63 63 0 0 0) (cb-made cb_one 7 0 0 '(2 0 1 0 1 0) cb_none))
(assert-eq "two boxes of three are a peak" (nums 0 14 28 42 28 14 0) (cb-made cb_one 7 0 0 '(3 1 3 1 1 0) cb_none))
(assert-eq "down as across" (nums 0 14 28 42 28 14 0) (cb-made cb_one 1 0 0 cb_none '(3 1 3 1 1 0)))

;grids at random, narrow and wide, boxes wider than they are too
(defun cb-boxes () (reduce (lambda (out &ignore) (push out (defq wide (inc (random 9))) (random (inc wide)))) '(0 0 0) (list)))
(defq cb_most 0)
(each (lambda ((width height))
		(times 4
			(defq grid (map! (lambda () (if (= (random 3) 0) (random 129) 0)) '() 0 (* width height)) across (cb-boxes) down (cb-boxes)
				x (- (random 40) 20) y (- (random 40) 20))
			(each (# (setq cb_most (max cb_most (abs (- %0 %1)))))
				(cb-want grid width across down) (cb-made grid width x y across down))))
	'((1 1) (1 6) (6 1) (2 5) (7 4) (12 9)))
(assert-true "each pixel is as it is worked out, or one off it by the rounding" (<= cb_most 1))
