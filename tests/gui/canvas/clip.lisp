(report-header "Clip: a fill kept to the runs of another, recorded from a fill, made one by and and or")

(import "gui/lisp.inc")

(defun cl-pixels (canvas)
	; (cl-pixels canvas) -> (data offset width)
	(defq stream (memory-stream) pixmap (getf canvas +canvas_pixmap 0) w (getf pixmap +pixmap_width 0))
	(pixmap-write pixmap stream 32)
	(stream-seek stream 0 +from_start)
	(defq d (read-blk stream 1000000))
	(list d (- (length d) (* w (getf pixmap +pixmap_height 0) +int_size)) w))

(defun cl-at (canvas x y)
	; (cl-at canvas x y) -> argb
	(bind '(d off w) (cl-pixels canvas))
	(get-uint d (+ off (* +int_size (+ (* y w) x)))))

(defun cl-canvas ()
	(. (defq canvas (Canvas 40 40)) :set_canvas_flags +canvas_flag_antialias)
	canvas)

(defun cl-runs (x y x1 y1)
	; (cl-runs x y x1 y1) -> runs
	;the run set of a box, recorded from its fill
	(defq canvas (cl-canvas) rec (nums))
	(canvas-clip canvas 2 rec)
	(. canvas :fpoly 0.0 0.0 +winding_none_zero (list (path x y x1 y x1 y1 x y1)))
	(canvas-clip canvas 0 :nil)
	(canvas-clip-runs rec))

(defun cl-fill (runs)
	; (cl-fill runs) -> canvas
	;the whole canvas filled white, kept to runs
	(defq canvas (cl-canvas))
	(. canvas :set_color +argb_white)
	(canvas-clip canvas 1 runs)
	(. canvas :fpoly 0.0 0.0 +winding_none_zero (list (path 0.0 0.0 40.0 0.0 40.0 40.0 0.0 40.0)))
	(canvas-clip canvas 0 :nil)
	canvas)

(defq cl_box (cl-runs 10.0 10.0 30.0 30.0))
(bind '(cl_y0 cl_rows &ignore) cl_box)
(assert-eq "a box recorded, its first row" 10 cl_y0)
(assert-eq "and its rows" 20 cl_rows)
(assert-eq "one run a row, x x1 coverage, after the rows' places"
	(+ 2 21 (* 20 3)) (length cl_box))
(assert-eq "nothing recorded, no rows" (nums 0 0 0) (canvas-clip-runs (nums)))
(assert-eq "rows with none between them have their places" (nums 3 4 0 1 1 1 2 1 2 128 4 6 64)
	(canvas-clip-runs (nums 3 1 2 128 6 4 6 64)))
(assert-error "a record not of whole runs" (canvas-clip-runs (nums 0 1 2)) {(canvas-clip-runs rec) wrong_types})
(assert-error "its rows going back up" (canvas-clip-runs (nums 5 0 1 128 4 0 1 128)) {(canvas-clip-runs rec) wrong_types})
(assert-error "a record that is not a nums" (canvas-clip-runs '(0 1 2 3)) {(canvas-clip-runs rec) wrong_types})

(defq cl_c (cl-fill cl_box))
(assert-eq "a fill kept to it, drawn in it" 0xffffffff (cl-at cl_c 20 20))
(assert-eq "and at its edge" 0xffffffff (cl-at cl_c 10 29))
(assert-eq "not left of it" 0 (cl-at cl_c 9 20))
(assert-eq "nor right" 0 (cl-at cl_c 30 20))
(assert-eq "nor above" 0 (cl-at cl_c 20 9))
(assert-eq "nor below" 0 (cl-at cl_c 20 30))
(assert-eq "nothing kept to no rows" 0 (cl-at (cl-fill (nums 0 0 0)) 20 20))

(defq cl_half (cl-fill (cl-runs 10.5 10.0 30.0 30.0)))
(assert-true "a pixel half in the clip, half covered"
	(<= 120 (>> (cl-at cl_half 10 20) 24) 136))

(defq cl_canvas (cl-canvas))
(. cl_canvas :set_color +argb_white)
(canvas-clip cl_canvas 1 cl_box)
(canvas-clip cl_canvas 0 :nil)
(. cl_canvas :fpoly 0.0 0.0 +winding_none_zero (list (path 0.0 0.0 40.0 0.0 40.0 40.0 0.0 40.0)))
(assert-eq "off, the span as it was, drawn everywhere" 0xffffffff (cl-at cl_canvas 2 2))

;two run sets made one
(defq cl_a (cl-runs 0.0 0.0 20.0 20.0) cl_b (cl-runs 10.0 10.0 30.0 30.0)
	cl_and (cl-fill (canvas-clip-merge cl_a cl_b :and))
	cl_or (cl-fill (canvas-clip-merge cl_a cl_b :or)))
(assert-eq "and, where both are" 0xffffffff (cl-at cl_and 15 15))
(assert-eq "not where only one is" 0 (cl-at cl_and 5 5))
(assert-eq "nor the other" 0 (cl-at cl_and 25 25))
(assert-eq "or, where either is" 0xffffffff (cl-at cl_or 5 5))
(assert-eq "the other" 0xffffffff (cl-at cl_or 25 25))
(assert-eq "and both" 0xffffffff (cl-at cl_or 15 15))
(assert-eq "not where neither is" 0 (cl-at cl_or 25 5))
(assert-eq "and with none is none" 0 (second (canvas-clip-merge cl_a (nums 0 0 0) :and)))
(assert-eq "or with none, the other" cl_a (canvas-clip-merge cl_a (nums 0 0 0) :or))
(assert-eq "a set and itself, itself" cl_box (canvas-clip-merge cl_box cl_box :and))
(assert-eq "runs of the same coverage side by side made one"
	(canvas-clip-merge (cl-runs 0.0 0.0 20.0 10.0) (cl-runs 20.0 0.0 30.0 10.0) :or)
	(cl-runs 0.0 0.0 30.0 10.0))

;what the binding refuses
(assert-error "a kind not known" (canvas-clip (cl-canvas) 3 (nums)) {(canvas-clip canvas kind data) wrong_types})
(assert-error "data not a nums" (canvas-clip (cl-canvas) 1 '(0 0 0)) {(canvas-clip canvas kind data) wrong_types})
(assert-error "a run set too short" (canvas-clip (cl-canvas) 1 (nums 0 1)) {(canvas-clip canvas kind data) wrong_types})
(assert-error "its rows less than none" (canvas-clip (cl-canvas) 1 (nums 0 -1 0)) {(canvas-clip canvas kind data) wrong_types})
(assert-error "its places falling" (canvas-clip (cl-canvas) 1 (nums 0 2 1 0 0 0 1 2 1 1 2)) {(canvas-clip canvas kind data) wrong_types})
(assert-error "its last row's runs past its end" (canvas-clip (cl-canvas) 1 (nums 0 1 0 2 0 1 128)) {(canvas-clip canvas kind data) wrong_types})

;a run set blurred, as SVG's feGaussianBlur
(defun cl-row (runs y)
	; (cl-row runs y) -> list
	;the coverage of each pixel of a row of a run set, 40 of them
	(defq out (list) r (canvas-clip-row runs y) i 0)
	(times 40 (push out 0))
	(while (< i (length r))
		(defq c (elem-get r (+ i 2)))
		(each! (# (elem-set out (!) c)) '() (elem-get r i) (elem-get r (inc i)))
		(setq i (+ i 3)))
	out)
(defun cl-total (runs)
	; (cl-total runs) -> num
	(bind '(& rows &ignore) runs)
	(defq t 0 i (+ rows 3))
	(while (< i (length runs))
		(setq t (+ t (* (- (elem-get runs (inc i)) (elem-get runs i)) (elem-get runs (+ i 2)))) i (+ i 3)))
	t)
(assert-eq "the boxes of a deviation of 3, SVG's" (nums 6 3 6 2 7 3) (canvas-clip-boxes 3.0))
(assert-eq "an odd box centred" (nums 7 3 7 3 7 3) (canvas-clip-boxes 3.5))
(assert-eq "under half a pixel, no blur" cl_box (canvas-clip-blur cl_box 0.2 0.2))
(assert-eq "nothing blurred is nothing" (nums 0 0 0) (canvas-clip-blur (nums 0 0 0) 3.0 3.0))
(defq cl_soft (canvas-clip-blur cl_box 3.0 3.0) cl_row (cl-row cl_soft 20))
(assert-true "blurred, the middle all there" (= 128 (elem-get cl_row 20)))
(assert-true "the edge about half" (<= 48 (elem-get cl_row 9) 80))
(assert-true "spread out past it" (< 0 (elem-get cl_row 5) 32))
(assert-true "the same each side" (= (elem-get cl_row 12) (elem-get cl_row 27)))
(assert-true "rising to the middle"
	(every (const <=) (slice cl_row 0 20) (slice cl_row 1 21)))
(assert-true "the coverage all kept, near enough"
	(< (abs (- (cl-total cl_soft) (cl-total cl_box))) (/ (cl-total cl_box) 100)))
(assert-true "more rows than it had" (> (second cl_soft) cl_rows))
(assert-true "across only, the rows as they were"
	(= (second (canvas-clip-blur cl_box 3.0 0.2)) cl_rows))
(assert-eq "a fill through it, soft" 0xffffffff (cl-at (cl-fill cl_soft) 20 20))
(assert-true "and faint outside the box" (< 0 (>> (cl-at (cl-fill cl_soft) 6 20) 24) 64))
(assert-error "a blur of what is not a run set" ((ffi "gui/canvas/lisp_clip_blur") (nums 0 2 1 0 0) 0 0 40 40 (canvas-clip-boxes 3.0)) {(canvas-clip-blur-runs runs x y w h boxes [clip]) wrong_types})
(assert-error "a box too wide" ((ffi "gui/canvas/lisp_clip_blur") cl_box 0 0 40 40 (nums 2000 0 1 0 1 0 1 0 1 0 1 0)) {(canvas-clip-blur-runs runs x y w h boxes [clip]) wrong_types})
(assert-error "boxes not twelve" ((ffi "gui/canvas/lisp_clip_blur") cl_box 0 0 40 40 (nums 3 1)) {(canvas-clip-blur-runs runs x y w h boxes [clip]) wrong_types})
(assert-error "a mask of no size" ((ffi "gui/canvas/lisp_clip_blur") cl_box 0 0 0 40 (canvas-clip-boxes 3.0)) {(canvas-clip-blur-runs runs x y w h boxes [clip]) wrong_types})
(defun cl-same (a b)
	; (cl-same a b) -> :t | :nil
	;two run sets of the same coverage, row by row, whatever their rows
	(every (# (eql (apply nums (cl-row a %0)) (apply nums (cl-row b %0)))) (map! (const !) '() 0 40)))
(assert-true "blurred kept to a clip, as blurred then and"
	(cl-same (canvas-clip-merge cl_soft cl_a :and) (canvas-clip-blur cl_box 3.0 3.0 cl_a)))
(assert-eq "and with no blur, and" (canvas-clip-merge cl_box cl_a :and)
	(canvas-clip-blur cl_box 0.2 0.2 cl_a))
(assert-error "a clip that is not a run set" ((ffi "gui/canvas/lisp_clip_blur") cl_box 0 0 40 40 (canvas-clip-boxes 3.0) (nums 0 2 1 0 0)) {(canvas-clip-blur-runs runs x y w h boxes [clip]) wrong_types})

;a clip with nothing in it, as a slice of no rows has: nothing is drawn, where a
;box over it wrote on past the end of the pixels
(each (lambda ((what clip))
	(each (lambda (flags)
		(defq canvas (Canvas 40 40))
		(. canvas :set_canvas_flags flags)
		(apply (const .) (cat (list canvas :set_clip) clip))
		(.-> canvas (:set_color +argb_white) (:fbox 3 5 30 30) (:plot 20 20)
			(:fpoly 0.0 0.0 +winding_none_zero (list (path 3.0 5.0 33.0 5.0 33.0 35.0 3.0 35.0)))
			(:fpoly 0.0 0.0 +winding_odd_even (list (path 3.0 5.0 33.0 5.0 33.0 35.0 3.0 35.0))))
		(bind '(d off &ignore) (cl-pixels canvas))
		(assert-eq (cat what ", flags " (str flags) ": nothing is drawn") :nil
			(some! (# (/= 0 (get-uint d (+ off (* +int_size (!)))))) '() :nil 0 (* 40 40))))
		(list 0 +canvas_flag_antialias)))
	(list (list "no rows" '(0 20 40 20)) (list "no columns" '(20 0 20 40))
		(list "no rows, at the end" '(0 40 40 40)) (list "nothing either way" '(20 20 20 20))))
