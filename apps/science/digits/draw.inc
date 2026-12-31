;the charts, drawn on canvases: the loss as it trains and the tests, what
;the first hidden units have learnt to look for, and the confusion

(defq +chart_back 0xff12161c +chart_grid 0xff2a313c +chart_text 0xffc8d0dc
	+chart_loss 0xffffb040 +chart_valid 0xff40c060 +chart_test 0xffffffff +chart_steps 400)

;the most of a grey, the least top a row is scaled by, and how many right
;are a percent, a check's as many as if it was of a test's
(defq +grey_most (n2d 255) +top_least (n2d 0.0001) +percent (n2d (/ +mnist_test 100)))

;how far a chart's words are from its edges, and the room for those by the
;loss's two scales, the widest of them and as much again before the lines
(defq +chart_edge 6 +loss_room 52 +right_room 62)

;the foot of the scale of how many are right, a percentage, and that many
(defq +chart_floor 80 +chart_right_floor (/ (* +chart_floor +mnist_test) 100))

(defun draw-words (canvas text x y size colour)
	; (draw-words canvas text x y size colour)
	;words with their left at x and their foot at y
	(.-> canvas (:set_color colour)
		(:fpoly (n2q x) (n2q y) +winding_none_zero
			(map (const second) (outline-text text +nn_view_font (* size 2))))))

(defun draw-words-to (canvas text x y size colour)
	; (draw-words-to canvas text x y size colour) -> x
	;words with their right at x and their foot at y, and where their left is
	(draw-words canvas text (setq x (- x (nn-view-width text size))) y size colour)
	x)

(defun draw-line (canvas colour width points)
	; (draw-line canvas colour width (x y x y ...))
	(when (>= (length points) 4)
		(.-> canvas (:set_color colour)
			(:fpoly 0.0 0.0 +winding_none_zero
				(list (path-stroke-polyline (apply (const path) (map (const n2q) points))
					(n2q width) +join_round +cap_round +cap_round))))))

(defun draw-loss (canvas losses valids tests)
	; (draw-loss canvas losses valids tests)
	;the loss of each step, the last of them, the check of the kept back
	;part after each epoch, a line, and each test, a point, how many right
	;of +mnist_test on a scale of their own from +chart_floor to 100%
	(bind '(w h) (. canvas :pref_size))
	(defq x0 +loss_room y0 34 x1 (- w +right_room) y1 (- h 30)
		left (- x0 +chart_edge) edge (- w +chart_edge) shown (slice losses (max 0 (- (length losses) +chart_steps)) -1)
		first_step (- (length losses) (length shown))
		top (max +double_1/2 (reduce (const max) shown +double_0)))
	(.-> canvas (:fill +chart_back) (:set_color +chart_grid))
	(each! (lambda () (defq y (+ y0 (/ (* (!) (- y1 y0)) 4))) (. canvas :fbox x0 y (- x1 x0) 1)) '() 0 5)
	(draw-words canvas "loss" +chart_edge 16 11 +chart_loss)
	(draw-words-to canvas (double-to-str top 2) left (+ y0 4) 10 +chart_text)
	(draw-words-to canvas "0" left (+ y1 4) 10 +chart_text)
	(draw-words-to canvas "valid" (- (draw-words-to canvas "test" edge 16 11 +chart_test) 12) 16 11 +chart_valid)
	(draw-words-to canvas "100%" edge (+ y0 4) 10 +chart_text)
	(draw-words-to canvas (cat (str +chart_floor) "%") edge (+ y1 4) 10 +chart_text)
	(defq span (max 1 (dec (length shown))))
	(draw-line canvas +chart_loss 1.5
		(reduce (lambda (out v)
				(push out (+ x0 (/ (* (!) (- x1 x0)) span))
					(- y1 (n2i (* (/ (min v top) top) (n2d (- y1 y0)))))))
			shown (list)))
	(defq place (lambda (out (step right))
			(defq at (- step first_step))
			(if (>= at 0)
				(push out (+ x0 (/ (* at (- x1 x0)) span))
					(- y1 (/ (* (max 0 (- right +chart_right_floor)) (- y1 y0)) (const (- +mnist_test +chart_right_floor))))))
			out)
		points (reduce place valids (list)))
	(draw-line canvas +chart_valid 2.0 points)
	(each (lambda ((x y)) (.-> canvas (:set_color +chart_valid) (:fbox (- x 2) (- y 2) 5 5)))
		(partition points 2))
	(each (lambda ((x y)) (.-> canvas (:set_color +chart_test) (:fbox (- x 3) (- y 3) 7 7)))
		(partition (reduce place tests (list)) 2))
	(draw-words canvas (cat "steps " (str first_step) " to " (str (length losses))) x0 (- h 8) 10 +chart_text)
	(. canvas :swap +swap_write))

(defun draw-weight (canvas v top x y cell)
	; (draw-weight canvas v top x y cell)
	;a weight's square, warm where it wants ink and blue where it wants none
	(defq v (n2d v) k (min 255 (n2i (* (/ (abs v) top) +grey_most))))
	(when (> k 24)
		(.-> canvas (:set_color (if (> v +double_0)
				(+ 0xff000000 (<< k 16) (<< (/ (* k 176) 255) 8) 0x30)
				(+ 0xff000000 (<< (/ (* k 64) 255) 16) (<< (/ (* k 128) 255) 8) k)))
			(:fbox x y cell cell))))

(defun draw-features (canvas model params)
	; (draw-features canvas model params)
	;what the first layer has learnt to look for: of a dense one the
	;weights of its first 16 units, each its +mnist_side square, of a conv one each
	;filter, its k by k
	(.-> canvas (:fill +chart_back))
	(defq first_layer (first (nn-layers model)))
	(cond
		((and params (eql (first first_layer) :conv))
			(bind '(c & & k & & f &ignore) (elem-get first_layer +nn_layer_shape))
			(draw-words canvas "filters" 6 16 11 +chart_text)
			(defq n (* c k k) cell (/ 52 k))
			(each! (lambda ()
					(task-slice)
					(defq filter (!) row (slice params (* filter n) (* (inc filter) n))
						top (max +top_least (reduce (# (max %0 (abs (n2d %1)))) row +double_0))
						x0 (+ 6 (* (% filter 4) 58)) y0 (+ 26 (* (/ filter 4) 58)))
					(each (# (draw-weight canvas %0 top (+ x0 (* (% (!) k) cell)) (+ y0 (* (/ (!) k) cell)) cell)) row))
				'() 0 (min f 16)))
		(:t (draw-words canvas "hidden units" 6 16 11 +chart_text)
			(when params
				(each! (lambda ()
						;16 squares of 784 weights, the GUI is let in at each
						(task-slice)
						(defq unit (!) row (slice params (* unit +digits_inputs) (* (inc unit) +digits_inputs))
							top (max +top_least (reduce (# (max %0 (abs (n2d %1)))) row +double_0))
							x0 (+ 6 (* (% unit 4) 58)) y0 (+ 26 (* (/ unit 4) 58)))
						(each (# (draw-weight canvas %0 top (+ x0 (* (% (!) +mnist_side) 2)) (+ y0 (* (/ (!) +mnist_side) 2)) 2)) row))
					'() 0 16))))
	(. canvas :swap +swap_write))

(defun draw-confusion (canvas confusion right)
	; (draw-confusion canvas confusion right)
	;each digit it was, down, and each it was taken for, across, the share
	;of that digit taken for each, green right and red wrong
	(.-> canvas (:fill +chart_back))
	(draw-words canvas (if confusion (cat "test " (double-to-str (/ (n2d right) +percent) 2) "% right")
		"confusion") 6 16 11 +chart_text)
	(when confusion
		(each! (lambda ()
				(task-slice)
				(defq row (!) total (max 1 (reduce! (const +) (list confusion) 0
					(digits-confusion-at row 0) (digits-confusion-at (inc row) 0))))
				(draw-words canvas (str row) 8 (+ 44 (* row 19)) 10 +chart_text)
				(draw-words canvas (str row) (+ 30 (* row 20)) 238 10 +chart_text)
				(each! (lambda ()
						(defq n (elem-get confusion (digits-confusion-at row (!))) k (min 255 (/ (* n 255) total))
							k (if (> n 0) (max k 40) 0))
						(.-> canvas (:set_color (cond ((= n 0) +chart_grid) ((= (!) row)
								(+ 0xff000000 (<< (/ (* k 64) 255) 16) (<< k 8) (/ (* k 96) 255)))
								((+ 0xff000000 (<< k 16) (<< (/ (* k 72) 255) 8) (/ (* k 72) 255)))))
							(:fbox (+ 26 (* (!) 20)) (+ 30 (* row 19)) 18 17)))
					'() 0 +digits_outputs))
			'() 0 +digits_outputs))
	(. canvas :swap +swap_write))
