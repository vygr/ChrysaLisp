(report-header "GPU: stars drawn on a canvas, and a flat view of them")

(import "lib/gpu/star.inc")

(defq st_size 48 st_middle (const (n2d 24)) +st_near (n2d 0.0001) +st_down (n2d 20))

(defun st-lit (argb)
	;the most of its colours
	(reduce (# (max %0 (logand 0xff (>> argb %1)))) '(0 8 16) 0))

(defun st-drawn (draw)
	; (st-drawn draw) -> nums
	;how bright each pixel of a black canvas is once it is drawn on, (draw canvas)
	(defq canvas (Canvas st_size st_size) out (memory-stream))
	(. canvas :fill +argb_black)
	(. canvas :set_canvas_flags +canvas_flag_antialias)
	(draw canvas)
	(pixmap-write (getf canvas +canvas_pixmap 0) out 32)
	(stream-seek out 0 +from_start)
	(defq n (* st_size st_size) all (read-blk out 1000000) data (slice all 0 (* n +int_size)))
	(reduce! (# (push %0 (st-lit (get-uint data (* (!) +int_size))))) '() (nums) 0 n))
(defun st-at (lit x y)
	(elem-get lit (+ (* y st_size) x)))

;an ellipse of eight sides, 4 across and 2 up, its first corner down from its
;middle, 10 20, the third across from it
(defq st_shape (star-shape +double_10 +st_down +double_4 +double_2))
(assert-eq "eight corners" 16 (length st_shape))
(assert-list-eq "a corner by its radii" '((10.0 22.0) (14.0 20.0)) (list (slice st_shape 0 2) (map! (# (n2q (/ (n2d (n2i (+ (* (n2d %0) +double_8) +double_1/2))) +double_8))) (list st_shape) 4 6)))
(assert-true "every one on the ellipse" (every (lambda ((x y))
	(defq dx (/ (- (n2d x) +double_10) +double_4) dy (/ (- (n2d y) +st_down) +double_2))
	(< (abs (- (+ (* dx dx) (* dy dy)) +double_1)) (const (n2d 0.001)))) (partition st_shape 2)))

(defq st_a (list +double_0 +double_1) st_b (list +double_4 +double_1))
(assert-list-eq "a mix is the one, the other and between" (list st_a st_b (list +double_1 +double_1))
	(map (# (star-mix st_a st_b %0)) (list +double_0 +double_1 +double_1/4)))
(assert-true "a colour's channels are no more than all of it" (every (# (every (# (and (= 3 (length %0)) (every (# (<= +double_0 %0 +double_1)) %0))) %0))
	(list star_faint_hues star_middling_hues star_bright_hues)))
(assert-true "a spike's way is a pixel long, and the four are a cross" (and (every (lambda ((x y)) (< (abs (- (+ (* x x) (* y y)) +double_1)) +st_near)) star_spikes)
	(every (lambda (at) (< (abs (reduce (# (+ %0 (elem-get %1 at))) star_spikes +double_0)) +st_near)) '(0 1))))
(assert-true "a spike is the longer the brighter its star, and by its own part" (< +double_0 (star-spike +double_0 +double_0)
	(star-spike +double_0 +double_1) (star-spike +double_1 +double_1)))

(defq st_dot (st-drawn (# (star-dot %0 st_middle st_middle +double_2 +double_4 +argb_white))))
(assert-true "a dot is all of its colour in the middle, and none past its edge" (and (= 255 (st-at st_dot 24 24)) (= 0 (st-at st_dot 24 30) (st-at st_dot 24 17))))
(assert-true "stretched across" (and (= 255 (st-at st_dot 30 24) (st-at st_dot 17 24)) (= 0 (st-at st_dot 33 24) (st-at st_dot 14 24))))
(defq st_stars (map (# (st-drawn %0)) (list (# (star-faint %0 st_middle st_middle +double_1 +double_0 +double_1/2))
		(# (star-faint %0 st_middle st_middle +double_1 +double_1 +double_1/2))
		(# (star-middling %0 st_middle st_middle +double_1 +double_1 +double_1/2))
		(# (star-bright %0 st_middle st_middle +double_1 +double_1 +double_1/2 +st_down star_spikes))))
	st_sums (map (# (reduce (const +) %0 0)) st_stars))
(assert-true "a faint one, a brighter, a middling and a bright each more light than the last" (apply (const <) (cat (list 0) st_sums)))
(assert-true "a bright one's core is white hot, its spikes out along their ways, thin to nothing"
	(progn (defq lit (last st_stars)) (and (> (st-at lit 24 24) 240) (< 0 (st-at lit 33 36) (st-at lit 28 29)) (= 0 (st-at lit 40 24)))))

(defq st_view (lambda (seed) (st-drawn (# (stars-view %0 st_size st_size seed)))))
(assert-true "a view is the same of the same seed, and not of another" (and (eql (st_view 5) (st_view 5)) (nql (st_view 5) (st_view 6))))
(assert-true "there are stars, and mostly sky" (< 0 (length (filter (# (> %0 0)) (st_view 5))) (/ (* st_size st_size) 4)))
(assert-eq "none in a view too small for one" 0 (reduce (const max) (st-drawn (# (stars-view %0 16 16 5)))))
