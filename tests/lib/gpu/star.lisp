(report-header "GPU: stars drawn on a canvas, and a flat view of them")

(import "lib/gpu/star.inc")

(defq st_size 48 st_middle 24d +st_near 0.0001d +st_down 20d)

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
(defq st_shape (star-shape 10d +st_down 4d 2d))
(assert-list-eq "eight corners, a corner by its radii, every one on the ellipse" '(16 ((10.0 22.0) (14.0 20.0)) :t) (list
	(length st_shape)
	(list (slice st_shape 0 2) (map! (# (n2q (/ (n2d (n2i (+ (* (n2d %0) 8d) 0.5d))) 8d))) (list st_shape) 4 6))
	(if (every (lambda ((x y))
	(defq dx (/ (- (n2d x) 10d) 4d) dy (/ (- (n2d y) +st_down) 2d))
	(< (abs (- (+ (* dx dx) (* dy dy)) 1d)) 0.001d)) (partition st_shape 2)) :t)))

(defq st_a (list 0d 1d) st_b (list 4d 1d))
(assert-list-eq "a mix is the one, the other and between, a colour's channels are no more than all of it, a spike's way is a pixel long, and the four are a cross, a spike is the longer the brighter its star, and by its own part" (list (list st_a st_b (list 1d 1d)) :t :t :t) (list
	(map (# (star-mix st_a st_b %0)) (list 0d 1d 0.25d))
	(if (every (# (every (# (and (= 3 (length %0)) (every (# (<= 0d %0 1d)) %0))) %0))
	(list star_faint_hues star_middling_hues star_bright_hues)) :t)
	(and (every (lambda ((x y)) (< (abs (- (+ (* x x) (* y y)) 1d)) +st_near)) star_spikes)
	(every (lambda (at) (< (abs (reduce (# (+ %0 (elem-get %1 at))) star_spikes 0d)) +st_near)) '(0 1)) :t)
	(< 0d (star-spike 0d 0d)
	(star-spike 0d 1d) (star-spike 1d 1d))))

(defq st_dot (st-drawn (# (star-dot %0 st_middle st_middle 2d 4d +argb_white))))
(assert-true "a dot is all of its colour in the middle, and none past its edge" (and (= 255 (st-at st_dot 24 24)) (= 0 (st-at st_dot 24 30) (st-at st_dot 24 17))))
(assert-true "stretched across" (and (= 255 (st-at st_dot 30 24) (st-at st_dot 17 24)) (= 0 (st-at st_dot 33 24) (st-at st_dot 14 24))))
(defq st_stars (map (# (st-drawn %0)) (list (# (star-faint %0 st_middle st_middle 1d 0d 0.5d))
		(# (star-faint %0 st_middle st_middle 1d 1d 0.5d))
		(# (star-middling %0 st_middle st_middle 1d 1d 0.5d))
		(# (star-bright %0 st_middle st_middle 1d 1d 0.5d +st_down star_spikes))))
	st_sums (map (# (reduce (const +) %0 0)) st_stars))
(assert-true "a faint one, a brighter, a middling and a bright each more light than the last" (apply (const <) (cat (list 0) st_sums)))
(assert-true "a bright one's core is white hot, its spikes out along their ways, thin to nothing"
	(progn (defq lit (last st_stars)) (and (> (st-at lit 24 24) 240) (< 0 (st-at lit 33 36) (st-at lit 28 29)) (= 0 (st-at lit 40 24)))))

(defq st_view (lambda (seed) (st-drawn (# (stars-view %0 st_size st_size seed)))))
(assert-list-eq "a view is the same of the same seed, and not of another, there are stars, and mostly sky, none in a view too small for one" '(:t :t 0) (list
	(and (eql (st_view 5) (st_view 5)) (nql (st_view 5) (st_view 6)) :t)
	(< 0 (length (filter (# (> %0 0)) (st_view 5))) (/ (* st_size st_size) 4))
	(reduce (const max) (st-drawn (# (stars-view %0 16 16 5))))))
