(report-header "Canvas: a box, a point and a clip, kept to the pixels there are")

(import "gui/lisp.inc")
(import "./././system/data/canvas_pixels.inc")

(defq +cc_width 40 +cc_height 30)

(defun cc-canvas ()
	(. (defq canvas (Canvas +cc_width +cc_height)) :set_color +argb_white)
	canvas)

(defun cc-box (clip x y w h)
	; (cc-box clip x y w h) -> (x y x1 y1 num)
	;what a white box of a canvas of that clip, :nil for none, leaves on it
	(defq canvas (cc-canvas))
	(if clip (apply (const .) (cat (list canvas :set_clip) clip)))
	(. canvas :fbox x y w h)
	(canvas-lit (canvas-pixels canvas) +cc_width))

(defun cc-over (x y w h)
	; (cc-over x y w h) -> num
	;how many of a box's pixels are on the canvas
	(* (max 0 (- (min (+ x w) +cc_width) (max x 0))) (max 0 (- (min (+ y h) +cc_height) (max y 0)))))

(assert-list-eq "a box is where it is" '(3 5 12 16 99) (cc-box :nil 3 5 9 11))
(assert-list-eq "a box over each edge is cut to it" '(0 0 40 30 1200) (cc-box :nil -7 -9 100 100))
(assert-list-eq "a box off the left, the right, the top, the bottom, of no width, no height, and less than none draws nothing" '(0 0 0 0 0 0 0)
	(map (lambda ((x y w h)) (last (cc-box :nil x y w h))) '((-20 5 20 5) (40 5 9 5) (5 -9 5 9) (5 30 5 9) (5 5 0 9) (5 5 9 0) (5 5 -3 -3))))
(assert-list-eq "a box is where both it and the clip are, and one beside the clip draws nothing" '((10 8 14 12 16) 0)
	(list (cc-box '(10 8 20 18) 2 3 12 9) (last (cc-box '(10 8 20 18) 20 8 9 9))))

;a clip with nothing in it, as a slice of no rows has: nothing is drawn, where a
;box over it wrote on past the end of the pixels
(assert-list-eq "a box, and a point, over a clip of no rows, of no columns, each at the end, and of nothing either way draw nothing" '((0 0) (0 0) (0 0) (0 0) (0 0))
	(map (lambda (clip)
			(defq canvas (cc-canvas))
			(apply (const .) (cat (list canvas :set_clip) clip))
			(. canvas :plot 20 20)
			(list (last (cc-box clip 3 5 30 24)) (last (canvas-lit (canvas-pixels canvas) +cc_width))))
		'((0 20 40 20) (20 0 20 30) (0 30 40 30) (40 0 40 30) (20 20 20 20))))

(assert-list-eq "a clip is cut to the pixels" '(0 4 40 30) (. (. (cc-canvas) :set_clip -5 4 99 99) :get_clip))
(assert-list-eq "one the wrong way round is not taken" '(0 0 40 30) (. (. (cc-canvas) :set_clip 20 4 10 9) :get_clip))

;a point is a box of one, over what is there: solid, and half of one
(each (lambda ((what argb))
	(bind '(points boxes) (map (lambda (kind)
		(defq canvas (cc-canvas))
		(. canvas :fill +argb_black)
		(. canvas :set_color argb)
		(each (lambda ((x y)) (if (eql kind :plot) (. canvas :plot x y) (. canvas :fbox x y 1 1)))
			'((0 0) (39 29) (7 11) (7 11) (-1 5) (40 5) (5 -1) (5 30)))
		(canvas-pixels canvas)) '(:plot :fbox)))
	(assert-true (cat what ": a point is a box of one, at the edges and past them, three pixels in all")
		(and (every (const =) points boxes) (= 3 (length (filter (# (/= %0 +argb_black)) points))))))
	(list (list "solid" 0xff102030) (list "half" 0x80ffffff)))

;half white over black is grey, the alpha of it one less for the rounding, and
;a colour of no alpha draws nothing
(defq cc_grey (cc-canvas))
(.-> cc_grey (:fill +argb_black) (:set_color 0x80ffffff) (:fbox 0 0 2 1) (:set_color 0xffffff) (:fbox 5 0 2 1))
(assert-list-eq "half of white over black, and white with no alpha" '(0xfe808080 0xfe808080 0xff000000 0xff000000)
	(map (# (elem-get (canvas-pixels cc_grey) %0)) '(0 1 5 6)))

;boxes at random, each the size it should be
(defq cc_bad 0)
(times 60
	(defq x (- (random 80) 20) y (- (random 70) 20) w (random 50) h (random 50))
	(if (/= (last (cc-box :nil x y w h)) (cc-over x y w h)) (++ cc_bad)))
(assert-eq "sixty boxes at random are each cut to the canvas" 0 cc_bad)
