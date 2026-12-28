;what a view draws, read back from its list of draws, gui/ctx/class.vp, for
;the tests of gui/: no window, no GUI, nothing is put on a screen
(import "gui/view/struct.inc")

;as the +ctx_op of gui/ctx/class.inc, which is of the assembler
(enums +draws_op 0
	(enum color box filled blit))

(defun draws-rect (longs at)
	; (draws-rect longs at) -> (x y w h)
	;a rect is two longs, an int each half
	(bind '(xy wh) (slice longs at (+ at 2)))
	(list (>>> (<< xy 32) 32) (>>> xy 32) (>>> (<< wh 32) 32) (>>> wh 32)))

(defun draws-ops (view &optional from)
	; (draws-ops view [from]) -> ((op arg ...) ...)
	;all that is in the list of a view, or from a long of it on: the color
	;argb, the box and the filled x y w h, the blit x y w h argb sx sy sw sh
	(defq longs (map (const identity) (ifn (getf view +view_draws 0) '())) at (ifn from 0) out (list))
	(while (< at (length longs))
		(case (elem-get longs at)
			(+draws_op_color
				(push out (list :color (elem-get longs (inc at))))
				(setq at (+ at 2)))
			(+draws_op_blit
				(push out (cat '(:blit) (draws-rect longs (inc at)) (list (elem-get longs (+ at 4)))
					(draws-rect longs (+ at 5))))
				(setq at (+ at 7)))
			(:t (push out (cat (list (if (= (elem-get longs at) +draws_op_box) :box :filled))
					(draws-rect longs (inc at))))
				(setq at (+ at 3)))))
	out)

(defun draws-of (view)
	; (draws-of view) -> ((op arg ...) ...)
	;what a :draw of the view adds to its list
	(defq from (length (ifn (getf view +view_draws 0) '())))
	(. view :draw)
	(draws-ops view from))

(defun draws-filled (ops)
	; (draws-filled ops) -> ((argb x y w h) ...)
	;each filled box and the color it is
	(defq argb 0 out (list))
	(each (lambda ((op &rest args))
			(case op
				(:color (setq argb (first args)))
				(:filled (push out (cat (list argb) args)))))
		ops)
	out)

(defun draws-counts (boxes w h)
	; (draws-counts boxes w h) -> (num ...)
	;how many of the boxes, (x y w h), each pixel of w by h is in, a row
	;after another
	(defq counts (fill (nums) (* w h) 0))
	(each (lambda ((bx by bw bh))
			(each! (lambda ()
					(defq row (* (!) w))
					(each! (# (elem-set counts (!) (inc %0))) (list counts)
						(+ row (max 0 (min w bx))) (+ row (max 0 (min w (+ bx (max 0 bw)))))))
				'() (max 0 (min h by)) (max 0 (min h (+ by (max 0 bh))))))
		boxes)
	counts)

(defun draws-region (view region)
	; (draws-region view region) -> ((x y w h) ...)
	;the boxes of a region of a view, +view_opaque_region or
	;+view_dirty_region
	(defq from (length (ifn (getf view +view_draws 0) '())))
	(. view :ctx_filled_region region)
	(map (const rest) (draws-ops view from)))
