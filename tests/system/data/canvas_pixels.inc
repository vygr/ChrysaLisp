;what is on a canvas, for the tests of gui/canvas
(import "gui/canvas/lisp.inc")

(defun canvas-pixels (canvas)
	; (canvas-pixels canvas) -> (argb ...)
	;each pixel, a row after another
	(defq stream (memory-stream) pixmap (getf canvas +canvas_pixmap 0)
		size (* (getf pixmap +pixmap_width 0) (getf pixmap +pixmap_height 0)))
	(pixmap-write pixmap stream 32)
	(stream-seek stream 0 +from_start)
	(defq data (read-blk stream +max_int) off (- (length data) (* size +int_size)))
	(map! (# (get-uint data (+ off (* +int_size (!))))) '() 0 size))

(defun canvas-lit (pixels width)
	; (canvas-lit pixels width) -> (x y x1 y1 num)
	;the box round all that is not 0, and how many are not
	(defq x width y +max_int x1 0 y1 0 num 0)
	(each (lambda (argb)
		(when (/= argb 0)
			(defq px (% (!) width) py (/ (!) width))
			(setq x (min x px) y (min y py) x1 (max x1 (inc px)) y1 (max y1 (inc py)) num (inc num)))) pixels)
	(list x y x1 y1 num))
