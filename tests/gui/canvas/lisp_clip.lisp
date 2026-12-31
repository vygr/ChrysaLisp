(report-header "Clip bindings: a clip or a capture put on over another, over a paint, and let go of")
;nothing before it, so what it needs and does not import is an error here
(import "gui/canvas/lisp.inc")
(import "./././system/data/canvas_pixels.inc")

(defq lc_box (list (path 0.0 0.0 6.0 0.0 6.0 3.0 0.0 3.0)) lc_middle (nums 1 1 0 1 2 4 128))
(defun lc-fill (canvas) (. canvas :fpoly 0.0 0.0 +winding_odd_even lc_box))
(defun lc-lit (canvas) (canvas-lit (canvas-pixels canvas) 6))

(defq lc_canvas (Canvas 6 3) lc_first (nums) lc_second (nums))
(. lc_canvas :set_color +argb_white)
(canvas-clip lc_canvas 2 lc_first)
(lc-fill lc_canvas)
(assert-list-eq "a capture is of each row, y x x1 coverage, and draws nothing" (list (nums 0 0 6 128 1 0 6 128 2 0 6 128) 0) (list (cat lc_first) (last (lc-lit lc_canvas))))
(lc-fill lc_canvas)
(canvas-clip lc_canvas 2 lc_second)
(lc-fill lc_canvas)
(assert-list-eq "a second fill is after the first, and a capture put on over one has it alone" '(24 12) (map (const length) (list lc_first lc_second)))
(canvas-clip lc_canvas 1 lc_middle)
(lc-fill lc_canvas)
(assert-list-eq "a clip put on over that draws, in its runs, and nothing more is recorded" '((2 1 4 2 2) 12) (list (lc-lit lc_canvas) (length lc_second)))
(canvas-clip lc_canvas 0 :nil)
(lc-fill lc_canvas)
(assert-list-eq "taken off, all of it is drawn, taken off again is nothing" (list '(0 0 6 3 18) lc_canvas) (list (lc-lit lc_canvas) (canvas-clip lc_canvas 0 :nil)))

;over a paint, the paint's colors in the clip's runs
(defq lc_paint (Canvas 6 3) lc_plain (Canvas 6 3))
(each (lambda (canvas clip)
		(. canvas :set_linear 0.0 0.0 6.0 0.0 '((0.0 0xff000000) (1.0 0xffffffff)) +spread_pad)
		(canvas-clip canvas (if clip 1 0) clip)
		(lc-fill canvas))
	(list lc_paint lc_plain) (list lc_middle :nil))
(assert-list-eq "a gradient in a clip is the same gradient, where the clip is"
	(map (# (if (find (!) '(8 9)) %0 0)) (canvas-pixels lc_plain)) (canvas-pixels lc_paint))

;what it holds, it lets go of
(defun lc-held () (list (getf lc_middle +obj_count 0) (getf lc_second +obj_count 0)))
(defq lc_was (lc-held) lc_holder (Canvas 6 3) lc_now (list))
(canvas-clip lc_holder 1 lc_middle)
(push lc_now (lc-held))
(canvas-clip lc_holder 2 lc_second)
(push lc_now (lc-held))
(setq lc_holder :nil)
(bind '(lc_a lc_b) lc_was)
(assert-list-eq "a clip put on is held, till another is, or the canvas goes" (list (list (inc lc_a) lc_b) (list lc_a (inc lc_b)) lc_was) (push lc_now (lc-held)))

;the box of a run set, and a row of it
(assert-list-eq "its box, and none of no rows" '((2 1 4 2) :nil) (list (canvas-clip-bounds lc_middle) (canvas-clip-bounds (nums 5 0 0))))
(assert-list-eq "a row of it, and those it has not" (list (nums 2 4 128) (nums) (nums))
	(map (# (canvas-clip-row lc_middle %0)) '(1 0 2)))

(assert-error "a kind less than none" (canvas-clip lc_canvas -1 lc_middle) "(canvas-clip canvas kind data) wrong_types")
(assert-error "a view for a canvas" (canvas-clip (View) 0 :nil) "(canvas-clip canvas kind data) wrong_types")
(assert-error "a mask wider than there is" ((ffi "gui/canvas/lisp_clip_blur") lc_middle 0 0 8193 1 (canvas-clip-boxes 3.0))
	"(canvas-clip-blur-runs runs x y w h boxes [clip]) wrong_types")
