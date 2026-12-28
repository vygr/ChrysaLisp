(report-header "Canvas fields: what one is made with is in them, and no flag is another's")
;nothing before it, so what it needs and does not import is an error here
(import "gui/canvas/struct.inc")
(import "gui/canvas/lisp.inc")

(defq cs_canvas (Canvas 10 7 3 +canvas_flag_antialias))
(. cs_canvas :set_color 0x12345678)
(assert-list-eq "its scale, its flags and its color" (list 3 +canvas_flag_antialias 0x12345678)
	(getf-> cs_canvas (+canvas_scale 0) (+canvas_flags 0) (+canvas_color 0)))
(assert-list-eq "its clip, all of its pixels" '(0 0 30 21)
	(getf-> cs_canvas (+canvas_cx 0) (+canvas_cy 0) (+canvas_cx1 0) (+canvas_cy1 0)))
(assert-list-eq "a view the size it is shown" '(10 7) (getf-> cs_canvas (+view_w 0) (+view_h 0)))
(assert-list-eq "with no paint, nor a clip put on" '(:nil :nil)
	(getf-> cs_canvas (+canvas_span_data 0) (+canvas_clip_data 0)))

;a swap is given a mode and flags in the one number, and a read is below 0
(defq cs_modes (list +pixmap_mode_normal +pixmap_mode_glyph +pixmap_mode_greyscale)
	cs_flags (bit-mask +swap_flag_free +swap_flag_keep))
(assert-true "no mode of a swap has a flag of one in it" (every (# (= 0 (logand %0 cs_flags))) cs_modes))
(assert-true "a write with any is not a read"
	(every (# (< +swap_read (+ +swap_write %0 cs_flags))) cs_modes))

;a gradient's paint: its head, 256 colors, then the row it works in
(assert-eq "its row is after its colors" (+ +paint_lut (* +paint_lut_size +int_size)) +paint_row)
(. cs_canvas :set_linear 0.0 0.0 30.0 0.0 '((0.0 0xff000000) (1.0 0xffffffff)) +spread_repeat)
(defq cs_paint (getf cs_canvas +canvas_span_data 0))
(assert-list-eq "its spread, and its first and last colors" '(2 0xff000000 0xffffffff)
	(list (getf cs_paint +paint_spread) (get-uint cs_paint +paint_lut) (get-uint cs_paint (- +paint_row +int_size))))
(assert-eq "and the row is as wide as its pixels" (+ +paint_row (* 30 +int_size)) (length cs_paint))
