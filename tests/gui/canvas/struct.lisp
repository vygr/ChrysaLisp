(report-header "Canvas fields: what one is made with is in them, and no flag is another's")
;nothing before it, so what it needs and does not import is an error here
(import "gui/canvas/struct.inc")
(import "gui/canvas/lisp.inc")

(defq cs_canvas (Canvas 10 7 3 +canvas_flag_antialias))
(. cs_canvas :set_color 0x12345678)
(assert-list-eq "its scale, its flags and its color, its clip, all of its pixels, a view the size it is shown, with no paint, nor a clip put on"
	(list (list 3 +canvas_flag_antialias 0x12345678) '(0 0 30 21) '(10 7) '(:nil :nil))
	(list (getf-> cs_canvas (+canvas_scale 0) (+canvas_flags 0) (+canvas_color 0))
		(getf-> cs_canvas (+canvas_cx 0) (+canvas_cy 0) (+canvas_cx1 0) (+canvas_cy1 0))
		(getf-> cs_canvas (+view_w 0) (+view_h 0))
		(getf-> cs_canvas (+canvas_span_data 0) (+canvas_clip_data 0))))

;a swap is given a mode and flags in the one number, and a read is below 0
(defq cs_modes (list +pixmap_mode_normal +pixmap_mode_glyph +pixmap_mode_greyscale)
	cs_flags (bit-mask +swap_flag_free +swap_flag_keep))
(assert-true "no mode of a swap has a flag of one in it, and a write with any is not a read"
	(every (# (and (= 0 (logand %0 cs_flags)) (< +swap_read (+ +swap_write %0 cs_flags)))) cs_modes))

;a gradient's paint: its head, 256 colors, then the row it works in
(. cs_canvas :set_linear 0.0 0.0 30.0 0.0 '((0.0 0xff000000) (1.0 0xffffffff)) +spread_repeat)
(defq cs_paint (getf cs_canvas +canvas_span_data 0))
(assert-list-eq "its spread, its first and last colors, then the row, as wide as its pixels" (list 2 0xff000000 0xffffffff (+ +paint_row (* 30 +int_size)))
	(list (getf cs_paint +paint_spread) (get-uint cs_paint +paint_lut) (get-uint cs_paint (- +paint_row +int_size)) (length cs_paint)))
