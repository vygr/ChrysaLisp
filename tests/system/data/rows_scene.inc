;a picture of boxes for tests/lib/gpu/render_rows.lisp, drawn by it and by the
;children of its farm
(import "gui/canvas/lisp.inc")
(import "lib/gpu/render_rows.inc")

(defq +rw_width 64 +rw_height 61)

;what a frame is of: how many boxes, and what they are shifted by
(structure +rw_frame 0
	(uint count shift))

(defun rw-draw (canvas frame y y1)
	; (rw-draw canvas frame y y1) -> num
	(bind '(count shift) (getf-> frame +rw_frame_count +rw_frame_shift))
	(.-> canvas (:set_clip 0 y +rw_width y1) (:set_color +argb_black) (:fbox 0 y +rw_width (- y1 y)))
	(each! (lambda ()
		(defq at (% (+ shift (* (!) 7)) +rw_height))
		(.-> canvas (:set_color (+ +argb_black (* (inc (!)) 0x10305))) (:fbox (* (!) 3) at 9 11))) '() 0 count)
	count)
