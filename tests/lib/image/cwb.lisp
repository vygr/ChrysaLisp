(report-header "CWB: a whiteboard document as a picture, its size, its background and its shapes")

(import "lib/image/cwb.inc")

(defun iw-file (width height &optional background)
	; (iw-file width height [background]) -> str
	;a document with a red box in the middle of its left half
	(defq doc (cwb-doc width height) out (string-stream (cat "")))
	(if background (. doc :insert :background background))
	(cwb-add doc (cwb-shape (cwb-d-rect 4 4 12 12) :fill 0xffff0000 :stroke 0 :width 0))
	(cwb-save doc out)
	(str out))
(defun iw-pixel (canvas x y)
	; (iw-pixel canvas x y) -> argb
	(bind '(w h) (. canvas :pref_size))
	(defq out (string-stream (cat "")))
	(pixmap-write (getf canvas +canvas_pixmap 0) out 32)
	(get-uint (str out) (* (+ (* y w) x) +int_size)))

(defq iw_can (CWB-load (string-stream (iw-file 32 16))))
(assert-list-eq "the size the document says, and the canvas is" '((32 16 32) (32 16)) (list (CWB-info (string-stream (iw-file 32 16))) (. iw_can :pref_size)))
(assert-list-eq "the box is there, round it is nothing" '(0xffff0000 0) (list (iw-pixel iw_can 8 8) (iw-pixel iw_can 24 8)))
(defq iw_can (CWB-load (string-stream (iw-file 32 16 0xff0000ff)) 2))
(assert-list-eq "on a background it was given, drawn at twice the size, it is the size it was, and the same picture" '((32 16) 0xffff0000 0xff0000ff)
	(list (. iw_can :pref_size) (iw-pixel iw_can 8 8) (iw-pixel iw_can 24 8)))

;a document of no size, one that has never been given one, is no picture
(assert-list-eq "no width, or no height, and it is not loaded" '((-1 -1 -1) :nil :nil)
	(list (CWB-info (string-stream (iw-file 0 16))) (CWB-load (string-stream (iw-file 0 16))) (CWB-load (string-stream (iw-file 32 0)))))
