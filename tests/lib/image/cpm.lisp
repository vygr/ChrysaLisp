(report-header "CPM: saved and loaded in each type and packing, and what is not one")

(import "lib/image/cpm.inc")

(defun ip-canvas (w h rows)
	; (ip-canvas w h argbs) -> canvas
	(defq canvas (canvas-new w h))
	(pixmap-read (getf canvas +canvas_pixmap 0)
		(string-stream (apply (const cat) (map (# (char %0 +int_size)) rows))) 32)
	canvas)
(defun ip-pixels (canvas)
	; (ip-pixels canvas) -> str
	(defq out (string-stream (cat "")))
	(pixmap-write (getf canvas +canvas_pixmap 0) out 32)
	(str out))
(defun ip-file (canvas type &rest args)
	; (ip-file canvas type [rle lz4 ident]) -> str
	(defq out (string-stream (cat "")))
	(apply CPM-save (cat (list canvas out type) args))
	(str out))

(assert-list-eq "the bits a pixel takes, 12 and 15 made up to 16" '(16 16 16 24 32 8 1)
	(map (const cpm-bits) '(12 15 16 24 32 8 1)))

;a picture of 5 by 3, runs of a colour in it, and pixels all their own.
;Each channel's low bits are its high ones again, so 12 bits hold it
(defq ip_red 0xffff0000 ip_blue 0xff0000ff ip_grey 0xff888888
	ip_can (ip-canvas 5 3 (list ip_red ip_red ip_red ip_red ip_blue
			ip_blue ip_blue ip_grey 0xff112233 0xffeeddcc
			0xff000000 0xffffffff 0xff00ff00 ip_red ip_red))
	ip_all (ip-pixels ip_can))

(defun ip-differ (type)
	; (ip-differ type) -> ((rle lz4) ...)
	;the packings whose file does not say its size and type, or is not the
	;same picture read again
	(filter (lambda ((rle lz4))
			(defq file (ip-file ip_can type rle lz4))
			(nand (eql (str (list 5 3 type)) (str (CPM-info (string-stream file))))
				(eql ip_all (ip-pixels (CPM-load (string-stream file))))))
		'((:nil :nil) (:t :nil) (:nil :t) (:t :t))))
(assert-list-eq "the same picture of 32 bits, of 24 and of 12, plain, by runs, by lz4 and by both" '(() () ()) (map (const ip-differ) '(32 24 12)))

;alpha is kept by 32 bits, of a picture whose colours are not yet
;multiplied by it
(defq ip_clear (ip-canvas 2 1 (list 0 0x80402010)))
(setf (getf ip_clear +canvas_pixmap 0) +pixmap_type +pixmap_type_argb 0)
(assert-true "seen through, by 32 bits" (eql (ip-pixels ip_clear)
	(ip-pixels (CPM-load (string-stream (ip-file ip_clear 32))))))

;the head: 24 bits is 3 bytes a pixel after it
(defq ip_plain (ip-file ip_can 24))
(assert-list-eq "the head and the pixels, and how it begins" (list (+ +cpm_size (* 5 3 3)) "MPC.") (list (length ip_plain) (slice ip_plain 0 4)))
(assert-list-eq "a frame of a film is one" '(5 3 24) (CPM-info (string-stream (ip-file ip_can 24 :nil :nil "MLF."))))

(assert-list-eq "another kind of file, a head cut short and no stream, are of no size and not loaded" '(((-1 -1 -1) :nil) ((-1 -1 -1) :nil) ((-1 -1 -1) :nil))
	(map (lambda (file) (map (# (%0 (if file (string-stream file)))) (list CPM-info CPM-load)))
		(list (cat "GIF8" (slice ip_plain 4 -1)) (slice ip_plain 0 (dec +cpm_size)) :nil)))
