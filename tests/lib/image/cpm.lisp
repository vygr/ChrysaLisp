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

(each (lambda ((type what))
		(each (lambda ((rle lz4 how))
				(defq file (ip-file ip_can type rle lz4))
				(assert-list-eq (cat what how ", its size and type") (list 5 3 type) (CPM-info (string-stream file)))
				(assert-true (cat what how ", the same picture") (eql ip_all (ip-pixels (CPM-load (string-stream file))))))
			'((:nil :nil "") (:t :nil ", runs") (:nil :t ", lz4") (:t :t ", both"))))
	'((32 "32 bits") (24 "24 bits") (12 "12 bits")))

;alpha is kept by 32 bits, of a picture whose colours are not yet
;multiplied by it
(defq ip_clear (ip-canvas 2 1 (list 0 0x80402010)))
(setf (getf ip_clear +canvas_pixmap 0) +pixmap_type +pixmap_type_argb 0)
(assert-true "seen through, by 32 bits" (eql (ip-pixels ip_clear)
	(ip-pixels (CPM-load (string-stream (ip-file ip_clear 32))))))

;the head: 24 bits is 3 bytes a pixel after it
(defq ip_plain (ip-file ip_can 24))
(assert-eq "the head and the pixels" (+ +cpm_size (* 5 3 3)) (length ip_plain))
(assert-eq "it begins" "MPC." (slice ip_plain 0 4))
(assert-list-eq "a frame of a film is one" '(5 3 24) (CPM-info (string-stream (ip-file ip_can 24 :nil :nil "MLF."))))

(defq ip_not '(-1 -1 -1))
(assert-list-eq "another kind of file" ip_not (CPM-info (string-stream (cat "GIF8" (slice ip_plain 4 -1)))))
(assert-eq "is not loaded" :nil (CPM-load (string-stream (cat "GIF8" (slice ip_plain 4 -1)))))
(assert-list-eq "a head cut short" ip_not (CPM-info (string-stream (slice ip_plain 0 (dec +cpm_size)))))
(assert-eq "is not loaded" :nil (CPM-load (string-stream (slice ip_plain 0 (dec +cpm_size)))))
(assert-list-eq "no stream" ip_not (CPM-info :nil))
(assert-eq "nor loaded" :nil (CPM-load :nil))
