(report-header "Streams: flm, a film written a frame at a time, and read as a reel of packets")

(import "gui/lisp.inc")
(import "lib/media/flm.inc")

(defun flm-made (n)
	;a small frame, a box that moves and changes colour with its number
	(defq canvas (Canvas 48 32))
	(.-> canvas (:fill 0xff203040)
		(:set_color (+ 0xff000000 (* n 0x101820))) (:fbox (* n 5) (+ 2 n) 12 9)
		(:set_color 0xffffffff) (:plot (- 47 n) 30)))

(defun flm-pixels (canvas)
	;the pixels of a canvas, by way of a copy, premultiplied as a frame of
	;a film is once it has been drawn on
	(defq copy (Canvas 48 32) stream (memory-stream))
	(. copy :resize canvas)
	(pixmap-write (getf copy +canvas_pixmap 0) stream 32)
	(stream-seek stream 0 +from_start)
	(read-blk stream 100000))

(defun flm-play (reel)
	;every frame of a reel, in order, as pixels
	(defq codec (flm-codec reel))
	(map! (# (flm-pixels (flm-decode codec (flm-packet reel (!)) (!)))) '() 0 (. reel :find :frames)))

(defun flm-film (format)
	; (flm-film format) -> (stream frames), six frames written
	(defq out (memory-stream) film (flm-open out format 25))
	(each! (# (flm-add film (flm-made (!)))) '() 0 6)
	(list out (flm-close film)))
(defq fm_want (map! (# (flm-pixels (flm-made (!)))) '() 0 6))
(bind '(fm_out fm_count) (flm-film 32))
(defq fm_reel (flm-reel fm_out))
(assert-list-eq "six frames written, its version, a packet a frame and the rate it was made at" '(6 3 6 25)
	(list fm_count (. fm_reel :find :version) (. fm_reel :find :frames) (n2i (. fm_reel :find :rate))))
;the first whole, those after it each from the one before
(assert-list-eq "every frame played back to the bit, of 32 bits and of 24" (list fm_want fm_want)
	(list (flm-play fm_reel) (flm-play (flm-reel (first (flm-film 24))))))
(assert-true "frames that differ are told apart" (nql (first fm_want) (second fm_want)))
;shown at half size, the frames the same, the canvas half as big; a scale
;its size is not of is not taken
(defq fm_half (flm-codec fm_reel 2))
(assert-list-eq "a codec at half size, its canvas half as big, and a scale its size is not of, 5, is not taken" '(2 (24 16) 1)
	(list (. fm_half :find :scale) (. (. fm_half :find :canvas) :pref_size) (. (flm-codec fm_reel 5) :find :scale)))
(assert-eq "its frames the same, before they are made smaller" (elem-get fm_want 3)
	(progn (flm-frame fm_half 3) (defq hp (memory-stream))
		(pixmap-write (getf (. fm_half :find :canvas) +canvas_pixmap 0) hp 32) (stream-seek hp 0 +from_start) (read-blk hp 100000)))
;as a player has it, a frame by its number, on and back, round to the first,
;and on
(defq fm_codec (flm-codec fm_reel))
(assert-list-eq "frames by number, as a player asks" (map (# (elem-get fm_want %0)) '(0 1 4 2 2 5 0))
	(map (# (flm-pixels (flm-frame fm_codec %0))) '(0 1 4 2 2 5 0)))
;the same film as an older version was: no packets, version 2. It is made this
;version again, and plays the same
(defun flm-older (out)
	(stream-seek out 0 +from_start)
	(defq whole (read-blk out 10000000) old (cat (slice whole 0 8) (char 2 4) (slice whole 12 28)) at 28)
	(while (< at (length whole))
		(defq len (code whole 4 at))
		(setq old (cat old (slice whole (+ at 4) (+ at 4 len))) at (+ at 4 len)))
	(string-stream old))
(defq fm_again (memory-stream))
(assert-list-eq "an older film is made this version, and plays the same" (list 6 fm_want)
	(list (flm-convert (flm-older fm_out) fm_again 25) (flm-play (flm-reel fm_again))))

;the reel layer finds the kind by the name
(assert-true "a film is a kind of reel, and shows as a picture of its first frame" (and (some (# (eql (first %0) ".flm")) *reel_kinds*)
	(canvas-load "apps/media/films/data/cradle.flm" +load_flag_noswap)))
