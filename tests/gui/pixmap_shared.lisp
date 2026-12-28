(report-header "System: a pixmap with its pixels in shared memory")

(import "gui/lisp.inc")

(defun px-bytes (pixmap)
	;the pixels of a pixmap, as they are saved
	(defq stream (memory-stream))
	(pixmap-write pixmap stream 32)
	(stream-seek stream 0 +from_start)
	(read-blk stream 1000000))

(defq made (pixmap-shared 64 32 0) key (pixmap-key made) found (pixmap-shared 64 32 key))
(assert-true "made" made)
(assert-true "it has a key" (/= key 0))
(assert-true "found by its key" found)
(assert-eq "the one that found it has the key" key (pixmap-key found))
(assert-eq "one that was never made is not found" :nil (pixmap-shared 64 32 (+ key 1)))
(assert-eq "one that is smaller than asked for is not found" :nil (pixmap-shared 640 320 key))
(assert-true "two keys differ" (/= key (pixmap-key (pixmap-shared 64 32 0))))
(assert-eq "a plain pixmap has no key" 0 (pixmap-key (getf (Canvas 8 8) +canvas_pixmap 0)))
;its pixels are the block of a buf, and the buf is the one that has the key
(import "class/buf/lisp.inc")
(assert-true "its pixels are a buf's" (buf? (pixmap-buf made)))
(assert-eq "the buf has the key" key (buf-key (pixmap-buf made)))
(assert-eq "as big as its pixels" (* 64 32 4) (buf-size (pixmap-buf made)))
(assert-eq "a plain pixmap has no buf" :nil (pixmap-buf (getf (Canvas 8 8) +canvas_pixmap 0)))

;drawn on through one, seen through the other, and the same as a canvas
;that has its pixels to itself
(defq a (Canvas-pixmap made) b (Canvas-pixmap found) plain (Canvas 64 32) empty (px-bytes made))
(each (lambda (canvas)
		(.-> canvas (:fill 0xff102030) (:set_color 0xffff8040) (:fbox 5 6 20 10)
			(:set_color 0xff00ff00) (:plot 60 30))) (list b plain))
(assert-true "drawing changed it" (nql (px-bytes made) empty))
(assert-eq "what one draws the other has" (px-bytes found) (px-bytes made))
(assert-eq "the same as a plain canvas" (px-bytes (getf plain +canvas_pixmap 0)) (px-bytes made))

;the one that made it goes. The other keeps the pixels, the name has gone
(defq before (px-bytes found))
(setq a :nil made :nil)
(assert-eq "the pixels outlast the one that made them" before (px-bytes found))
;Windows has no way to let go of a name that is still held, there the key
;goes with the last to hold it
(unless (eql (os) 'Windows)
	(assert-eq "the key went with the one that made it" :nil (pixmap-shared 64 32 key)))
(setq b :nil found :nil)
(assert-eq "the key has gone when no one holds it" :nil (pixmap-shared 64 32 key))

;a shader drawn straight into a pixmap is the same as one shaded into a
;string and put there a pixel at a time
(import "lib/gpu/vp.inc")
(defq program (shader-compile (shader-read (string-stream
				"(defun main :vec4 (:vec2 frag) (vec4 (/ (:x frag) 64.0) (/ (:y frag) 32.0) 0.25 1.0))")))
	native (shader-vp program) frame (shader-vp-frame program native (list))
	direct (pixmap-shared 64 32 0) other (Canvas 64 32))
(each (lambda ((x y x1 y1))
		(shader-vp-draw native frame direct x y x1 y1 32)
		(. other :tile (shader-vp-argb native frame x y x1 y1 32) x y x1 y1))
	'((0 0 64 8) (0 8 64 20) (0 20 30 32) (30 20 64 32)))
;the pixels are the shader's own, to the bit
(assert-eq "a shader drawn straight into a pixmap" (shader-vp-argb native frame 0 0 64 8 32)
	(slice (px-bytes direct) 0 (* 64 8 4)))
;and the same as a tile put there by :tile, which premultiplies on the way
(assert-eq "the same as a tile put there"
	(px-bytes direct) (px-bytes (getf other +canvas_pixmap 0)))
(assert-true "and it is a picture" (nql (px-bytes direct) (px-bytes (getf (Canvas 64 32) +canvas_pixmap 0))))
(assert-eq "a tile that is not inside the pixmap is not drawn" :nil (shader-vp-draw native frame direct 0 0 65 8 32))

;the alpha is full on whatever main gave, unless it is asked for, and then
;the pixel is main's own, for a shader that is to be seen through. A byte
;is the nearest to 255 of the float, as a GPU writes one
(defq program (shader-compile (shader-read (string-stream
				"(defun main :vec4 (:vec2 frag) (vec4 0.5 0.25 0.0 0.5))")))
	native (shader-vp program) frame (shader-vp-frame program native (list))
	seen (Canvas 4 4))
(shader-vp-draw native frame (getf seen +canvas_pixmap 0) 0 0 4 4 4)
(assert-list-eq "alpha full on" '(0 64 128 255)
	(map! (const code) (list (px-bytes (getf seen +canvas_pixmap 0))) 0 4))
(shader-vp-draw native frame (getf seen +canvas_pixmap 0) 0 0 4 4 4 :t)
(assert-list-eq "the alpha main gave" '(0 64 128 128)
	(map! (const code) (list (px-bytes (getf seen +canvas_pixmap 0))) 0 4))

;pixels read back, 32 bits each, are those that were written, to the bit,
;what follows them left on the stream, over the edge of its buffers too
(each (lambda ((w h))
		(defq from (Canvas w h) to (Canvas w h) stream (memory-stream))
		(times (* w h) (.-> from (:set_color (+ (* (!) 0x01030507) 0x7f)) (:plot (% (!) w) (/ (!) w))))
		(pixmap-write (getf from +canvas_pixmap 0) stream 32)
		(write-blk stream "after")
		(stream-seek stream 0 +from_start)
		(assert-true (str "read " w " by " h) (pixmap-read (getf to +canvas_pixmap 0) stream 32))
		(assert-eq (str "as written " w " by " h) (px-bytes (getf from +canvas_pixmap 0)) (px-bytes (getf to +canvas_pixmap 0)))
		(assert-eq (str "the stream left after them " w " by " h) "after" (read-blk stream 5)))
	'((1 1) (3 5) (64 32) (129 67)))
(assert-eq "too few for it, none" :nil
	(pixmap-read (getf (Canvas 4 4) +canvas_pixmap 0) (string-stream (cat "0123456789")) 32))
(assert-eq "one short of it, none" :nil
	(pixmap-read (getf (Canvas 4 4) +canvas_pixmap 0) (string-stream (slice (px-bytes (getf (Canvas 4 4) +canvas_pixmap 0)) 0 63)) 32))

;the clip of a canvas, set from Lisp, keeps a draw to a slice of the rows
(defq whole (Canvas 64 32) part (Canvas 64 32))
(assert-list-eq "a clip is cut down to the pixmap" '(0 8 64 32) (. (. part :set_clip -5 8 100 100) :get_clip))
(.-> part (:set_clip 0 8 64 16) (:set_color 0xff405060) (:fbox 0 0 64 32))
(.-> whole (:set_color 0xff405060) (:fbox 0 8 64 8))
(assert-eq "a draw is kept to the clip" (px-bytes (getf whole +canvas_pixmap 0)) (px-bytes (getf part +canvas_pixmap 0)))

;a child keeps what it found of the app's pixels, found again only when
;the key or the size it is asked for is not the one it was found by
(defq made (pixmap-shared 16 8 0) key (pixmap-key made) held (list)
	kept (pixmap-attach held 16 8 key))
(assert-eq "attached by the key" key (pixmap-key kept))
(assert-true "kept, not found again" (eql kept (pixmap-attach held 16 8 key)))
(assert-eq "no key is none" :nil (pixmap-attach held 16 8 0))
(assert-true "the key again, found again" (nql kept (pixmap-attach held 16 8 key)))
(defq held (list) kept (canvas-attach held 16 8 1 key +canvas_flag_antialias))
(assert-eq "a canvas attached by the key" key (canvas-key kept))
(assert-eq "with the flags asked for" +canvas_flag_antialias (logand (getf kept +canvas_flags 0) +canvas_flag_antialias))
(assert-true "a canvas kept" (eql kept (canvas-attach held 16 8 1 key +canvas_flag_antialias)))
(assert-eq "a canvas of no key is none" :nil (canvas-attach held 16 8 1 0))
