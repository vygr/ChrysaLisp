;stages, a pipeline of tasks a stream to a stream each: a picture saved and
;loaded by one, two and in either order, what a caller writes, and one
;whose ends are stages too
(report-header "Streams: stages, a task each, for pictures and for what is written")

(import "gui/canvas/lisp.inc")
(import "lib/streams/stages.inc")
(import "lib/streams/lz4.inc")

(defq ts_w 61 ts_h 37 ts_count (* ts_w ts_h)
	ts_rle (stage "lib/streams/rle.inc" 'rle-compress 32 8)
	ts_unrle (stage "lib/streams/rle.inc" 'rle-decompress 32 8 ts_count)
	ts_lz4 (stage '("lib/streams/lz4.inc") 'lz4-compress)
	ts_unlz4 (stage "lib/streams/lz4.inc" 'lz4-decompress))

(defun ts-pixels (canvas)
	; (ts-pixels canvas) -> str
	(defq out (string-stream (cat "")))
	(pixmap-write (getf canvas +canvas_pixmap 0) out 32)
	(str out))

(defun ts-picture ()
	; (ts-picture) -> canvas
	;runs of one colour, and some that are never the same
	(defq in (string-stream (cat "")) c (canvas-new ts_w ts_h))
	(each! (lambda () (write-blk in (char (+ 0xff000000 (if (= (logand (!) 64) 0) 0x102030 (* (!) 7919))) 4))) '() 0 ts_count)
	(stream-seek in 0 +from_start)
	(pixmap-read (getf c +canvas_pixmap 0) in 32)
	c)

(defq ts_from (ts-picture) ts_was (ts-pixels ts_from))
(assert-eq "the picture is all there" (* ts_count 4) (length ts_was))

(defun ts-there-and-back (save load)
	; (ts-there-and-back save load) -> (:t | :nil size)
	;is it the same again, and how long it was between
	(defq stream (memory-stream) to (canvas-new ts_w ts_h))
	(stages-save (getf ts_from +canvas_pixmap 0) 32 stream save)
	(defq size (stream-seek stream 0 +from_end))
	(stream-seek stream 0 +from_start)
	(list (and (stages-load stream (getf to +canvas_pixmap 0) 32 load) (eql ts_was (ts-pixels to))) size))

(each (lambda ((name save load))
		(bind '(same size) (ts-there-and-back save load))
		(assert-true (cat name ", saved and loaded, the same") same))
	(list (list "one stage" (list ts_lz4) (list ts_unlz4))
		(list "one stage, with what it is told" (list ts_rle) (list ts_unrle))
		(list "two" (list ts_rle ts_lz4) (list ts_unlz4 ts_unrle))))

;cut short, there is no picture in it
(assert-eq "nothing to load" :nil
	(stages-load (memory-stream) (getf (canvas-new ts_w ts_h) +canvas_pixmap 0) 32 (list ts_unlz4)))

; --- what the caller writes, let go of when it is all written ---

(defq ts_text (apply (const cat) (map! (lambda () (cat "line " (str (% (!) 7)) " of it\n")) '() 0 900))
	ts_sink (string-stream (cat "")) ts_pipe (stages-write ts_sink (list ts_lz4)))
(write-blk (first ts_pipe) ts_text)
(stream-flush (first ts_pipe))
(elem-set ts_pipe 0 :nil)
(assert-true "it says when all is written" (mail-read-timeout (second ts_pipe) +stages_patience))
(defq ts_packed (str ts_sink) ts_back (string-stream (cat "")))
(assert-true "it went through the stage" (< 0 (length ts_packed) (length ts_text)))
(lz4-decompress (string-stream ts_packed) ts_back)
(assert-eq "and is what was written" ts_text (str ts_back))

; --- one whose ends are stages: no stream into the first or out of the last ---

(defq ts_ends "tests/lib/streams/data/stage_ends.inc" ts_mbox (mail-mbox) ts_done (mail-mbox)
	ts_stages (list (stage ts_ends 'se-source "said at the start") ts_lz4 ts_unlz4
		(stage ts_ends 'se-sink (stage-mbox ts_mbox))))
(assert-true "it gives the stages back" (eql ts_stages (stages-run ts_stages ts_done)))
(assert-eq "from end to end" "said at the start" (mail-read ts_mbox))
(assert-eq "and it says it has finished" ":t" (str (mail-read ts_done)))
