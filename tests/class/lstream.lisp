(report-header "Streams: a stream read from Lisp functions, lisp-stream")

;a stream of pieces, that a function gives one at a time, and of where it is
(defq ls_parts (list "hello " "wor" "ld" "\nsecond line\n" "third")
	ls_all (apply (const cat) ls_parts))

(defun ls-pieces (pieces)
	;a state that fill and seek are given: the pieces, which is next, how
	;much of it is not wanted, and how many times it was asked
	(list pieces 0 0 0))

(defun ls-fill (st)
	(bind '(pieces at drop asked) st)
	(elem-set st 3 (inc asked))
	(when (< at (length pieces))
		(elem-set st 1 (inc at))
		(elem-set st 2 0)
		(slice (elem-get pieces at) drop -1)))

(defun ls-seek (st offset whence)
	;where the pieces begin, and so where it is and where the end is
	(bind '(pieces at drop asked) st)
	(defq starts (reduce (# (push %0 (+ (last %0) (length %1)))) pieces (list 0))
		pos (max 0 (min (last starts) (cond
					((= whence 0) offset)
					((= whence 1) (+ offset (elem-get starts at) drop))
					((+ (last starts) offset)))))
		to (some! (# (if (< pos (elem-get starts (inc (!)))) (!))) '() :nil 0 (length pieces)))
	(elem-set st 1 (ifn to (length pieces)))
	(elem-set st 2 (if to (- pos (elem-get starts to)) 0))
	pos)

(defun ls-open (pieces &optional no_seek)
	(defq st (ls-pieces pieces))
	(list st (if no_seek (lisp-stream `(lambda () (,ls-fill ',st)))
			(lisp-stream `(lambda () (,ls-fill ',st)) `(lambda (offset whence) (,ls-seek ',st offset whence))))))

;read
(bind '(ls_st ls_s) (ls-open ls_parts))
(assert-eq "nothing is asked for till it is read" 0 (elem-get ls_st 3))
(assert-list-eq "lines, one across three pieces, the last with no line end, and no more"
	'("hello world" "second line" "third" :nil)
	(list (read-line ls_s) (read-line ls_s) (read-line ls_s) (read-line ls_s)))

(bind '(ls_st ls_s) (ls-open ls_parts))
(read-char ls_s)
(assert-list-eq "a block, across pieces, and only the two that were wanted asked for" '("ello wo" 2)
	(list (read-blk ls_s 7) (elem-get ls_st 3)))
;what ends it
(assert-eq "no pieces, no chars" :nil (read-char (second (ls-open (list)))))
(defq ls_s (lisp-stream (lambda () "")))
(assert-eq "an empty str is the end" :nil (read-char ls_s))
(defq ls_s (lisp-stream (lambda () 42)))
(assert-eq "what is not a str is the end" :nil (read-char ls_s))
(defq ls_s (lisp-stream (lambda () (throw "no" 1))))
(assert-eq "a function that throws is the end" :nil (read-char ls_s))

;seek
(bind '(ls_st ls_s) (ls-open ls_parts))
(defun ls-seeks (&rest seeks)
	; (ls-seeks (offset whence len) ...) -> ((pos str) ...)
	;where each seek says it is, and what is read there
	(map (lambda ((offset whence len)) (list (stream-seek ls_s offset whence) (read-blk ls_s len))) seeks))
(assert-list-eq "sought from the start, nowhere, back and on from where it is: what was had and not read is not counted"
	'((6 "world") (11 "\n") (2 "llo") (7 "orld"))
	(ls-seeks (list 6 +from_start 5) (list 0 +from_here 1) (list -10 +from_here 3) (list 2 +from_here 4)))
(assert-list-eq "sought from the end, past the end and before the start" '((24 "third") (29 :nil) (0 "hello"))
	(ls-seeks (list -5 +from_end 5) (list 1000 +from_start 1) (list -1000 +from_start 5)))

(assert-eq "no seek function: it can not be sought" -1 (stream-seek (second (ls-open ls_parts :t)) 0 +from_start))
(defq ls_s (lisp-stream (lambda () "abc") (lambda (offset whence) :nil)))
(assert-eq "a seek function that gives no number: it was not" -1 (stream-seek ls_s 0 +from_start))
(defq ls_s (lisp-stream (lambda () "abc") (lambda (offset whence) (throw "no" 1))))
(assert-eq "nor one that throws" -1 (stream-seek ls_s 0 +from_start))

;many, made and let go of, and long ones
(defq ls_sum 0)
(times 2000 (setq ls_sum (+ ls_sum (read-char (second (ls-open (list "a" "b")))))))
(assert-eq "two thousand made, read once and let go of" (* 2000 (ascii-code "a")) ls_sum)
(defq ls_long (map! (# (pad "" 1000 (char (+ 65 (% (!) 26))))) '() 0 300) ls_count 0)
(bind '(ls_st ls_s) (ls-open ls_long))
(while (defq ls_block (read-blk ls_s 7777)) (setq ls_count (+ ls_count (length ls_block))))
(assert-eq "300,000 bytes in 300 pieces, read in blocks of another length" 300000 ls_count)

;two examples of docs/ai_digest/streams.md, "A Stream Of Your Own"
(import "lib/crypto/sums.inc")
(import "lib/streams/deflate.inc")

;what is written summed on its way to another stream
(defun summed-write (state data flush)
	(bind '(out &ignore) state)
	(elem-set state 1 (crc32 data (second state)))
	(write-blk out data)
	(if flush (stream-flush out)))
(defq to (memory-stream) state (list to 0)
	summed (lisp-stream '(lambda () :nil) :nil `(lambda (data flush) (,summed-write ',state data flush))))
(write-blk summed "The quick brown fox jumps over the lazy dog")
(stream-flush summed)
(assert-eq "summed" 0x414fa339 (second state))

;and anything that reads a stream reads one, native code too: inflate of a
;zlib stream given a byte at a time
(defq z (memory-stream))
(deflate-compress (string-stream "hello hello hello hello") z :t)
(stream-seek z 0 +from_start)
(defq zdata (read-blk z 1000) zat 0 back (memory-stream))
(defun byte-fill (data)
	(when (< zat (length data))
		(setq zat (inc zat))
		(slice data (dec zat) zat)))
(assert-eq "inflate a byte at a time" :t (inflate-decompress (lisp-stream `(lambda () (,byte-fill ',zdata))) back :t))
(stream-seek back 0 +from_start)
(assert-eq "what it was" "hello hello hello hello" (read-blk back 100))

;a fill that gives what is not a str, nor :nil, ends the stream of that
;fault: what is read before it is read, the reads see the end, and
;(stream-fault) gives what it was, so a reader can know it is not the end
;of what it reads. There is no throw in it
(defun fault-fill (state)
	(cond
		((first state) :lost)
		(:t (elem-set state 0 :t) "ab")))
(defun faulty () (lisp-stream `(lambda () (,fault-fill ',(list :nil)))))
(defq bad (faulty))
(assert-list-eq "read-blk before the fault, no fault while there is more, the end, and what the fill gave" '("ab" :nil :nil :lost)
	(list (read-blk bad 2) (stream-fault bad) (read-blk bad 2) (stream-fault bad)))
(setq bad (faulty))
(assert-list-eq "read-blk of more than there is has the part before the fault" '("ab" :lost)
	(list (read-blk bad 10) (stream-fault bad)))
(setq bad (faulty))
(assert-list-eq "read-char to the fault" (list (ascii-code "a") (ascii-code "b") :nil :lost)
	(list (read-char bad) (read-char bad) (read-char bad) (stream-fault bad)))
(setq bad (faulty))
(assert-list-eq "read-line to the fault" '("ab" :nil :lost) (list (read-line bad) (read-line bad) (stream-fault bad)))
(defq bad (lisp-stream '(lambda () :nil)))
(assert-list-eq "an end with no fault, as ever" '(:nil :nil) (list (read-blk bad 10) (stream-fault bad)))
(assert-eq "a stream of another kind has none" :nil (stream-fault (string-stream "x")))
