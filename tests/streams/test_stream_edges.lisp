(report-header "Stream Edges: empty streams, line ends, seeking, the reader")

(defun se-read (text &rest fns)
	; read from a stream of text with each function in turn
	(defq s (string-stream text))
	(map (# (%0 s)) fns))

; --- reading from an empty stream gives :nil ---
(test-cases
	(read-char (string-stream "")) :nil
	(read-line (string-stream "")) :nil
	(read-blk (string-stream "") 4) :nil
	(stream-avail (string-stream "")) 0)

; --- read-line, a last line needs no line end, an empty line is "" ---
(test-cases
	(read-line (string-stream "abc")) "abc"
	(se-read "a\nb\n" read-line read-line read-line) '("a" "b" :nil)
	(se-read "a\n\nb" read-line read-line read-line read-line) '("a" "" "b" :nil)
	(se-read "\n" read-line read-line) '("" :nil))

; --- read-char and read-blk run out cleanly ---
(defq se_s (string-stream "abcdef"))
(test-cases
	(se-read "ab" read-char read-char read-char) '(97 98 :nil)
	(read-blk se_s 2) "ab"
	;a block longer than what is left gives what is left
	(read-blk se_s 10) "cdef"
	(read-blk se_s 1) :nil
	(read-blk (string-stream "abc") 0) "")
;a count less than nought is no count: it wrote before the str it made
(assert-error "read-blk of -1" (read-blk (string-stream "abc") -1) {(read-blk stream bytes) not_valid_index})
(assert-error "read-blk of a large negative" (read-blk (string-stream "abc") -100000000) {(read-blk stream bytes) not_valid_index})

; --- stream-avail and stream-seek, whence 0 start, 1 current, 2 end ---
(defun se-seek (offset whence)
	(defq s (string-stream "abcdef"))
	(stream-seek s offset whence)
	(read-blk s 10))

(test-cases
	(stream-avail (string-stream "abc")) 3
	(se-seek 0 0) "abcdef"
	(se-seek 6 0) :nil)

(defq se_s (string-stream "abcdef"))
(read-char se_s)
(assert-eq "avail after a read" 5 (stream-avail se_s))

; --- writing ---
(defun se-write (fn &rest args)
	(defq s (string-stream (cat "")))
	(apply fn (cat (list s) args))
	(str s))

(test-cases
	(se-write write-char 65) "A"
	(se-write write-char (list 65 66)) "AB"
	;a width writes that many bytes, low byte first
	(se-write write-char 0x4241 2) "AB"
	(se-write write-blk "xyz") "xyz"
	(se-write write-blk "") ""
	(length (se-write write-line "")) 1
	;str of a stream gives what was written, not what there is to read
	(str (string-stream "abc")) "")

;what is neither a num nor a list of them is an error that is told, not a
;crash: the check of the arguments had lost them (2026-11-21)
(defun se-write-char (arg)
	; (se-write-char arg) -> :t
	(write-char (string-stream (cat "")) arg 1) :t)
(each (lambda (arg)
		(assert-error (cat "write-char of " (str arg)) (se-write-char arg) {(write-char stream list|num [width]) wrong_types}))
	(list "ab" (nums 65 66) (list) (list 65 "b")))
(assert-true "write-char of a list of nums writes" (se-write-char (list 65 66)))

; --- binary values round trip, signed and unsigned ---
(defq se_m (memory-stream))
(write-long se_m -1) (write-int se_m -1)
(stream-seek se_m 0 0)
(test-cases
	(read-long se_m) -1
	(read-int se_m) -1)

;a value that runs past the end is :nil
(defq se_m (memory-stream))
(write-byte se_m 1)
(stream-seek se_m 0 0)
(assert-eq "read-long past the end" :nil (read-long se_m))

(defq se_m (memory-stream))
(write-line se_m "a") (write-line se_m "b")
(stream-seek se_m 0 0)
(assert-list-eq "memory stream lines" '("a" "b" :nil)
	(list (read-line se_m) (read-line se_m) (read-line se_m)))

;bits written through a pool and flushed read back through another
(defq se_m (memory-stream) se_wpool (nums 0 0) se_rpool (nums 0 0))
(write-bits se_m se_wpool 0xA 4)
(write-bits se_m se_wpool 0x5 4)
(flush-bits se_m se_wpool)
(stream-seek se_m 0 0)
(assert-eq "read-bits 1" 0xA (read-bits se_m se_rpool 4))
(assert-eq "read-bits 2" 0x5 (read-bits se_m se_rpool 4))

; --- lines!, stops when the function gives non :nil ---
(defun se-lines (text &optional stop)
	(defq out (list))
	(lines! (lambda (line) (push out line) (eql line stop)) (string-stream text))
	out)

(test-cases
	(se-lines "") '()
	(se-lines "a\n\nb") '("a" "" "b"))

; --- the reader, nothing to read gives :nil ---
(defq se_r (string-stream "1 2 3"))
(test-cases
	(first (read (string-stream ""))) :nil
	(first (read (string-stream "   "))) :nil
	(first (read (string-stream "; comment"))) :nil
	(first (read (string-stream "42"))) 42
	(first (read (string-stream "(a (b) 1.5 :k)"))) '(a (b) 1.5 :k)
	(first (read se_r)) 1
	(first (read se_r)) 2
	(first (read se_r)) 3
	(first (read se_r)) :nil)

; --- files that are not there ---
(test-cases
	(file-stream "tests/no_such_file") :nil
	(load-stream "tests/no_such_file") :nil
	(load "tests/no_such_file") :nil
	(age "tests/no_such_file") 0)

; --- hex and utf8 ---
(test-cases
	(hex-encode "") ""
	(hex-decode "") ""
	(byte-to-hex-str 0) "00"
	(short-to-hex-str 255) "00FF"
	(int-to-hex-str 0) "00000000"		(int-to-hex-str 255) "000000FF"
	(int-to-hex-str -1) "FFFFFFFF"
	(long-to-hex-str -1) "FFFFFFFFFFFFFFFF"
	(length (num-to-utf8 0x20ac)) 3
	(length (num-to-utf8 0x1f600)) 4)

; --- an array of numbers written to a stream and read from one ---
(import "lib/streams/nums.inc")
(defq se_path (path 1.5 2.5 -3.25 1000000.125) se_ss (string-stream (cat "")))
(write-long se_ss 77)
(assert-eq "write-nums, the bytes of a path's elements" 32 (write-nums se_ss se_path))
(assert-eq "of an array of none, nothing" 0 (write-nums se_ss (path)))
(assert-eq "a floats is 4 bytes an element" 8 (write-nums se_ss (floats 1.5 2.5)))
(defq se_rs (string-stream (str se_ss)))
(assert-eq "a number before it" 77 (read-long se_rs))
(assert-true "read-nums, the path again" (eql se_path (read-nums se_rs 32 (path))))
(assert-eq "no bytes is the array as it was" 1 (length (read-nums se_rs 0 (path 9.0))))
(assert-eq "onto the end of what an array has, a floats" 3 (length (read-nums se_rs 8 (floats 0.5))))
(assert-eq "at the stream's end, none" :nil (read-nums se_rs 8 (path)))
;a raw array the same, at its own width
(defq se_ws (string-stream (cat "")))
(assert-eq "write-nums of an ints, 4 bytes an element" 12 (write-nums se_ws (ints 1 2 3)))
(assert-eq "of a shorts, 2" 4 (write-nums se_ws (shorts 4 5)))
(assert-eq "of a bytes, 1" 3 (write-nums se_ws (bytes 6 7 8)))
(defq se_ws (string-stream (str se_ws)))
(assert-eq "read-nums, the ints again" "(1 2 3)" (str (read-nums se_ws 12 (ints))))
(assert-eq "the shorts" "(9 4 5)" (str (read-nums se_ws 4 (shorts 9))))
(assert-eq "and the bytes" "(6 7 8)" (str (read-nums se_ws 3 (bytes))))
