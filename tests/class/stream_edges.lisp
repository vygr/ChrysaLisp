(report-header "Stream Edges: empty streams, line ends, counts out of range, files not there")

(defun se-read (text &rest fns)
	; read from a stream of text with each function in turn
	(defq s (string-stream text))
	(map (# (%0 s)) fns))

; --- read-line, a last line needs no line end, an empty line is "" ---
(test-cases
	(se-read "a\nb\n" read-line read-line read-line) '("a" "b" :nil)
	(se-read "a\n\nb" read-line read-line read-line read-line) '("a" "" "b" :nil))

; --- read-char and read-blk run out cleanly ---
(assert-list-eq "read-char runs out" '(97 98 :nil) (se-read "ab" read-char read-char read-char))
;a block longer than what is left gives what is left
(assert-list-eq "read-blk runs out, and of none" '("ab" "cdef" :nil "")
	(se-read "abcdef" (# (read-blk %0 2)) (# (read-blk %0 10)) (# (read-blk %0 1)) (# (read-blk %0 0))))
;a count less than nought is no count: it wrote before the str it made
(assert-error "read-blk of -1" (read-blk (string-stream "abc") -1) {(read-blk stream bytes) not_valid_index})

; --- what there is to read ---
(defq se_s (string-stream "abcdef"))
(read-char se_s)
(assert-eq "avail after a read" 5 (stream-avail se_s))

; --- writing ---
(defun se-write (fn &rest args)
	(defq s (string-stream (cat "")))
	(apply fn (cat (list s) args))
	(str s))

(test-cases
	(se-write write-char (list 65 66)) "AB"
	;a width writes that many bytes, low byte first
	(se-write write-char 0x4241 2) "AB"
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
	(list "ab" (list) (list 65 "b")))

;a value that runs past the end is :nil
(defq se_m (memory-stream))
(write-byte se_m 1)
(stream-seek se_m 0 +from_start)
(assert-eq "read-long past the end" :nil (read-long se_m))

;bits written through a pool and flushed read back through another
(defq se_m (memory-stream) se_wpool (nums 0 0) se_rpool (nums 0 0))
(write-bits se_m se_wpool 0xA 4)
(write-bits se_m se_wpool 0x5 4)
(flush-bits se_m se_wpool)
(stream-seek se_m 0 +from_start)
(assert-list-eq "read-bits" '(0xA 0x5) (list (read-bits se_m se_rpool 4) (read-bits se_m se_rpool 4)))

(assert-eq "lines! of a text of none" :nil (lines! (lambda (line) :t) (string-stream "")))

; --- files that are not there ---
(test-cases
	(file-stream "tests/no_such_file") :nil
	(load-stream "tests/no_such_file") :nil
	(load "tests/no_such_file") :nil
	(age "tests/no_such_file") 0)

