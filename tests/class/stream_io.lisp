(report-header "Streams & IO: read/write and files")

; --- read-xxx and write-xxx (Stream access) ---
(defq ms (memory-stream))

(write-byte  ms 0xAA)
(write-short ms 0xBBCC)
(write-int   ms 0xDDEEFF00)
(write-long  ms 0x1122334455667788)

(stream-seek ms 0 +from_start)

(assert-eq "read-ubyte" 0xAA (read-ubyte ms))
(assert-eq "read-ushort" 0xBBCC (read-ushort ms))
(assert-eq "read-uint" 0xDDEEFF00 (read-uint ms))
(assert-eq "read-long" 0x1122334455667788 (read-long ms))

; Test signed reads
(stream-seek ms 0 +from_start)
(write-byte ms -1)
(write-short ms -1)
(stream-seek ms 0 +from_start)
(assert-eq "read-byte signed"  -1 (read-byte ms))
(assert-eq "read-short signed" -1 (read-short ms))

;signed by the top bit of the last byte, never another
(stream-seek ms 0 +from_start)
(write-short ms 0x80ff)
(write-short ms 0x0100)
(write-int ms 0x7fffff01)
(stream-seek ms 0 +from_start)
(assert-eq "read-short of a top bit is negative" -32513 (read-short ms))
(assert-eq "read-short of a low bit is not" 256 (read-short ms))
(assert-eq "read-int of a low bit is not" 0x7fffff01 (read-int ms))

;the high byte first, as a file or the net has them
(defq bs (memory-stream))
(write-short-be bs 0x1234)
(write-int-be bs (list 0x80000001 7))
(write-long-be bs -2)
(write-char-be bs 0xabcdef 3)
(stream-seek bs 0 +from_start)
(assert-eq "write-*-be the high byte first" "12348000000100000007FFFFFFFFFFFFFFFEABCDEF"
	(hex-encode (read-blk bs 21)))
(stream-seek bs 0 +from_start)
(assert-eq "read-ushort-be" 0x1234 (read-ushort-be bs))
(assert-eq "read-uint-be" 0x80000001 (read-uint-be bs))
(assert-eq "read-int-be" 7 (read-int-be bs))
(assert-eq "read-long-be" -2 (read-long-be bs))
(assert-eq "read-char-be of 3" 0xabcdef (read-char-be bs -3))
(stream-seek bs 2 +from_start)
(assert-eq "read-int-be signed by its first byte" (- 1 0x80000000) (read-int-be bs))
(stream-seek bs 0 +from_start)
(assert-eq "read-short-be of a low first byte" 0x1234 (read-short-be bs))
(assert-eq "read-char-be signed of 3" (- 0x800000 0x1000000) (read-char-be bs 3))
(assert-eq "read-char-be past the end" :nil (read-char-be (string-stream "\x01") 2))

; Additional Stream tests
(defq ms2 (memory-stream))
(write-char ms2 (ascii-code "A"))
(write-blk ms2 "BC")
(stream-seek ms2 0 +from_start)
(assert-eq "read-char" (ascii-code "A") (read-char ms2))
(assert-eq "read-blk" "BC" (read-blk ms2 2))
(assert-eq "stream-avail" 0 (stream-avail ms2))

(stream-seek ms2 0 +from_start)
(write-line ms2 "Hello")
(stream-seek ms2 0 +from_start)
(read-line ms2)

; lines!
(stream-seek ms2 0 +from_start)
(defq line_count_test 0)
(assert-eq "lines! single eof return" :nil (lines! (lambda (l) (++ line_count_test) :nil) ms2))
(assert-eq "lines!" 1 line_count_test)

; lines! multi-line full iteration
(defq ms_lines (memory-stream))
(write-line ms_lines "Line 0")
(write-line ms_lines "Line 1")
(write-line ms_lines "Line 2")
(write-line ms_lines "Line 3")
(stream-seek ms_lines 0 +from_start)
(defq collected (list) indices (list))
(defq ret (lines! (# (push indices (!)) (push collected %0) :nil) ms_lines))
(assert-eq "lines! eof return" :nil ret)
(assert-eq "lines! count" 4 (length collected))
(assert-eq "lines! line 0" "Line 0" (first collected))
(assert-eq "lines! line 3" "Line 3" (elem-get collected 3))
(assert-eq "lines! idx 0" 0 (first indices))
(assert-eq "lines! idx 3" 3 (elem-get indices 3))

; lines! early breakout on non-nil return
(stream-seek ms_lines 0 +from_start)
(defq ret (lines! (# (if (eql %0 "Line 1") "Found Line 1")) ms_lines))
(assert-eq "lines! breakout value" "Found Line 1" ret)
(assert-eq "lines! stream pos after break" "Line 2" (read-line ms_lines))

; lines! start and end bounds
(stream-seek ms_lines 0 +from_start)
(setq collected (list))
(defq ret (lines! (# (push collected %0) :nil) ms_lines 1 3))
(assert-eq "lines! bounded return" :nil ret)
(assert-eq "lines! bounded count" 2 (length collected))
(assert-eq "lines! bounded start" "Line 1" (first collected))
(assert-eq "lines! bounded end" "Line 2" (second collected))

; lines! error propagation
(stream-seek ms_lines 0 +from_start)
(assert-error "lines! error propagation" (lines! (# (if (eql %0 "Line 1") (throw "test error"))) ms_lines) {test error})

; --- File and String Save/Load ---
(defq test_file_io "tests/scratch/tmp_test_file_io.txt")
(save "Hello World" test_file_io)
(assert-eq "save/load" "Hello World" (load test_file_io))
(defq fs_test (file-stream test_file_io))
(assert-true "file-stream" (not (nil? fs_test)))
(assert-eq "file-stream read" "Hello" (read-blk fs_test 5))
(pii-remove test_file_io)

;a file given another's name, the other replaced, in one step; a path not
;there not renamed
(defq io_pid (str (pii-pid)) io_a (cat "tests/scratch/test_io_rename_a_" io_pid ".txt")
	io_b (cat "tests/scratch/test_io_rename_b_" io_pid ".txt"))
(save "new" io_a)
(save "old" io_b)
(assert-eq "pii-rename over another" :t (pii-rename io_a io_b))
(assert-eq "pii-rename, the other replaced" "new" (load io_b))
(assert-eq "pii-rename, its first name gone" 0 (age io_a))
(assert-eq "pii-rename of a path not there" :nil (pii-rename io_a io_b))
(assert-eq "pii-rename to a name not there" :t (pii-rename io_b io_a))
(assert-eq "pii-rename, what it is kept" "new" (load io_a))
;a file written made to reach the disk, what it holds kept; a path not
;there not synced
(assert-eq "pii-fsync of a file" :t (pii-fsync io_a))
(assert-eq "pii-fsync, what it holds kept" "new" (load io_a))
(pii-remove io_a)
(assert-eq "pii-fsync of a path not there" :nil (pii-fsync io_a))

; --- print and prin, what they write and what they return ---
;the output is captured from a task of its own, so the terminal stays clean
(test-cases
	(test-output "(print)") "\n"
	(test-output "(print {a} 5 :k (list 1 {b}))") "a5:k(1 \qb\q)\n"
	(test-output "(prin)") ""
	(test-output "(prin {a} 5)") "a5"
	(test-output "(prin {a}) (prin {b}) (print) (print {c})") "ab\nc\n"
	;both return :nil
	(test-output "(prin (list (print {x}) (prin {y})))") "x\ny(:nil :nil)"
	(prin) :nil
	(prin "") :nil)

; --- lines! with a native function directly ---
;prin of an empty line writes nothing, so this stays off the terminal
(assert-eq "lines! prin directly" :nil (lines! prin (string-stream "\n\n\n") 0 2))
