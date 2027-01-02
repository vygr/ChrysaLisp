(report-header "Streams & IO: read/write and files")

; --- read-xxx and write-xxx (Stream access) ---
(defq ms (memory-stream))

(write-byte  ms 0xAA)
(write-short ms 0xBBCC)
(write-int   ms 0xDDEEFF00)
(write-long  ms 0x1122334455667788)

(stream-seek ms 0 +from_start)

(assert-list-eq "read-ubyte, read-ushort, read-uint and read-long" '(0xAA 0xBBCC 0xDDEEFF00 0x1122334455667788)
	(list (read-ubyte ms) (read-ushort ms) (read-uint ms) (read-long ms)))

;signed by the top bit of the last byte, never another
(stream-seek ms 0 +from_start)
(write-short ms 0x80ff)
(write-short ms 0x0100)
(write-int ms 0x7fffff01)
(write-byte ms -1)
(write-int ms -1)
(stream-seek ms 0 +from_start)
(assert-list-eq "read-short, read-int and read-byte are signed" '(-32513 256 0x7fffff01 -1 -1)
	(list (read-short ms) (read-short ms) (read-int ms) (read-byte ms) (read-int ms)))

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
(assert-list-eq "read-*-be, a ushort, a uint, an int, a long and a char of 3" '(0x1234 0x80000001 7 -2 0xabcdef)
	(list (read-ushort-be bs) (read-uint-be bs) (read-int-be bs) (read-long-be bs) (read-char-be bs -3)))
(stream-seek bs 2 +from_start)
(assert-eq "read-int-be signed by its first byte" (- 1 0x80000000) (read-int-be bs))
(stream-seek bs 0 +from_start)
(assert-list-eq "read-short-be of a low first byte, read-char-be of 3 signed" (list 0x1234 (- 0x800000 0x1000000))
	(list (read-short-be bs) (read-char-be bs 3)))
(assert-eq "read-char-be past the end" :nil (read-char-be (string-stream "\x01") 2))

; lines! to the end
(defq ms_lines (memory-stream))
(write-line ms_lines "Line 0")
(write-line ms_lines "Line 1")
(write-line ms_lines "Line 2")
(write-line ms_lines "Line 3")
(stream-seek ms_lines 0 +from_start)
(defq collected (list) indices (list))
(defq ret (lines! (# (push indices (!)) (push collected %0) :nil) ms_lines))
(assert-list-eq "lines! to the end, each line and its index" '(:nil ("Line 0" "Line 1" "Line 2" "Line 3") (0 1 2 3))
	(list ret collected indices))

; lines! early breakout on non-nil return
(stream-seek ms_lines 0 +from_start)
(defq ret (lines! (# (if (eql %0 "Line 1") "Found Line 1")) ms_lines))
(assert-list-eq "lines! stopped, and where the stream is" '("Found Line 1" "Line 2") (list ret (read-line ms_lines)))

; lines! start and end bounds
(stream-seek ms_lines 0 +from_start)
(setq collected (list))
(defq ret (lines! (# (push collected %0) :nil) ms_lines 1 3))
(assert-list-eq "lines! from 1 to 3" '(:nil ("Line 1" "Line 2")) (list ret collected))

; lines! error propagation
(stream-seek ms_lines 0 +from_start)
(assert-error "lines! error propagation" (lines! (# (if (eql %0 "Line 1") (throw "test error"))) ms_lines) {test error})

; --- File and String Save/Load ---
(defq test_file_io "tests/scratch/tmp_test_file_io.txt")
(save "Hello World" test_file_io)
(assert-eq "save/load" "Hello World" (load test_file_io))
(pii-remove test_file_io)

;a file given another's name, the other replaced, in one step; a path not
;there not renamed
(defq io_pid (str (pii-pid)) io_a (cat "tests/scratch/test_io_rename_a_" io_pid ".txt")
	io_b (cat "tests/scratch/test_io_rename_b_" io_pid ".txt"))
(save "new" io_a)
(save "old" io_b)
(assert-list-eq "pii-rename over another, what is at the name, and the first name gone" '(:t "new" 0)
	(list (pii-rename io_a io_b) (load io_b) (age io_a)))
(assert-eq "pii-rename of a path not there" :nil (pii-rename io_a io_b))
(assert-list-eq "pii-rename to a name not there" '(:t "new") (list (pii-rename io_b io_a) (load io_a)))
;a file written made to reach the disk, what it holds kept; a path not
;there not synced
(assert-list-eq "pii-fsync of a file" '(:t "new") (list (pii-fsync io_a) (load io_a)))
;the parts of a file that are to be read soon, one of them past its end; an older host says :nil and does nothing
(assert-list-eq "pii-ahead of a file, which is read as ever" (list (host-new? +host_can_ahead) "new") (list (pii-ahead io_a (nums 0 2 1 4096)) (load io_a)))
(pii-remove io_a)
(assert-eq "pii-fsync of a path not there" :nil (pii-fsync io_a))
(assert-eq "pii-ahead of a path not there" :nil (pii-ahead io_a (nums 0 1)))

; --- print and prin, what they write and what they return ---
;the output is captured from a task of its own, so the terminal stays clean
(test-cases
	(test-output "(print {a} 5 :k (list 1 {b}))") "a5:k(1 \qb\q)\n"
	(test-output "(prin {a} 5)") "a5"
	(test-output "(prin {a}) (prin {b}) (print) (print {c})") "ab\nc\n"
	;both return :nil
	(test-output "(prin (list (print {x}) (prin {y})))") "x\ny(:nil :nil)")

; --- lines! with a native function directly ---
;prin of an empty line writes nothing, so this stays off the terminal
(assert-eq "lines! prin directly" :nil (lines! prin (string-stream "\n\n\n") 0 2))

;the top bit set: no sign, either way round
(defq si_top (cat (char -1) (char -1) (char -1) (char -1)))
(assert-list-eq "read-ushort, read-uint and both the other way round, of all ones" '(0xffff 0xffffffff 0xffff 0xffffffff)
	(list (read-ushort (string-stream si_top)) (read-uint (string-stream si_top))
		(read-ushort-be (string-stream si_top)) (read-uint-be (string-stream si_top))))
