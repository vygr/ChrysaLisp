(report-header "unlz4: what the lz4 tool made, read back")
(import "lib/task/pipe.inc")

(defun ul-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

(defun ul-of (hex)
	;the frame, given in hex, by unlz4 of a file
	(save (hex-decode hex) ul_file)
	(ul-out (cat "unlz4 " ul_file)))

;a file of this run's own, by its pid
(defq ul_file (cat "tests/scratch/test_unlz4_" (str (pii-pid)))
	;40 of a and a b, made by the lz4 tool, 1.10: a literal, a match that
	;runs over itself, five literals, and the check of it all at the end
	ul_long (cat (apply (const cat) (map! (const (# "a")) '() 0 40)) "b"))
(assert-eq "of the lz4 tool, a block as it was, and the check after it" "abc"
	(ul-of "04224D186440A70300008061626300000000FF53D132"))
(assert-eq "of the lz4 tool, a match longer than how far back it is" ul_long
	(ul-of "04224D186440A70B0000001F6101001050616161616200000000366E0B24"))
(assert-eq "from stdin the same" ul_long (ul-out (cat "cat " ul_file " | unlz4")))
(assert-eq "a frame of no blocks is nothing" "" (ul-of "04224D184040C000000000"))
(assert-eq "what is no frame gives nothing" "" (ul-of "05224D184040C00300008061626300000000"))
(pii-remove ul_file)
