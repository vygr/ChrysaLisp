(report-header "unrle: a count and a byte, back to the run")
(import "lib/task/pipe.inc")

(defun ur-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

(defun ur-of (hex)
	;what is given in hex, by unrle of a file
	(save (hex-decode hex) ur_file)
	(ur-out (cat "unrle " ur_file)))

;a file of this run's own, by its pid
(defq ur_file (cat "tests/scratch/test_unrle_" (str (pii-pid))))

;a control of 8 bits, its top bit set for a run and the rest how many less
;one, and then the byte, or as many as they were
(test-cases
	(ur-of "84418242814300448441") "AAAAABBBCCDAAAAA"
	(ur-of "02616263") "abc"
	(length (ur-of "FF41")) 128
	(ur-of "8041") "A"
	(ur-of "") "")
(assert-eq "from stdin the same" "abc"
	(progn (save (hex-decode "02616263") ur_file) (ur-out (cat "cat " ur_file " | unrle"))))
(pii-remove ur_file)
