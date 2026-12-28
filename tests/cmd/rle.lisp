(report-header "rle: runs of a byte, a count and the byte")
(import "lib/task/pipe.inc")

(defun rl-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

(defun rl-of (text)
	;a text by rle of a file, in hex
	(save text rl_file)
	(hex-encode (rl-out (cat "rle " rl_file))))

(defun rl-many (n)
	(apply (const cat) (cat (list "") (map! (const (# "A")) '() 0 n))))

;a file of this run's own, by its pid
(defq rl_file (cat "tests/scratch/test_rle_" (str (pii-pid))))

;a control of 8 bits, its top bit set for a run and the rest how many less
;one, and then the byte, or as many as they were
(test-cases
	(rl-of "AAAAABBBCCDAAAAA") "84418242814300448441"
	(rl-of "abc") "02616263"
	(rl-of "a") "0061"
	(rl-of "") ""
	;128 is the most of a run, what is over is one of its own
	(rl-of (rl-many 128)) "FF41"
	(rl-of (rl-many 130)) "FF418141"
	(rl-of (rl-many 129)) "FF410041")
(save (rl-many 200) rl_file)
(assert-eq "tokens of 4 bits, runs of 4, there and back" (rl-many 200)
	(rl-out (cat "rle -t 4 -r 4 " rl_file " | unrle -t 4 -r 4")))
(pii-remove rl_file)
