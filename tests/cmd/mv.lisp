(report-header "mv: a file by another name, and no more by the first")
(import "lib/task/pipe.inc")

(defun mv-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq mv_base (cat "tests/scratch/test_move_" (str (pii-pid)) "_") mv_none (cat mv_base "none")
	mv_a (cat mv_base "a") mv_b (cat mv_base "b")
	;every byte there is, and more than the 1024 that are read at a time
	mv_bytes (apply (const cat) (map! (# (char (logand (* (!) 7) 0xff))) '() 0 2500)))
(save mv_bytes mv_a)

(assert-eq "nothing is said" "" (mv-out (cat "mv " mv_a " " mv_b)))
(assert-eq "it is the file, any byte of it" mv_bytes (load mv_b))
(assert-eq "and the first name has gone" :nil (pii-fstat mv_a))
(save "short" mv_a)
(mv-out (cat "mv " mv_a " " mv_b))
(assert-list-eq "over a longer file, nothing of that is left" '("short" :nil) (list (load mv_b) (pii-fstat mv_a)))
(mv-out (cat "mv " mv_none " " mv_b))
(assert-eq "of a file that is not there, the other is left as it was" "short" (load mv_b))
(mv-out (cat "mv " mv_b))
(assert-eq "one path, nothing is done" "short" (load mv_b))
;to where it can not go, a folder: it is said, and the file is not lost
(assert-eq "to a folder, that it could not is said" (cat "Could not move " mv_b " to tests/scratch\n")
	(mv-out (cat "mv " mv_b " tests/scratch")))
(assert-eq "and the file is where it was" "short" (load mv_b))
(assert-eq "to itself, that is said" (cat "They are the one file: " mv_b "\n") (mv-out (cat "mv " mv_b " " mv_b)))
(assert-eq "and it is as it was" "short" (load mv_b))

(pii-remove mv_b)
