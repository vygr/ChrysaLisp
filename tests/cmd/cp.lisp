(report-header "cp: a file copied, the first left as it was")
(import "lib/task/pipe.inc")

(defun cp-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq cp_base (cat "tests/scratch/test_copy_" (str (pii-pid)) "_") cp_none (cat cp_base "none")
	cp_a (cat cp_base "a") cp_b (cat cp_base "b") cp_c (cat cp_base "c")
	;every byte there is, and more than the 1024 that are read at a time
	cp_bytes (apply (const cat) (map! (# (char (logand (* (!) 7) 0xff))) '() 0 2500)))
(save cp_bytes cp_a)

(assert-eq "nothing is said" "" (cp-out (cat "cp " cp_a " " cp_b)))
(assert-eq "the copy is the file, any byte of it" cp_bytes (load cp_b))
(assert-eq "and the file is still there" cp_bytes (load cp_a))
(save "short" cp_c)
(cp-out (cat "cp " cp_c " " cp_b))
(assert-eq "over a longer file, nothing of that is left" "short" (load cp_b))
(cp-out (cat "cp " cp_none " " cp_b))
(assert-eq "of a file that is not there, the other is left as it was" "short" (load cp_b))
(cp-out (cat "cp " cp_a " " cp_b " " cp_c))
(assert-list-eq "three paths, nothing is done" '("short" "short") (list (load cp_b) (load cp_c)))
(assert-eq "to a folder, that it could not is said" (cat "Could not copy " cp_c " to tests/scratch\n")
	(cp-out (cat "cp " cp_c " tests/scratch")))
(assert-eq "to itself, that is said" (cat "They are the one file: " cp_c "\n") (cp-out (cat "cp " cp_c " " cp_c)))
(assert-eq "and it is as it was" "short" (load cp_c))

(each (const pii-remove) (list cp_a cp_b cp_c))
