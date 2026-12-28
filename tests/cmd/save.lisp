(report-header "save: stdin into each of the files named")
(import "lib/task/pipe.inc")

(defun sv-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq sv_base (cat "tests/scratch/test_save_" (str (pii-pid)) "_")
	sv_from (cat sv_base "from") sv_empty (cat sv_base "empty") sv_a (cat sv_base "a") sv_b (cat sv_base "b")
	;every byte there is, and more than the 1024 that are read at a time
	sv_bytes (apply (const cat) (map! (# (char (logand (* (!) 7) 0xff))) '() 0 2500)))
(save sv_bytes sv_from)
(save "" sv_empty)

(assert-eq "nothing goes on" "" (sv-out (cat "cat " sv_from " | save " sv_a " " sv_b)))
(assert-eq "it is in the first" sv_bytes (load sv_a))
(assert-eq "and in the second" sv_bytes (load sv_b))
(assert-eq "-s: it goes on as well" "short\n" (sv-out (cat "echo short | save -s " sv_a)))
(assert-eq "over a longer file, nothing of that is left" "short\n" (load sv_a))
(sv-out (cat "cat " sv_empty " | save " sv_a))
(assert-eq "of nothing, an empty file" 0 (length (load sv_a)))
(assert-eq "-s with no file, it only goes on" "on\n" (sv-out "echo on | save -s"))

(each (const pii-remove) (list sv_from sv_empty sv_a sv_b))
