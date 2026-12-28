(report-header "rm: the files named are gone, and no others")
(import "lib/task/pipe.inc")

(defun rm-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq rm_base (cat "tests/scratch/test_gone_" (str (pii-pid)) "_") rm_none (cat rm_base "none")
	rm_list (cat rm_base "list") rm_files (map (# (cat rm_base %0)) "abcd"))
(each (# (save "x" %0)) rm_files)
(bind '(rm_a rm_b rm_c rm_d) rm_files)

(defun rm-left ()
	;which of them are there
	(filter (const identity) (map (# (if (pii-fstat %0) %1)) rm_files "abcd")))

(assert-list-eq "two named, one between them not there" '("" ("b" "d"))
	(list (rm-out (cat "rm " rm_a " " rm_none " " rm_c)) (rm-left)))
(save (cat rm_d "\n") rm_list)
(assert-list-eq "named by stdin, a line each" '("" ("b"))
	(list (rm-out (cat "cat " rm_list " | rm")) (rm-left)))
(rm-out "rm -h")
(assert-list-eq "the help, and none gone" '("b") (rm-left))

(each (const pii-remove) (list rm_b rm_list))
