(report-header "sed: what matches in each line, for something else")
(import "lib/task/pipe.inc")

(defun se-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq se_base (cat "tests/scratch/test_sed_" (str (pii-pid)) "_") se_a (cat se_base "a") se_b (cat se_base "b"))
(save "tick\nThe cat sat on the mat, the end\ntheme" se_a)
(save "at\n" se_b)

(test-cases
	;the first of each line, or -g all of them
	(se-out (cat "sed -e at -r og " se_a)) "tick\nThe cog sat on the mat, the end\ntheme\n"
	(se-out (cat "sed -g -e at -r og " se_a)) "tick\nThe cog sog on the mog, the end\ntheme\n"
	;for nothing, if not told what
	(se-out (cat "sed -g -e at " se_a)) "tick\nThe c s on the m, the end\ntheme\n"
	;a point is itself, but in a regexp
	(se-out (cat "sed -e t. -r X " se_a)) "tick\nThe cat sat on the mat, the end\ntheme\n"
	(se-out (cat "sed -x -e t. -r X " se_a)) "Xck\nThe caXsat on the mat, the end\nXeme\n"
	(se-out (cat "sed -x -e ^t -r _ " se_a)) "_ick\nThe cat sat on the mat, the end\n_heme\n"
	;the parts of the match by their numbers, 0 all of it
	(se-out (cat "sed -g -x -e (\\w)(at) -r $2$1 " se_a)) "tick\nThe atc ats on the atm, the end\ntheme\n"
	(se-out (cat "sed -g -e at -r <$0$0> " se_b)) "<atat>\n"
	;whole words, and any case, the rest of the line in its own
	(se-out (cat "sed -g -w -e the -r a " se_a)) "tick\nThe cat sat on a mat, a end\ntheme\n"
	(se-out (cat "sed -g -w -i -e THE -r a " se_a)) "tick\na cat sat on a mat, a end\ntheme\n"
	;spaces and a bar, quoted
	(se-out (cat "sed -e \qat sat\q -r \q | \q " se_a)) "tick\nThe c |  on the mat, the end\ntheme\n"
	;several files, and stdin
	(se-out (cat "sed -e at -r x " se_b " " se_base "none " se_b)) "x\nx\n"
	(se-out (cat "cat " se_b " | sed -e at -r x")) "x\n"
	;with no pattern, nothing
	(se-out (cat "sed " se_a)) "")
(assert-eq "the file is left as it was" "at\n" (load se_b))

(each (const pii-remove) (list se_a se_b))
