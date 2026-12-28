(report-header "lisp: code from the command line, from files and from stdin")
(import "lib/task/pipe.inc")

(defun ls-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq ls_base (cat "tests/scratch/test_lisp_" (str (pii-pid)) "_") ls_a (cat ls_base "a.lisp") ls_b (cat ls_base "b.lisp"))
(save "(defq ls_n 5)\n(print {a } ls_n)\n" ls_a)
(save "(print {b } (++ ls_n))\n" ls_b)

(test-cases
	(ls-out "lisp -r (print {one}) (print (* 6 7))") "one\n42\n"
	;nothing is printed that is not asked for
	(ls-out "lisp -r (+ 1 2)") ""
	;files are run in their order, in the one environment, and then the code
	(ls-out (cat "lisp " ls_a " " ls_b " -r (print {then } ls_n)")) "a 5\nb 6\nthen 6\n")
(assert-true "code from stdin has what the files made" (starts-with "a 5\nb 6\n" (ls-out (cat "cat " ls_b " | lisp " ls_a))))
(defq ls_said (ls-out "lisp -r (print {before}) (throw {ls no good} 1) (print {after})"))
(assert-true "an error is said by its own words" (found? ls_said "Error: ls no good"))
(assert-true "what was before it is printed" (found? ls_said "before\n"))
(assert-eq "and what comes after is not run" :nil (found? ls_said "after"))

(each (const pii-remove) (list ls_a ls_b))
