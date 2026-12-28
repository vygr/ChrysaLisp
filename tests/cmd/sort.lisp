(report-header "sort: lines in the order of their characters, from the command line or stdin")
(import "lib/task/pipe.inc")

(defun so-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

(test-cases
	;as text, not as numbers, capitals first, and one that another begins
	;with before that
	(so-out "sort b 10 abc ab 9 B") "10\n9\nB\nab\nabc\nb\n"
	;all that are the same are kept
	(so-out "sort b a b a") "a\na\nb\nb\n"
	(so-out "sort one") "one\n")

;100 lines from stdin, each once, in an order of no sort: 37 and 100 have no
;common divisor
(defq so_file (cat "tests/scratch/test_sort_" (str (pii-pid))) so_lines (map! (# (str (+ 100 (!)))) '() 0 100))
(save (join (cat (map! (# (elem-get so_lines (% (* (!) 37) 100))) '() 0 100) '("")) "\n") so_file)
(assert-eq "stdin, a line each" (join (cat so_lines '("")) "\n") (so-out (cat "cat " so_file " | sort")))
(save "" so_file)
(assert-eq "of none, none" "" (so-out (cat "cat " so_file " | sort")))
(pii-remove so_file)
