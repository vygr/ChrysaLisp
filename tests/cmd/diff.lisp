(report-header "diff: what has to change in one text file to make another")
(import "lib/task/pipe.inc")

(defun di-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq di_base (cat "tests/scratch/test_diff_" (str (pii-pid)) "_") di_a (cat di_base "a") di_b (cat di_base "b"))
(save "a\nb\nc\nd\ne\n" di_a)
(save "a\nx\nc\ne\nf\n" di_b)

(test-cases
	;as diff(1) writes them
	(di-out (cat "diff " di_a " " di_b)) "2c2\n< b\n---\n> x\n4d3\n< d\n5a5\n> f\n"
	(di-out (cat "cat " di_b " | diff " di_a)) "2c2\n< b\n---\n> x\n4d3\n< d\n5a5\n> f\n"
	;-s, the second made the first
	(di-out (cat "diff -s " di_a " " di_b)) "2c2\n< x\n---\n> b\n3a4\n> d\n5d5\n< f\n"
	(di-out (cat "cat " di_b " | diff -s " di_a)) "2c2\n< x\n---\n> b\n3a4\n> d\n5d5\n< f\n"
	;the same file is no different, and with one not there nothing is said
	(di-out (cat "diff " di_a " " di_a)) ""
	(di-out (cat "diff " di_a " " di_base "none")) ""
	(di-out "diff") "")

(each (const pii-remove) (list di_a di_b))
