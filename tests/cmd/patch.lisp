(report-header "patch: a text file changed as a diff says")
(import "lib/task/pipe.inc")

(defun pa-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq pa_base (cat "tests/scratch/test_patch_" (str (pii-pid)) "_") pa_a (cat pa_base "a")
	pa_b (cat pa_base "b") pa_diff (cat pa_base "diff"))
(save "a\nb\nc\nd\ne\n" pa_a)
(save "a\nx\nc\ne\nf\n" pa_b)
;written by hand, as diff(1) would
(save "2c2\n< b\n---\n> x\n4d3\n< d\n5a5\n> f\n" pa_diff)

(test-cases
	(pa-out (cat "patch " pa_a " " pa_diff)) "a\nx\nc\ne\nf\n"
	(pa-out (cat "cat " pa_diff " | patch " pa_a)) "a\nx\nc\ne\nf\n"
	;-s, the diff is the first
	(pa-out (cat "patch -s " pa_diff " " pa_a)) "a\nx\nc\ne\nf\n"
	(pa-out (cat "cat " pa_a " | patch -s " pa_diff)) "a\nx\nc\ne\nf\n"
	;the diff command's own, there and back
	(pa-out (cat "diff " pa_b " " pa_a " | patch " pa_b)) "a\nb\nc\nd\ne\n"
	(pa-out (cat "patch " pa_a " " pa_base "none")) "")
(assert-eq "the file itself is left as it was" "a\nb\nc\nd\ne\n" (load pa_a))

(each (const pii-remove) (list pa_a pa_b pa_diff))
