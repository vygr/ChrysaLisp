(report-header "tail: the last lines of a file, or of stdin")
(import "lib/task/pipe.inc")

(defun ta-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

(defun ta-lines (start end)
	;the lines of the file from one to another, that not taken
	(apply (const cat) (cat (list "") (map! (# (cat "line " (str (!)) "\n")) '() start end))))

;files of this run's own, by its pid
(defq ta_base (cat "tests/scratch/test_tail_" (str (pii-pid)) "_")
	ta_12 (cat ta_base "12") ta_empty (cat ta_base "empty") ta_open (cat ta_base "open"))
(save (ta-lines 0 12) ta_12)
(save "" ta_empty)
(save "a\n\nb" ta_open)

(test-cases
	;ten if not told
	(ta-out (cat "tail " ta_12)) (ta-lines 2 12)
	(ta-out (cat "cat " ta_12 " | tail")) (ta-lines 2 12)
	(ta-out (cat "cat " ta_12 " | tail --count 3")) (ta-lines 9 12)
	(ta-out (cat "tail -c 11 " ta_12)) (ta-lines 1 12)
	(ta-out (cat "tail -c 1 " ta_12)) (ta-lines 11 12)
	(ta-out (cat "tail -c 0 " ta_12)) ""
	;all there are if that is fewer, an empty one is a line, and the last
	;is ended if it was not
	(ta-out (cat "tail -c 99 " ta_open)) "a\n\nb\n"
	(ta-out (cat "tail -c 2 " ta_open)) "\nb\n"
	(ta-out (cat "tail " ta_empty)) ""
	(ta-out (cat "tail " ta_base "none")) "")

(each (const pii-remove) (list ta_12 ta_empty ta_open))
