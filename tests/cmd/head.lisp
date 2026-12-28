(report-header "head: the first lines of a file, or of stdin")
(import "lib/task/pipe.inc")

(defun hd-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

(defun hd-lines (start end)
	;the lines of the file from one to another, that not taken
	(apply (const cat) (cat (list "") (map! (# (cat "line " (str (!)) "\n")) '() start end))))

;files of this run's own, by its pid
(defq hd_base (cat "tests/scratch/test_head_" (str (pii-pid)) "_")
	hd_12 (cat hd_base "12") hd_empty (cat hd_base "empty") hd_open (cat hd_base "open"))
(save (hd-lines 0 12) hd_12)
(save "" hd_empty)
(save "a\n\nb" hd_open)

(test-cases
	;ten if not told
	(hd-out (cat "head " hd_12)) (hd-lines 0 10)
	(hd-out (cat "cat " hd_12 " | head")) (hd-lines 0 10)
	(hd-out (cat "cat " hd_12 " | head --count 3")) (hd-lines 0 3)
	(hd-out (cat "head -c 11 " hd_12)) (hd-lines 0 11)
	(hd-out (cat "head -c 1 " hd_12)) (hd-lines 0 1)
	(hd-out (cat "head -c 0 " hd_12)) ""
	;all there are if that is fewer, an empty one is a line, and the last
	;is ended if it was not
	(hd-out (cat "head -c 99 " hd_open)) "a\n\nb\n"
	(hd-out (cat "head -c 2 " hd_open)) "a\n\n"
	(hd-out (cat "head " hd_empty)) ""
	(hd-out (cat "head " hd_base "none")) "")

(each (const pii-remove) (list hd_12 hd_empty hd_open))
