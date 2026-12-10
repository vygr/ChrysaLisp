;small commands held to what their help says: wc's counts, files' long
;option --imm, split's --elem
(report-header "small commands: wc, files, split")

(import "lib/task/pipe.inc")

(defun sc-run (cmdline)
	;what a command line says, its lines
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(filter (const nempty?) (split (apply (const cat) (cat (list "") out)) "\n")))

;a file of this run's own: 6 words, 4 lines, 2 paragraphs
(defq sc_txt (cat "tests/scratch/test_small_cmds_" (str (pii-pid)) ".txt"))
(save "one two three\nfour five\n\nsix\n" sc_txt)

(assert-list-eq "wc: words, lines and paragraphs"
	(list (cat sc_txt ", 6, 4, 2")) (sc-run (cat "wc " sc_txt)))
(assert-list-eq "wc -wc: the words"
	(list (cat sc_txt ", 6")) (sc-run (cat "wc -wc " sc_txt)))

(defq sc_imm (sc-run "files -i cmd"))
(assert-true "files -i: lines" (nempty? sc_imm))
(assert-list-eq "files --imm: as -i" sc_imm (sc-run "files --imm cmd"))

(assert-list-eq "split --elem: the element" '("b") (sc-run "echo a,b,c | split -s , --elem 1"))

(pii-remove sc_txt)
