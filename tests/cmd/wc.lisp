;assures cmd/files cmd/split cmd/brackets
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

;files takes any number of endings: a tree handed on to check by two of them
;was of the first alone, and nothing said so
(assert-list-eq "files: each ending given counts" (sort (cat (sc-run "files lib/class .inc") (sc-run "files lib/class .vp") (sc-run "files lib/consts .inc")) (const cmp))
	(sort (cat (sc-run "files lib/class .vp .inc") (sc-run "files lib/consts .md .inc")) (const cmp)))
(assert-list-eq "files: a file named, if it ends with one of them" '("cmd/files.lisp") (filter (const nempty?) (sc-run "files cmd/files.lisp .inc .lisp")))
(defq sc_imm (sc-run "files -i cmd"))
(assert-true "files -i: lines" (nempty? sc_imm))
(assert-list-eq "files --imm: as -i" sc_imm (sc-run "files --imm cmd"))

(assert-list-eq "split --elem: the element" '("b") (sc-run "echo a,b,c | split -s , --elem 1"))

;a file named, not stdin, its lines as sc-run gives them, the empty left out: each reads it under a lock, and a key given as a
;form, (second args), was read as (key timeout), the call failing
(assert-list-eq "head -c 2 of a file" '("one two three" "four five") (sc-run (cat "head -c 2 " sc_txt)))
(assert-list-eq "tail -c 2 of a file" '("six") (sc-run (cat "tail -c 2 " sc_txt)))
(each (lambda ((pack unpack))
		(assert-list-eq (cat pack " of a file, " unpack " of that, the file again")
			'("one two three" "four five" "six")
			(sc-run (cat pack " " sc_txt " | " unpack))))
	'(("rle" "unrle") ("lz4" "unlz4") ("huff" "unhuff")))

(pii-remove sc_txt)

;-v takes a level if there is one, and leaves a file to be checked
(save "(defq a 1)\n" (defq sc_src (cat "tests/scratch/test_small_cmds_" (str (pii-pid)) ".inc")))
(assert-true "brackets -v file: the file is checked" (some (# (found? %0 sc_src)) (sc-run (cat "brackets -v " sc_src))))
(assert-list-eq "and as -v 1 has it" (sc-run (cat "brackets -v 1 " sc_src)) (sc-run (cat "brackets -v " sc_src)))
(pii-remove sc_src)

;several files farmed out: each has its own line, in the order of the batches
(assert-list-eq "wc -j 1: a batch each, in the order given" '("tests/cmd/head.lisp" "tests/cmd/tail.lisp" "tests/cmd/wc.lisp")
	(map (# (first (split %0 ","))) (sc-run "wc -lc -j 1 tests/cmd/head.lisp tests/cmd/tail.lisp tests/cmd/wc.lisp")))
(assert-list-eq "and what it says is what one at a time does" (sc-run "wc -j 3 tests/cmd/head.lisp tests/cmd/tail.lisp tests/cmd/wc.lisp")
	(sc-run "wc -j 1 tests/cmd/head.lisp tests/cmd/tail.lisp tests/cmd/wc.lisp"))
