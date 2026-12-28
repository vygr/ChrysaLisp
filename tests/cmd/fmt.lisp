(report-header "fmt: source files in the house style, shown, looked for or written")
(import "lib/task/pipe.inc")

(defun fc-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

(defun fc-forms (text)
	;the forms of a text, as the reader has them, but for its last, :nil
	(defq out (list) in (string-stream text) next (ascii-code " "))
	(while (/= next -1)
		(bind '(form next) (read in next))
		(push out form))
	(str out))

;files of this run's own, by its pid: one to be laid out, one as it should
;be, one that does not read and one that is no source
(defq fc_base (cat "tests/scratch/test_fmt_" (str (pii-pid)) "_") fc_bad (cat fc_base "a.inc")
	fc_good (cat fc_base "b.inc") fc_open (cat fc_base "c.inc") fc_text (cat fc_base "d.txt")
	fc_was "(defq a 1\n  b 2) ;two\n" fc_is "(defq a 1 b 2) ;two\n")
(save fc_was fc_bad)
(save "(print c)\n" fc_good)
(save "(defq a (b)" fc_open)
(save "(defq a 1\n  b 2)\n" fc_text)

(assert-eq "the text of each, in the order of their names" (cat fc_is "(print c)\n") (fc-out (cat "fmt " fc_good " " fc_text " " fc_bad)))
(assert-eq "-c: those that need it, of files one to a batch" (cat "Needs formatting: " fc_bad "\n")
	(fc-out (cat "fmt -c -j 1 " fc_good " " fc_bad " " fc_text)))
(assert-eq "and the file is left as it was" fc_was (load fc_bad))
(assert-eq "-w: what is written is said" (cat "Formatted: " fc_bad "\n") (fc-out (cat "fmt -w " fc_good " " fc_bad)))
(assert-eq "and is what was shown" fc_is (load fc_bad))
(assert-eq "after that there is no more to do" "" (fc-out (cat "fmt -w " fc_good " " fc_bad)))
(assert-eq "one that does not read is said, by -w too" (cat "Left alone, it does not read: " fc_open "\n")
	(fc-out (cat "fmt -w " fc_open)))
(assert-eq "and left as it was" "(defq a (b)" (load fc_open))
;a shorter line asked for is more lines of the same forms
(defq fc_long "(defun f (a b)\n\t(alpha (beta one two three) (gamma four five six) (delta seven eight)))\n"
	fc_short (progn (save fc_long fc_good) (fc-out (cat "fmt -l 24 " fc_good))))
(assert-eq "as wide as it is, left alone" fc_long (fc-out (cat "fmt " fc_good)))
(assert-list-eq "-l: a shorter line, the same forms on more of them" (list (fc-forms fc_long) :t)
	(list (fc-forms fc_short) (> (length (split fc_short "\n")) (length (split fc_long "\n")))))

(each (const pii-remove) (list fc_bad fc_good fc_open fc_text))
