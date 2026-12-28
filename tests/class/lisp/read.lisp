(report-header "Reader: lists, comments, lines, and what ends a form")
(import "./read_slow.inc")

(defun rl-read (text)
	(read (string-stream text)))

;a form, and the character after it, -1 at the end
(test-cases
	(rl-read "()") '(() -1)
	(rl-read "(a (b () (c)) d)x") (list '(a (b () (c)) d) (ascii-code "x"))
	(rl-read "ab)") (list 'ab (ascii-code ")"))
	(rl-read "") '(:nil -1)
	(rl-read " \t\n") '(:nil -1)
	;brackets need no space round them
	(rl-read "(a(b)c)") '((a (b) c) -1))

;a comment is to the end of its line, whatever is in it, and may be the end
(test-cases
	(first (rl-read "; ) ( {\n5")) 5
	(first (rl-read "(a ;b)\n;\n c)")) '(a c)
	(rl-read "; no line end") '(:nil -1))

(defq rl_text (cat "a (b 1 -2 (0x10) 1.5);c)\n{two\nlines} 'q `(x ,y ~z) \qs t\q\n\n;end\n:k"))
(defq rl_forms (rs-forms (string-stream rl_text)))
(assert-eq "every form of a text, each from where the last ended" 7 (length rl_forms))
(assert-eq "a text a character at a time reads as it does whole"
	(str rl_forms) (str (rs-forms (rs-stream rl_text))))
(assert-eq "what is printed reads back as it was"
	(str rl_forms) (str (rs-forms (string-stream (slice (str rl_forms) 1 -2)))))

;a bracket too few, or too many
(assert-error "a list not ended" (rl-read "(a (b)") "missing ) wrong_types")
(assert-error "nor one within" (rl-read "((((") "missing ) wrong_types")
(assert-error "one ended by a comment" (rl-read "(a ;)") "missing ) wrong_types")
(assert-error "an end of no list" (rl-read ")") "unexpected ) wrong_types")

;the line it is at, that an error says, counts every line end there is: of
;space, of a comment, in a string, after a number, after a quote
(assert-list-eq "the line, however the lines before it end" '(1 3 3 3 2 3)
	(map (# (second (repl (string-stream (cat %0 "(repl-info)")) "rl")))
		'("" "\n\n" ";a\n;b\n" "{a\nb\nc}" "1\n" "'\nx\n")))
