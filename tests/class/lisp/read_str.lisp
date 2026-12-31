(report-header "Reader: strings, in either quote, over lines and over buffers")
(import "./read_slow.inc")

(defun st-read (text)
	(first (read (string-stream text))))

;each quote may hold the other, and an escape is the same in both
(test-cases
	(st-read "{}") ""
	(st-read "{a \qb\q}") "a \qb\q"
	(st-read "\qa {b}\q") "a {b}"
	(map code (partition (st-read "{\\n\\t\\q\\\\}") 1)) '(10 9 34 92)
	(st-read "{\\x41\\x00z}") "A\x00z"
	;the reader's own characters are only text in one
	(st-read "{;(')}") ";(')")

(assert-list-eq "the character after its end is the next" (list "a" (ascii-code "b")) (read (string-stream "{a}b")))
(assert-list-eq "one string runs up to another" '("a" "b" "c") (rs-forms (string-stream "{a}{b}\qc\q")))
(assert-eq "line ends are of it" "a\n\nb" (st-read "{a\n\nb}"))
(assert-true "it is a str, and no symbol" (str?? (st-read "{a}")))

;whole in a buffer or not, short or long, over lines or not
(defq st_long (pad "" 5000 "0123456789\n"))
(assert-eq "one longer than any buffer" st_long (st-read (cat "{" st_long "}")))
(assert-list-eq "those that read otherwise a character at a time" '()
	(filter (# (nql (str (st-read %0)) (str (first (read (rs-stream %0)))))) '("{}" "{a \qb\q}" "\qtwo\nlines\q" "{\\n\\x41}")))
(assert-list-eq "and what comes after it" (list "ab" (ascii-code ")")) (read (rs-stream "{ab})")))
