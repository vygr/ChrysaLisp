(report-header "Reader: the four quotes, each a list of its symbol and a form")

(defun rq-read (text)
	(first (read (string-stream text))))

(each (lambda ((text name))
		(defq form (rq-read text))
		(assert-eq (cat text " is a list of two") 2 (length form))
		(assert-eq (cat text " starts with " name) name (str (first form)))
		(assert-eq (cat text " has the form after it") "(a b)" (str (second form)))
		(assert-eq (cat text " prints as it is written") text (str form)))
	'(("'(a b)" "quote") ("`(a b)" "quasi-quote") (",(a b)" "unquote") ("~(a b)" "unquote-splicing")))

;of any form, a string and a number, another quote, and with space before it
(assert-eq "of a string" "s" (second (rq-read "'{s}")))
(assert-eq "of a number" -5 (second (rq-read "'-5")))
(assert-eq "of a quote" 'a (second (second (rq-read "''a"))))
(assert-eq "one of each in the other" "`(a ',b ~(c 'd))" (str (rq-read "`(a ',b ~(c 'd))")))
(assert-eq "with space and a comment between" 'a (second (rq-read "' ;b\n a")))
(assert-list-eq "the character after its form is the next" (list ''a (ascii-code ")")) (read (string-stream "'a)")))
(assert-error "a list it is of not ended" (rq-read "('a") "missing ) wrong_types")
