(report-header "Printing of a list: in lists, quotes, and what the repl cuts short")

(test-cases
	(str '()) "()"
	(str '(a (b ()) 1 -2.5 :k)) "(a (b ()) 1 -2.50000 :k)"
	(str (list "a b" 'c)) {("a b" c)}
	;a str alone is its characters, one in a list is quoted
	(str "a b") "a b"
	(str (list '(quote a) ''b '`(c ,d ~e))) "('a 'b `(c ,d ~e))"
	;by the function as by the name, as prebind leaves them
	(str (list (list quote 'a) (list quasi-quote 'b))) "('a `b)"
	(str (list 'unquote)) ","
	;a native by its name, a vector as a list
	(str (list length (nums 1 2) (fixeds 0.5))) "(#length (1 2) (0.50000))"
	;a lambda whole
	(str (list (lambda (a) a))) "((#lambda (a) a))")

;what (print) says is what (str) does, one after another and a line end
(assert-eq "print of a list and a str" "(a 'b \qc d\q)c d\n" (test-output "(print '(a 'b {c d}) {c d})"))
(assert-eq "prin has no line end" "(a)1" (test-output "(prin '(a) 1)"))
