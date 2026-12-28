(report-header "Prebind: what is put in a form, and what is left as a name")

(defq +rb_k 7 +rb_list ''(1 2) rb_var 1)
(defun rb-fn (a) a)
(defmacro rb-mac (a) a)
(defun rb-pre (text) (prebind (first (read (string-stream text)))))

(test-cases
	;a function where it is called, wherever that is, and not where it is given
	(rb-pre "(first (last x))") (list first (list last 'x))
	(rb-pre "(x first)") '(x first)
	(rb-pre "(rb-fn 1)") (list rb-fn 1)
	;a constant anywhere, a name only like one not
	(rb-pre "(x +rb_k (y +rb_k))") '(x 7 (y 7))
	(rb-pre "(x +rb_none + rb_var)") '(x +rb_none + rb_var)
	(rb-pre "(x +rb_list)") '(x '(1 2))
	;a macro is not a function, and is left
	(first (rb-pre "(rb-mac 1)")) 'rb-mac
	;nor is anything not bound
	(rb-pre "(rb-none +rb_k)") '(rb-none 7)
	(rb-pre "()") '())

;nothing in a quote is looked at, nor a lambda's parameters
(assert-list-eq "a quote" '(+rb_k (first x)) (second (rb-pre "'(+rb_k (first x))")))
(assert-list-eq "a quasi-quote, what is unquoted in it too" '(+rb_k ,(first x)) (second (rb-pre "`(+rb_k ,(first x))")))
(defq rb_lambda (rb-pre "(lambda (first +rb_k) (first +rb_k))"))
(assert-list-eq "the names of a lambda are names" '(first +rb_k) (second rb_lambda))
(assert-list-eq "in its body they are not" (list first 7) (third rb_lambda))
(assert-true "the lambda itself is bound" (func? (first rb_lambda)))
(assert-true "and a quote" (func? (first (rb-pre "'a"))))

;one with no parameters, nor a body, is left to be told of when it is called
(assert-list-eq "a macro of nothing, and a lambda" '(1 1) (map (# (length (rb-pre %0))) '("(macro)" "(lambda)")))
(assert-error "called" (eval (rb-pre "((lambda) 1)")) {(lambda ([arg ...]) body) wrong_num_of_args})

;as wide as it goes
(defq rb_wide (rb-pre (cat "(rb-none " (apply (const cat) (fill (list) 5000 "(first x)")) ")")))
(assert-true "each of five thousand calls is bound" (some! (# (eql (first %0) first)) (list rb_wide) :t 1 -1))

;as deep as it goes
(defq rb_deep (list 'x '+rb_k) rb_in rb_deep)
(times 500 (setq rb_deep (list 'x rb_deep)))
(prebind rb_deep)
(assert-list-eq "five hundred lists down" '(x 7) rb_in)
