(report-header "Quote and quasi-quote: what is evaluated, how deep, and what is a new list")

(defq lq_a 5 lq_list (list 1 2))
(test-cases
	'(a ,lq_a) '(a (unquote lq_a))
	`(a (b ,lq_a) lq_a) '(a (b 5) lq_a)
	`,lq_a 5
	`(,(+ lq_a 1) ,(list lq_a)) '(6 (5))
	;a list is spliced where it is, one of none is nothing
	`(~lq_list x ~lq_list) '(1 2 x 1 2)
	`(a ~(list) b) '(a b)
	`((~lq_list)) '((1 2))
	;what is not a list goes in as it is
	`(a ~lq_a) '(a 5)
	;a quote within is no bar to it
	`(a ',lq_a) '(a '5))

;a quasi-quote in another is left for its own time, but for what is unquoted
;of the outer one
(assert-eq "one in another" "(a `(b ,(c 5)))" (str `(a `(b ,(c ,lq_a)))))
(assert-eq "and none of the outer's" "(a `(b ,lq_a))" (str `(a `(b ,lq_a))))

;an error in what is unquoted is what it all comes to
(assert-error "of an unquote" `(a ,(throw "lq, on purpose" 1)) "lq, on purpose")
(assert-error "of a splice" `(a ~(throw "lq, on purpose" 1)) "lq, on purpose")
(assert-error "and lists down" `(a (b (c ,(throw "lq, on purpose" 1)) d) e) "lq, on purpose")
(assert-list-eq "one caught is what the handler gives" '(a :caught) (list 'a (catch `(b ,(throw "lq, on purpose" 1)) :caught)))

;a quote is the one list, a quasi-quote is made each time
(defun lq-quote () '(1 (2)))
(defun lq-quasi () `(1 (2)))
(assert-eq "a quote is the same list each time" (weak-ref (lq-quote)) (weak-ref (lq-quote)))
(defq lq_first (lq-quasi) lq_second (lq-quasi))
(assert-true "a quasi-quote is another" (nql (weak-ref lq_first) (weak-ref lq_second)))
(push (second lq_first) 3)
(assert-list-eq "and so is each list in it" '(1 (2)) (lq-quasi))
(push `(~lq_list) 3)
(assert-list-eq "a list spliced is not changed by a push to what it went in" '(1 2) lq_list)

(assert-error "a quote of nothing" (eval (list quote)) {(quote form) wrong_num_of_args})
(assert-error "of two" (eval (list quote 1 2)) {(quote form) wrong_num_of_args})
(assert-error "a quasi-quote of nothing" (eval (list quasi-quote)) {(quasi-quote form) wrong_num_of_args})
