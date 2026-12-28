(report-header "Lambda and macro: a form that is its own value")

(defq ll_double (lambda (n) (* n 2)))
(assert-true "a lambda is a list" (list?? ll_double))
(assert-list-eq "of itself, its parameters and its body" '(lambda (n) 3)
	(list (if (lambda? (first ll_double)) 'lambda) (second ll_double) (length ll_double)))
(assert-list-eq "a macro the same" '(macro (n) 3)
	(progn (defq ll_mac (macro (n) n)) (list (if (macro? (first ll_mac)) 'macro) (second ll_mac) (length ll_mac))))
;nothing of it is evaluated till it is called, and it is the one list
(assert-true "a body of what is not bound is no error" (lambda-func? (lambda () (ll-no-such ll_no_such)))) ;check off, not bound is what is tried
(defun ll-make () (lambda (n) n))
(assert-eq "the same lambda each time it is evaluated" (weak-ref (ll-make)) (weak-ref (ll-make)))
(assert-eq "one made by a program is called as one written" 12 ((eval (list 'lambda '(n) (list '+ 'n 5))) 7))

;identity gives the very thing, the first of them
(assert-eq "identity is the thing itself" (weak-ref ll_double) (weak-ref (identity ll_double)))
(assert-eq "of more than one, the first" 1 (identity 1 2 3))
