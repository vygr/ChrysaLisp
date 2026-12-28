(report-header "Macroexpand: the form a macro makes, and what it is of")

(defmacro mx-twice (form) `(progn ,form ,form))
(test-cases
	(macroexpand '(mx-twice (a))) '(progn (a) (a))
	;its args are given as they are, and what it makes is expanded too
	(macroexpand '(mx-twice (mx-twice b))) '(progn (progn b b) (progn b b))
	(macroexpand '(a (mx-twice b) c)) '(a (progn b b) c)
	;a name alone is not a call of it
	(macroexpand '(a mx-twice)) '(a mx-twice)
	(macroexpand 'mx-twice) 'mx-twice
	(macroexpand "s") "s")

(assert-error "of nothing" (macroexpand) {(macroexpand form) wrong_num_of_args})
(assert-error "of two" (macroexpand 1 2) {(macroexpand form) wrong_num_of_args})
