(report-header "Expand: macros in what a macro makes, what is not looked in, and an error in one")

(defmacro xp-b (&rest body) `(list ~body))
(defmacro xp-a (&rest body) `(xp-b ~body))
(defmacro xp-atom () 5)
(defmacro xp-sym () 'xp-a)
(defq xp_count 0)
(defmacro xp-count () (++ xp_count) :nil)

(test-cases
	;one that makes a call of another, and calls in its args
	;one that makes no list, a symbol that is a macro's name too
	(macroexpand '(x (xp-atom) (xp-sym))) '(x 5 xp-a)
	(macroexpand '(xp-atom)) 5
	(macroexpand '(xp-a)) '(list)
	(macroexpand '(() (xp-atom) ())) '(() 5 ()))

;not in a quote or a quasi-quote, by name or bound
(assert-eq "nor in a quote" "(x '(xp-atom) `(xp-atom ,(xp-atom)))"
	(str (macroexpand (list 'x ''(xp-atom) '`(xp-atom ,(xp-atom))))))
(macroexpand (list 'x (list 'xp-count) (list quote (list 'xp-count))))
(assert-eq "each call is expanded the once" 1 xp_count)

;a macro is given its args as they are written, and its own binding
(defmacro xp-first (form) (str (first form)))
(assert-eq "a form it is given is not run" "throw" (eval (macroexpand '(xp-first (throw "xp" 1)))))

;one that throws: the error is the whole form, wherever in it the call was
(defmacro xp-throws () (throw "xp thrown" 1))
(assert-error "at the top" (macroexpand '(xp-throws)) {xp thrown})
(assert-error "within, and what is after it" (macroexpand '(x (y (xp-throws)) (xp-count))) {xp thrown})
(assert-error "one given too few args" (macroexpand '(x (xp-first))) {(bind (param ...) seq) wrong_num_of_args})
(assert-eq "and expanding stops there" 1 xp_count)
;a form of many lists: the expander's stack holds the lists still to be
;looked at, so a wide form fills it as a deep one does. A cap on it left
;the lists in hand unexpanded, and said nothing
(defq xp_wide (macroexpand (cat (list 'list) (map! (lambda () (list 'progn (list 'inc 'x))) '() 0 1500))))
(assert-true "a form of 1500 lists is expanded in every one of them"
	(some! (# (eql "#add" (str (first (second %0))))) (list xp_wide) :t 1 -1))
