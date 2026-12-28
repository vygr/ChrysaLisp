(report-header "Eval: the order of the args, a function worked out, and an error among them")

(defq ev_log (list))
(defun ev-note (v) (push ev_log v) v)
(assert-eq "args are evaluated in turn, first to last" "(1 2 3)"
	(progn (list (ev-note 1) (ev-note 2) (ev-note 3)) (str ev_log)))
(setq ev_log (list))
(assert-list-eq "and those in one before the one after it" '(1 2 3)
	(progn (+ (ev-note 1) (* (ev-note 2) (ev-note 3))) ev_log))
(setq ev_log (list))
(assert-error "an error among them is the call's" (list (ev-note 1) (throw "ev arg" 1) (ev-note 2)) {ev arg})
(assert-list-eq "and the args after it are not evaluated" '(1) ev_log)
(assert-error "so for a lambda's" ((lambda (a b) (ev-note a)) (ev-note 2) (throw "ev arg" 1)) {ev arg})
(assert-list-eq "which is not called" '(1 2) ev_log)

;the head of a form may be a form
(assert-eq "a form that gives a native" 5 ((if :t + -) 2 3))
(assert-eq "one that gives a lambda" 6 ((eval '(lambda (a) (* a 2))) 3))
(assert-eq "one that gives a function of raw args" 3 (length ((progn quote) (+ 1 2))))
(assert-error "one that is an error" ((throw "ev head" 1) 1) {ev head})
(assert-error "a list of nothing is no call" (eval '()) {(eval form [env]) not_a_function})

(defq ev_ones (map! (lambda () 1) '() 0 1000))

;the lists of the args are used again: of any length, and none left with
;what another had
(assert-eq "a call of a thousand args" 1000 (apply (const +) ev_ones))
(assert-eq "a form of as many" 1000 (eval (cat (list +) ev_ones)))
(assert-list-eq "a list of args kept is not the next call's" '((1 2) (3 4) ())
	(progn (defq ev_a (list 1 2) ev_b (list 3 4) ev_c (list)) (list ev_a ev_b ev_c)))
(assert-list-eq "nor is a rest" '((1 2) (3)) (map (lambda (args) (apply (lambda (&rest r) r) args)) '((1 2) (3))))

;every value but a symbol and a list is its own, and so is a keyword
(assert-true "a nums is not a call" (nums? (eval (nums 1 2))))
(assert-eq "a keyword is itself" :ev (eval :ev))
(assert-error "a symbol not bound" (eval 'ev_none) {(eval form [env]) symbol_not_bound})
(assert-eq "and the error has it" 'ev_none (catch (eval 'ev_none) %3))
