(report-header "Catch and throw: the handler's own environment, an error of its own, and what each refuses")

;the handler has an environment of its own, what it binds goes with it
(defq ct_v 1)
(assert-eq "a defq in a handler is the handler's" 5 (catch (throw "ct" 1) (progn (defq ct_v 5) ct_v)))
(assert-eq "and not the caller's" 1 ct_v)
(catch (throw "ct" 1) (setq ct_v 2))
(assert-eq "a setq in one is" 2 ct_v)
(assert-eq "its %0 is gone with it" :nil (get '%0))

;what was bound in a function the error came up through is not seen
(defun ct-throws () (defq ct_hidden 9) (throw "ct" ct_hidden))
(assert-list-eq "the handler has the object, and none of the function's locals" '(9 :nil)
	(catch (ct-throws) (list %3 (get 'ct_hidden))))

;no error, no handler
(assert-eq "a handler is not run for no error" 2 (progn (catch :nil (setq ct_v 3)) ct_v))
(assert-eq "a form that gives :nil is no error" :nil (catch :nil :handled))
(assert-error "an error the handler throws is the one that goes on"
	(catch (throw "ct first" 1) (throw "ct second" 2)) {ct second})

(assert-error "a catch with no handler" (catch 1) {(catch form eform) wrong_num_of_args})
(assert-error "or with two" (catch 1 2 3) {(catch form eform) wrong_num_of_args})
(assert-error "a throw of no object" (throw "ct") {(throw str form) wrong_types})
(assert-error "of no text" (throw 1 1) {(throw str form) wrong_types})
(assert-eq "a symbol will do for the text" "ct_sym" (catch (throw 'ct_sym 1) %1))
