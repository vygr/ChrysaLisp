(report-header "Environments pushed and popped, and bind: what each refuses")

(assert-error "push of two" (env-push (env 1) (env 1)) {(env-push [env]) wrong_types})
(assert-error "push of one that has a parent already" (env-push (env)) {(env-push [env]) wrong_types})
(assert-error "pop of what it is given" (env-pop 1) {(env-pop) wrong_num_of_args})
(assert-error "bind with no seq" (bind '(a)) {(bind (param ...) seq) wrong_num_of_args})
(assert-error "and with one too many" (bind '(a) '(1) 1) {(bind (param ...) seq) wrong_num_of_args})

;an error in a function leaves the environment as it was where it is caught
(defq lb_here (weak-ref (env)))
(defun lb-deep (n) (if (= n 0) (throw "lb deep" 1) ((lambda (m) (lb-deep m)) (dec n)))) ;check off, it calls itself to be deep
(assert-error "an error from ten calls down" (lb-deep 5) {lb deep})
(assert-eq "and the environment is the one it was" lb_here (weak-ref (env)))

;what is popped can be kept, and holds what was bound in it
(env-push)
(defq lb_in 1)
(defq lb_kept (env-pop))
(assert-list-eq "an env popped has what was bound in it" '((lb_in 1)) (tolist lb_kept))
(assert-eq "and nobody after has it" :nil (get 'lb_in (env-push)))
(env-pop)
