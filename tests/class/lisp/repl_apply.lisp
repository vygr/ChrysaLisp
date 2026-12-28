(report-header "A lambda's call: its own environment, gone when it ends, and what is no function")

(assert-eq "a body of none gives the last thing bound" 2 (apply (list 'lambda '(a b)) '(1 2)))
(assert-eq "and of no parameters either, :nil" :nil (apply (list 'lambda '()) '()))
(assert-eq "one of the symbol, not bound to the function" 3 (apply (list 'lambda '(a) '(+ a 1)) '(2)))

;a call in a call has its own names, and each its own again after
(defun ra-fact (n) (if (< n 2) 1 (* n (ra-fact (dec n))))) ;check off, a call in a call
(assert-eq "one that calls itself" 3628800 (ra-fact 10))
(defun ra-deep (n) (if (= n 0) 0 (inc (ra-deep (dec n))))) ;check off
(assert-eq "a hundred deep, each with its own n" 100 (ra-deep 100))

;what it bound is gone, and an environment kept is not used again for another
(defq ra_envs (map (lambda (v) (env)) '(1 2 3)))
(assert-list-eq "the environment of each call, kept, has its own" '(1 2 3) (map (# (get 'v %0)) ra_envs))
(assert-eq "and none of them is here" :nil (get 'v))

(assert-error "a form that starts with a str" ("ra" 1) {(lambda ([arg ...]) body) not_a_function})
(assert-error "a keyword called" (:ra 1) {(lambda ([arg ...]) body) not_a_function})
(assert-error "a list of one" (apply (list 'ra) '()) {(lambda ([arg ...]) body) wrong_num_of_args})
(assert-error "parameters that are no list" (apply (list 'lambda 5 1) '(1)) {(bind (param ...) seq) not_a_list})
