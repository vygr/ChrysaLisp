(report-header "Eval and eval-list: in an environment that is given")

(defq le_x 1 le_env (env 1))
(def le_env 'le_x 2)
(assert-list-eq "a form in this environment, and in another" '(1 2) (list (eval 'le_x) (eval 'le_x le_env)))
(eval (list (const defq) 'le_y 3) le_env)
(assert-list-eq "what is bound there is there, not here" '(3 :nil) (list (get 'le_y le_env) (get 'le_y)))
;one with no parent has nothing but what is in it
(assert-error "a symbol only this one has" (eval 'le_env le_env) {(eval form [env]) symbol_not_bound})
(assert-eq "after an error there, this one is back" 1 le_x)

(assert-eq "a symbol's value is not evaluated again" 'le_x (eval ''le_x))
(assert-list-eq "what is its own value" '(5 "s" :k 1.5) (map (const eval) (list 5 "s" :k 1.5)))
(assert-error "a list of nothing" (eval (list)) {(eval form [env]) not_a_function})
(assert-error "an env that is not one" (eval 1 2) {(eval form [env]) wrong_types})

;eval-list puts the values in the list it is given
(defq le_list (list 'le_x '(+ le_x 1) 7))
(assert-eq "eval-list gives the list it was given" (weak-ref le_list) (weak-ref (eval-list le_list)))
(assert-list-eq "each in it now its value" '(1 2 7) le_list)
(assert-list-eq "in another environment" '(2 le_x) (eval-list (list 'le_x (list quote 'le_x)) le_env))
(assert-eq "of none" 0 (length (eval-list (list))))
(assert-error "an error of one of them" (eval-list (list 1 'le_none 2)) {(eval form [env]) symbol_not_bound})
(assert-error "of what is not a list" (eval-list (nums 1)) {(eval-list list [env]) wrong_types})
(assert-error "nor of a map" (eval-list (env 1)) {(eval-list list [env]) wrong_types})
(assert-error "in what is no env" (eval-list (list) 5) {(eval-list list [env]) wrong_types})
