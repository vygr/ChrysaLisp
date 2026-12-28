(report-header "Def, set, get, undef, env: what each gives, and what each refuses")

(defq hl_env (env 4))
(test-cases
	;the last value put
	(def hl_env 'a 1 'b 2) 2
	(set hl_env 'a 3 'b 4) 4
	(get 'a hl_env) 3
	;(get) looks up through the parents, (def?) in the one it is given
	(def? 'a hl_env) 3
	(def? 'zz hl_env) :nil
	(get 'zz hl_env) :nil
	(sort (map (const first) (tolist hl_env))) '(a b)
	;it gives the environment, one not there is no error
	(eql (undef hl_env 'a 'zz) hl_env) :t
	(tolist hl_env) '((b 4))
	(tolist (env 1)) '()
	;one made with a number has no parent, one made here has this
	(penv hl_env) :nil)

;a name in two at once: the nearest
(defun hl-in (hl_v) (list hl_v (get 'hl_v (penv)) (def? 'hl_v (env)) (def? 'hl_out (env)) (get 'hl_out)))
(defq hl_v 1 hl_out 5)
(assert-list-eq "here, the one before, here alone, and not here but above" '(2 1 2 :nil 5) (hl-in 2))

;a constant is put but the once, unless it is let go first
(def hl_env '+hl_k 1)
(assert-error "a constant set" (set hl_env '+hl_k 2) {(set env sym val [sym val] ...) rebind_constant})
(assert-eq "is as it was" 1 (get '+hl_k hl_env))

(assert-error "set of what is not bound" (set hl_env 'zz 1) {(set env sym val [sym val] ...) symbol_not_bound})
(assert-error "setq" (setq hl_none 1) {(setq sym val [sym val] ...) symbol_not_bound})
(assert-error "def with no value" (def hl_env 'a) {(def env sym val [sym val] ...) wrong_num_of_args})
(assert-error "with one too few" (def hl_env 'a 1 'c) {(def env sym val [sym val] ...) wrong_num_of_args})
(assert-error "in what is no environment" (def (list) 'a 1) {(def env sym val [sym val] ...) not_an_environment})
(assert-error "of a name that is a str" (def hl_env "a" 1) {(def env sym val [sym val] ...) not_a_symbol})
(assert-error "set, the same" (set hl_env "a" 1) {(set env sym val [sym val] ...) not_a_symbol})
(assert-error "undef of no name" (undef hl_env) {(undef env sym [sym] ...) wrong_num_of_args})
(assert-error "in what is no environment" (undef 5 'a) {(undef env sym [sym] ...) not_an_environment})
(assert-error "of a str" (undef hl_env "a") {(undef env sym [sym] ...) not_a_symbol})
(assert-error "tolist of a list" (tolist (list)) {(tolist env) not_an_environment})
(assert-error "def? of a str" (def? "a") {(def? sym [env]) wrong_types})
(assert-error "penv of a num" (penv 5) {(penv [env]) wrong_types})
(each (lambda (buckets)
		(assert-error (cat "an env of " (str buckets)) (env buckets) {(env [num]) wrong_types})
		(assert-error (cat "resized to " (str buckets)) (env-resize buckets hl_env) {(env-resize num [env]) wrong_types})
		(assert-error (cat "copied to " (str buckets)) (env-copy hl_env buckets) {(env-copy env num) wrong_types}))
	'(0 -1 1.5))
(assert-error "a copy of what is no environment" (env-copy (list) 1) {(env-copy env num) wrong_types})
(assert-list-eq "after all of which it is as it was" '((+hl_k 1) (b 4)) (sort (tolist hl_env) (# (cmp (first %0) (first %1)))))
