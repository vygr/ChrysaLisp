(report-header "Predicates & State")
(import "lib/consts/numbers.inc")

; the four that make a function or a quote, as a symbol and as the thing itself
(assert-list-eq "lambda? macro? quote? quasi-quote?" '(:t :t :t :t :t :t :t :t)
	(map (# (if %0 :t :nil)) (list
		(lambda? 'lambda) (lambda? (const lambda)) (macro? 'macro) (macro? (const macro))
		(quote? 'quote) (quote? (const quote)) (quasi-quote? 'quasi-quote) (quasi-quote? (const quasi-quote)))))
(assert-list-eq "atom? of a symbol, a num, a str and a list, msafe? of a symbol and a num" '(:t :t :t :nil :t :t)
	(map (# (if %0 :t :nil)) (list
		(atom? :abc) (atom? 123) (atom? "abc") (atom? (list 1 2)) (msafe? 'abc) (msafe? 123))))

; (env-push) pushes a new empty env, (env-pop) returns the popped env
(defq old_env (env) inner_env :nil pushed_env :nil)
(setq pushed_env (env-push) inner_env (env))
(defq inner_val 1)
(defq popped_env (env-pop))
(assert-list-eq "a new env is what the push and the pop give, has its own names, and no parent once popped"
	'(:t :t :t 1 :nil :nil)
	(list (eql pushed_env inner_env) (eql popped_env inner_env) (eql old_env (env))
		(get 'inner_val popped_env) (def? 'inner_val) (penv popped_env)))
(undef (env) 'old_env 'inner_env 'pushed_env 'popped_env)

; (env-push env) pushes the given env as the current scope, and pushes nest
(defq old_env (env) e1 (env 1) e3 (env 1) nest_ok :nil got_push (list) got_pop (list))
(def e1 'pushed_val 43)
(def e3 'nested_val 7)
(push got_push (env-push e1))
(push got_push (env-push e3))
(setq nest_ok (and (eql (env) e3) (eql (penv) e1) (eql (penv e1) old_env) (= nested_val 7))
	pushed_val (+ pushed_val nested_val))
(push got_pop (env-pop))
(setq nest_ok (and nest_ok (eql (env) e1) (not (penv e3))))
(push got_pop (env-pop))
(assert-list-eq "envs pushed one in another, and popped" '(:t :t :t :t 50 :nil)
	(list nest_ok (eql got_push (list e1 e3)) (eql got_pop (list e3 e1)) (eql (env) old_env)
		(get 'pushed_val e1) (penv e1)))
(undef (env) 'old_env 'e1 'e3 'nest_ok 'got_push 'got_pop)

; --- a predicate with one ? is true of all that is built on its class, one with two of the class itself ---
(defq pq_float (const (n2f 1.5)) pq_things (list
	(list 'num 3) (list 'fixed 1.5) (list 'double (const (n2d 1.5))) (list 'float pq_float)
	(list 'str "a") (list 'empty "") (list 'sym 'a) (list 'key :a) (list 'none :nil)
	(list 'list (list)) (list 'nums (nums 1)) (list 'fixeds (fixeds 1.0)) (list 'doubles (doubles +double_1))
	(list 'floats (floats pq_float)) (list 'path (path)) (list 'shorts (shorts 1)) (list 'env (env 1))))
(defun pq-which (&rest preds)
	; (pq-which pred ...) -> ((name ...) ...)
	;the things each is true of. What it gives when it is true may be 0
	(map (lambda (pred) (map (const first) (filter (# (pred (second %0))) pq_things))) preds))

(assert-list-eq "num? fixed? double? float?" '((num fixed double float) (fixed double float) (double float) (float))
	(pq-which (const num?) (const fixed?) (const double?) (const float?)))
(assert-list-eq "num?? fixed?? double?? float??" '((num) (fixed) (double) (float))
	(pq-which (const num??) (const fixed??) (const double??) (const float??)))
(assert-list-eq "str? sym? str??" '((str empty sym key none) (sym key none) (str empty))
	(pq-which (const str?) (const sym?) (const str??)))
(assert-list-eq "seq? array? list?" '((str empty sym key none list nums fixeds doubles floats path shorts env)
		(list nums fixeds doubles floats path shorts env) (list env))
	(pq-which (const seq?) (const array?) (const list?)))
(assert-list-eq "nums? fixeds? doubles? floats? shorts?" '((nums fixeds doubles floats path) (fixeds doubles floats path) (doubles floats) (floats) (shorts))
	(pq-which (const nums?) (const fixeds?) (const doubles?) (const floats?) (const shorts?)))
(assert-list-eq "env? ints?" '((env) ())
	(pq-which (const env?) (const ints?)))
(assert-list-eq "list?? nums?? fixeds?? doubles?? floats??" '((list) (nums) (fixeds) (doubles) (floats))
	(pq-which (const list??) (const nums??) (const fixeds??) (const doubles??) (const floats??)))

;a list is the same as another that holds the very same things. A map, a set, and a view,
;which is a map, is itself and no other: two that hold the same are still
;two. They were the same as each other once maps were made a kind of list,
;class/hmap/class.inc, and a view could not be found in a list of views
(defq pr_e1 (env 1) pr_e2 (env 1))
(def pr_e1 'a 1) (def pr_e2 'a 1)
(assert-eq "an environment is found in a list where it is, not where another that holds the same is"
	1 (find pr_e2 (list pr_e1 pr_e2)))
(defq pr_m1 (Fmap) pr_m2 (Fmap) pr_s1 (Fset) pr_s2 (Fset) pr_x1 (Xmap) pr_x2 (Xmap) pr_l1 (Lmap) pr_l2 (Lmap))
(assert-list-eq "two maps and two sets, of each kind, are two" '(:nil :nil :nil :nil)
	(list (eql pr_m1 pr_m2) (eql pr_s1 pr_s2) (eql pr_x1 pr_x2) (eql pr_l1 pr_l2)))
(defq pr_str "a")
(assert-eq "two lists that hold the very same things are the same" :t (eql (list pr_str 'b) (list pr_str 'b)))
(assert-eq "two that hold things that are only alike are not" :nil (eql (list "a") (list "a")))
