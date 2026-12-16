;the VP classes :hset and :hmap, under every symbol the Lisp looks up: a
;symbol evaluated, from this lambda and from those above it, an
;environment of one bucket and of many read, bound and set, a method of an
;object called, a symbol and a number interned, a form prebound. Eight of
;the thing each time round, so the loop is little of what is timed
(defq bh_n 20000 bh_keys (map! (# (sym (cat "bh_key_" (str (!))))) '() 0 64)
	bh_key (elem-get bh_keys 37) bh_none 'bh_key_none
	bh_seq (map! (const !) '() 0 1000) bh_turns (/ bh_n 1000)
	bh_env4 (env 1) bh_env64 (env 1) bh_env31 (env 31) bh_env509 (env 509)
	bh_root (env) bh_task (env) bh_up :nil
	bh_short "bh_key_37" bh_long "bh_a_long_name_of_a_symbol_that_is_there"
	bh_form '(bh_p1 (bh_p2 bh_p3) (bh_p4 bh_p5 (bh_p6))))
(while (setq bh_up (penv bh_root)) (setq bh_task bh_root bh_root bh_up))
(each! (# (def bh_env4 %0 (!))) (list bh_keys) 36 40)
(each (# (def bh_env64 %0 (!)) (def bh_env31 %0 (!)) (def bh_env509 %0 (!))) bh_keys)
(def bh_root 'bh_root_var 1)
(def bh_task 'bh_task_var 1)
(sym bh_long)

(defmacro bh-8 (c form)
	; (bh-8 count form)
	`(times ,c ,form ,form ,form ,form ,form ,form ,form ,form))

(defmacro bh-each-8 (form)
	; (bh-each-8 form)
	;the form eight times in a lambda of one name, bh_v, called bh_n times
	`(times bh_turns (each! (lambda (bh_v) ,form ,form ,form ,form ,form ,form ,form ,form)
		(list bh_seq))))

(defun bh-up1 (bh_v bh_c)
	(bh-8 bh_c bh_v))

(defun bh-up4 (bh_v bh_c)
	((lambda (bh_a1 bh_a2 bh_a3 bh_a4)
		((lambda (bh_b1 bh_b2 bh_b3 bh_b4)
			((lambda (bh_c1 bh_c2 bh_c3 bh_c4)
				(bh-8 bh_c bh_v))
			1 2 3 4)) 1 2 3 4)) 1 2 3 4))

(defun bh-set1 (bh_v bh_c)
	(bh-8 bh_c (setq bh_v 1)))

(defclass Bh_one () :nil
	(def this :field 1)
	(defmethod :one () this)
	(defmethod :two () this)
	(defmethod :three () this)
	(defmethod :four () this)
	(defmethod :five () this)
	(defmethod :six () this)
	(defmethod :seven () this))

(defclass Bh_two () :nil
	(def this :field 1)
	(defmethod :seven () this)
	(defmethod :six () this)
	(defmethod :five () this)
	(defmethod :four () this)
	(defmethod :three () this)
	(defmethod :two () this)
	(defmethod :one () this))

(defq bh_one (Bh_one) bh_two (Bh_two))

;a symbol evaluated
(bench "a symbol, this lambda's" (* 8 bh_n) (bh-each-8 bh_v))
(bench "a symbol, one lambda up" (* 8 bh_n) (bh-up1 1 bh_n))
(bench "a symbol, past 3 lambdas of 4 names" (* 8 bh_n) (bh-up4 1 bh_n))
(bench "a symbol, the task's, 19 buckets" (* 8 bh_n) (bh-8 bh_n bh_task_var))
(bench "a symbol, the root's, 509 buckets" (* 8 bh_n) (bh-8 bh_n bh_root_var))

;an environment read
(bench "(get sym env), 1 bucket, 4 in it" (* 8 bh_n) (bh-8 bh_n (get bh_key bh_env4)))
(bench "(get sym env), 1 bucket, 64 in it" (* 8 bh_n) (bh-8 bh_n (get bh_key bh_env64)))
(bench "(get sym env), 31 buckets, 64 in it" (* 8 bh_n) (bh-8 bh_n (get bh_key bh_env31)))
(bench "(get sym env), 509 buckets, 64 in it" (* 8 bh_n) (bh-8 bh_n (get bh_key bh_env509)))
(bench "(get sym env), 1 bucket of 4 then of 64" (* 8 bh_n)
	(times bh_n (get bh_key bh_env4) (get bh_key bh_env64) (get bh_key bh_env4) (get bh_key bh_env64)
		(get bh_key bh_env4) (get bh_key bh_env64) (get bh_key bh_env4) (get bh_key bh_env64)))
(bench "(get sym env), not there, 1 bucket, 4 in it" (* 8 bh_n) (bh-8 bh_n (get bh_none bh_env4)))
(bench "(get sym env), not there, 1 bucket, 64 in it" (* 8 bh_n) (bh-8 bh_n (get bh_none bh_env64)))
(bench "(get sym env), not there, 31 buckets, 64 in it" (* 8 bh_n) (bh-8 bh_n (get bh_none bh_env31)))
(bench "(get sym env), not there, 509 buckets, 64 in it" (* 8 bh_n) (bh-8 bh_n (get bh_none bh_env509)))
(bench "(def? sym env), 1 bucket, 64 in it" (* 8 bh_n) (bh-8 bh_n (def? bh_key bh_env64)))
(bench "(def? sym env), 509 buckets, 64 in it" (* 8 bh_n) (bh-8 bh_n (def? bh_key bh_env509)))
(bench "(def? sym env), not there, 1 bucket, 64 in it" (* 8 bh_n) (bh-8 bh_n (def? bh_none bh_env64)))

;an environment bound and set
(bench "(def env sym val), the value it has, 1 bucket, 64 in it" (* 8 bh_n) (bh-8 bh_n (def bh_env64 bh_key 37)))
(bench "(def env sym val), the value it has, 509 buckets, 64 in it" (* 8 bh_n) (bh-8 bh_n (def bh_env509 bh_key 37)))
(bench "(def env sym val), a new value, 1 bucket, 64 in it" (* 8 bh_n)
	(times bh_n (def bh_env64 bh_key 1) (def bh_env64 bh_key 2) (def bh_env64 bh_key 1) (def bh_env64 bh_key 2)
		(def bh_env64 bh_key 1) (def bh_env64 bh_key 2) (def bh_env64 bh_key 1) (def bh_env64 bh_key 37)))
(bench "(set env sym val), the value it has, 1 bucket, 64 in it" (* 8 bh_n) (bh-8 bh_n (set bh_env64 bh_key 37)))
(bench "(set env sym val), a new value, 509 buckets, 64 in it" (* 8 bh_n)
	(times bh_n (set bh_env509 bh_key 1) (set bh_env509 bh_key 2) (set bh_env509 bh_key 1) (set bh_env509 bh_key 2)
		(set bh_env509 bh_key 1) (set bh_env509 bh_key 2) (set bh_env509 bh_key 1) (set bh_env509 bh_key 37)))
(bench "(undef env sym) and (def) again, 1 bucket, 64 in it" (* 4 bh_n)
	(times bh_n (undef bh_env64 bh_key) (def bh_env64 bh_key 37) (undef bh_env64 bh_key) (def bh_env64 bh_key 37)
		(undef bh_env64 bh_key) (def bh_env64 bh_key 37) (undef bh_env64 bh_key) (def bh_env64 bh_key 37)))
(bench "an (env 1) made, 64 put in it, each" (* 64 (/ bh_n 50))
	(times (/ bh_n 50) (defq bh_e (env 1)) (each (# (def bh_e %0 1)) bh_keys)))
(bench "an (env 31) made, 64 put in it, each" (* 64 (/ bh_n 50))
	(times (/ bh_n 50) (defq bh_e (env 31)) (each (# (def bh_e %0 1)) bh_keys)))

;the names of a lambda bound and set
(bench "(defq sym val), there, this lambda's" (* 8 bh_n) (bh-each-8 (defq bh_v 1)))
(bench "(setq sym val), this lambda's" (* 8 bh_n) (bh-each-8 (setq bh_v 1)))
(bench "(setq sym val), one lambda up" (* 8 bh_n) (bh-set1 1 bh_n))
(bench "(defq a 1 b 2 c 3 d 4), new, each" (* 8 bh_n)
	(times bh_n (defq bh_a 1 bh_b 2 bh_c 3 bh_d 4) (defq bh_e 1 bh_f 2 bh_g 3 bh_h 4)))

;a method called
(bench "(. obj :method), of 9" (* 8 bh_n) (bh-8 bh_n (. bh_one :four)))
(bench "(. obj :method), two classes in turn, its slot not the same" (* 8 bh_n)
	(times bh_n (. bh_one :two) (. bh_two :two) (. bh_one :two) (. bh_two :two)
		(. bh_one :two) (. bh_two :two) (. bh_one :two) (. bh_two :two)))
(bench "(get :field obj)" (* 8 bh_n) (bh-8 bh_n (get :field bh_one)))

;an environment as a whole
(bench "(tolist env), 1 bucket, 64 in it, each" (* 64 (/ bh_n 50)) (times (/ bh_n 50) (tolist bh_env64)))
(bench "(tolist env), 31 buckets, 64 in it, each" (* 64 (/ bh_n 50)) (times (/ bh_n 50) (tolist bh_env31)))
(bench "(env-copy env 1), 64 in it, each" (* 64 (/ bh_n 50)) (times (/ bh_n 50) (env-copy bh_env64 1)))
(bench "(env-copy env 31), 64 in it, each" (* 64 (/ bh_n 50)) (times (/ bh_n 50) (env-copy bh_env64 31)))

;the sets of symbols and of numbers, and the reader's look at a form
(bench "(sym str), there, 9 chars" (* 8 bh_n) (bh-8 bh_n (sym bh_short)))
(bench "(sym str), there, 40 chars" (* 8 bh_n) (bh-8 bh_n (sym bh_long)))
(bench "(num num), there" (* 8 bh_n) (bh-8 bh_n (num 1234567)))
(bench "(prebind form), 4 lists, no first name bound" (* 4 bh_n) (times bh_n (prebind bh_form)))

(undef bh_root 'bh_root_var)
(undef bh_task 'bh_task_var)
