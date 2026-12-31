(report-header "Flow & Binding Edges: return values, optional args, scoping")

; --- only :nil is false ---
(test-cases
	(not :nil) :t
	(not 0) :nil)

; --- what a conditional gives when it has nothing to run ---
(test-cases
	;the else is an implicit progn
	(if :nil 1 2 3) 3
	(ifn :nil 1) 1
	;with no else, ifn gives the test value
	(ifn :t 1) :t
	(ifn :t 1 2 3) 3
	(when :t) :t
	(when :nil 1) :nil
	(unless :t 1) :nil)

; --- nor and nand, (not (or ...)) and (not (and ...)), each test only
; till one decides, and only :t or :nil ---
(defq fe_tried 0)
(test-cases
	(nor) :t
	(nor :nil 5) :nil
	(nand) :nil
	(nand 5 6) :nil
	(nand 5 :nil) :t
	(progn (nor (++ fe_tried) (++ fe_tried)) fe_tried) 1
	(progn (nand :nil (++ fe_tried)) fe_tried) 1
	(progn (nand 1 (++ fe_tried) (++ fe_tried)) fe_tried) 3)

; --- cond and case ---
(test-cases
	(cond) :nil
	;a clause with no body gives its test value
	(cond (5)) 5 ;check off
	(cond ((= 1 2) 1) ((= 1 1))) :t
	(cond (:nil 1) (:t 2 3)) 3
	(case 3 (1 :a) (2 :b)) :nil
	(case 3 (1 :a) (:t :z)) :z
	(case 2 ((1 2) :ab) (3 :c)) :ab
	(case "b" ("a" 1) ("b" 2)) 2
	(case 1.5 (1.0 "one") (1.5 "one-half") (:t "none")) "one-half"
	;a clause that is :nil is not the :t one
	(case 1 (1 :nil) (:t 2)) :nil
	;bodies to run, one found and none
	(case 1 (1 (+ 1 1)) (:t 0)) 2
	(case 9 (1 (+ 1 1)) (:t (+ 2 2))) 4
	;the keys said first, one with a clause and one without
	(pcase :b '(:a :b :c) (:a 1) ((:b :c) 2)) 2
	(pcase :c '(:a :b :c) (:a 1) (:t 3)) 3)
(assert-error "a case with a key twice" (exec '(case 1 (1 2) (1 3))) {Multiple matching case keys !})

; --- condn, the first false clause runs ---
(test-cases
	(condn ((= 1 1) "A") ((= 1 2) "B") (:t "C")) "B"
	(condn (456)) 456 ;check off, a (condn) of one clause is what is tried
	(condn (123) (:nil)) :nil)

; --- and, or, with no and one argument ---
(test-cases
	(and) :t
	(and 1 2 3) 3	(and 1 :nil 3) :nil
	(or) :nil		(or :nil) :nil
	(or :nil 2 3) 2	(or :nil :nil) :nil)

(defq flow_for 0)
(for 3 7
	(setq flow_for (+ flow_for (!))))
(assert-eq "for index sum" 18 flow_for)

; --- optional, rest and nested lambda arguments ---
(test-cases
	((lambda (&optional a b) (list a b)) 1) '(1 :nil)
	((lambda (a &optional b &rest c) (list a b c)) 1) '(1 :nil ())
	((lambda (a &optional b &rest c) (list a b c)) 1 2 3 4) '(1 2 (3 4))
	((lambda (&rest r) r)) '()
	((lambda ((a b) c) (list a b c)) (list 1 2) 3) '(1 2 3)
	((lambda ((a &rest b)) (list a b)) (list 1 2 3)) '(1 (2 3))
	((lambda ((a &optional b)) (list a b)) (list 1)) '(1 :nil))

; --- bind over any sequence type ---
(defun flow-bind (params seq)
	(bind params seq)
	(map (const eval) (filter (# (not (starts-with "&" %0))) params)))

(test-cases
	(flow-bind '(a b c) "xyz") '("x" "y" "z")
	(flow-bind '(a b) (nums 5 6)) '(5 6)
	;the rest of a string is a string
	(flow-bind '(a &rest b) "xyz") '("x" "yz")
	(flow-bind '(&most m l) (list 1)) '(() 1)
	(flow-bind '(a & c) (list 1 2 3)) '(1 3)
	(flow-bind '(&optional a) (list)) '(:nil)
	(flow-bind '() (list)) '())

; --- defq, setq, setd ---
(defq flow_a 1 flow_b flow_a)
(assert-eq "defq sees earlier pair" 1 flow_b)
(defq flow_d :nil flow_e 2)
(setd flow_d 1 flow_e 3)
(assert-eq "setd sets :nil" 1 flow_d)
(assert-eq "setd pair leaves a value" 2 flow_e)

; --- dynamic scope: a function sees its caller's variables ---
(defq flow_v 1)
((lambda () (setq flow_v 2)))
((lambda () (defq flow_v 3)))
(assert-eq "defq in a call is local" 2 flow_v)
((lambda (flow_v) (setq flow_v 4)) 5)
(assert-eq "setq of an argument is local" 2 flow_v)

(defun flow-free () flow_dyn)
(defq flow_dyn 7)
(assert-eq "free variable from definer scope" 7 (flow-free))
(assert-eq "free variable from caller scope" 9 ((lambda (flow_dyn) (flow-free)) 9))

(assert-eq "let* sees earlier" 3 (let* ((a 1) (b (+ a 1))) (+ a b)))
(assert-eq "let empty" 5 (let () 5))
(let ((flow_v 9)) (setq flow_v 10))
(assert-eq "let setq is local" 2 flow_v)

; --- environments ---
(defq flow_env (env 1))
(def flow_env 'y 2)
(def flow_env 'y 3)
(assert-eq "env def again replaces" 1 (length (tolist flow_env)))
(assert-eq "get unbound" :nil (get 'flow_no_such_symbol))
;a pushed env reads and sets as plain variables, one of its own or an outer one
(defq flow_outer 7)
(env-push flow_env)
(setq y 4 flow_outer 8)
(env-pop)
(assert-list-eq "setq of a pushed env's own, and of an outer variable" '(4 8) (list (get 'y flow_env) flow_outer))

; --- eval, quote, quasi-quote, macro expansion ---
(defq flow_q 5)
(test-cases
	(identity :nil) :nil
	(identity) :nil
	(const (+ 1 2)) 3
	(static-qq (a ,flow_q ~(list 1 2))) '(a 5 1 2)
	`() '()
	`a 'a
	(exec '(inc 1)) 2
	(lambda-func? (lambda ())) :t
	(lambda-func? first) :nil
	(macro-func? when) :t)

; --- catch, the handler must give non :nil to stop the error ---
(test-cases
	(catch 5 :t) 5
	(catch (progn (catch (throw "in" 1) :t) 7) :t) 7)
