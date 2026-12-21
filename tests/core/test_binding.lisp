(report-header "Binding: bind, apply, eval, catch/throw")
(import "lib/consts/numbers.inc")

; --- catch & throw ---
(catch
	(throw "error message" 42)
	(progn
		; In catch handler, %0 is the error string containing the object
		(assert-true "catch object in msg" (found? %0 "42"))
		"recovered"))

; --- bind options ---
(defq b_val :nil)
(bind '(& &rest b_val) '(1 2 3))
(assert-list-eq "bind &rest" '(2 3) b_val)

(defq bo1 0 bo2 0)
(bind '(bo1 &optional bo2) '(100))
(assert-eq "bind &optional 1" 100 bo1)

(defq bi1 0 bi2 0)
;check off, the test of the very thing
(bind '(bi1 &ignore bi2) '(1 2 3))
(assert-eq "bind &ignore 1" 1 bi1)
(assert-eq "bind &ignore 2" 0 bi2) ; bi2 remains 0, skipped

; --- bind destructuring ---
(defq dx 0 dy 0)
(bind '((dx dy)) (list (list 12 13)))
(assert-eq "bind destructuring dx" 12 dx)
(assert-eq "bind destructuring dy" 13 dy)

; --- apply ---
;a native function is given a seq that is not a list as a list of its
;elements, a lambda binds from any seq
(assert-eq "apply + of a nums" 6 (apply (const +) (nums 1 2 3)))
(assert-true "apply nums of a nums" (nums? (apply (const nums) (nums 1 2 3))))
(assert-list-eq "apply nums of a nums, its elements" '(1 2 3) (apply (const nums) (nums 1 2 3)))
(assert-eq "apply + of a doubles" 3.0 (n2q (apply (const +) (doubles +double_1 +double_2))))
(assert-eq "apply cat of a str, its chars" "abc" (apply (const cat) "abc"))
(assert-true "apply list of a nums, a list" (list? (apply (const list) (nums 4 5))))
;check off, a lambda is what is applied
(assert-eq "apply a lambda of a nums" 3 (apply (lambda (a b) (+ a b)) (nums 1 2)))
(assert-eq "apply a lambda of a str" "b" (apply (lambda (a b) b) "ab"))

; --- eval ---

; --- macroexpand ---
; (inc x) expands to (#add x 1) in this environment
(defq exp (macroexpand '(inc x)))
(assert-eq "macroexpand first" "#add" (str (first exp)))
(assert-eq "macroexpand second" 'x (second exp))
(assert-eq "macroexpand third" 1 (third exp))
;a form of many lists: the expander's stack holds the lists still to be
;looked at, so a wide form fills it as a deep one does. A cap on it left
;the lists in hand unexpanded, and said nothing
(defq mx_wide (cat (list 'list) (map! (lambda () (list 'progn (list 'inc 'x))) '() 0 1500)))
(defq mx_out (macroexpand mx_wide))
(assert-true "a form of 1500 lists is expanded in every one of them"
	(some! (# (eql "#add" (str (first (second %0))))) (list mx_out) :t 1 -1))

; --- eval-list ---
(assert-list-eq "eval-list" '(3 7) (eval-list '((+ 1 2) (+ 3 4))))

; --- prebind ---
(defq px 10)
(assert-list-eq "prebind" '(px 20) (prebind '(px 20)))

; --- read from sstream ---
(defq ss (string-stream "(a b c)"))
(defq r_res (read ss))
(assert-list-eq "read sstream" '(a b c) (first r_res))

(defq ri (repl-info))
(assert-true "repl-info" (and (list?? ri) (>= (length ri) 2)))

; --- Core Environment Utils ---
((lambda () (defq local_sym 555)
		(export-symbols '(local_sym))))
(assert-eq "export-symbols" 555 (get 'local_sym))

((lambda () (defclass TestClassExtra () :nil (defmethod :test (this) 123))
		(export-classes '(TestClassExtra))))
(assert-true "export-classes" (not (nil? (get 'TestClassExtra))))

; --- exec ---
(defq exec_res :nil)
(exec '(setq exec_res 123))
(assert-eq "exec" 123 exec_res)

; --- export / export-symbols ---
(defq e_dst (env))
((lambda () (defq exported_val 999) (export e_dst '(exported_val))))
(assert-eq "export root" 999 (get 'exported_val e_dst))
(undef (env) 'e_dst)

(defq *test_export_sym* 123)
(defq e_dst (env))
(export e_dst '(*test_export_sym*))
(assert-eq "export direct root" 123 (get '*test_export_sym* e_dst))
(undef (env) 'e_dst)

; --- Quasi-Quotation (static-qq) ---
(assert-list-eq "static-qqp" '(1 2 3) (static-qqp (1 2 3)))

; --- nested #
(defq out_a (list) out_b (list))
(map (# (push out_a %0) (map (# (bind '(a b) %0) (push out_b a b)) %0))
	'(((1 a) (2 b) (3 c)) ((4 d) (5 e) (6 f)) ((7 x) (8 y) (9 z))))
(assert-list-eq "nested # a" '(((1 a) (2 b) (3 c)) ((4 d) (5 e) (6 f)) ((7 x) (8 y) (9 z))) out_a)
(assert-list-eq "nested # b" '(1 a 2 b 3 c 4 d 5 e 6 f 7 x 8 y 9 z) out_b)

; --- & skips a value there is: past the end of a short list an error,
; in a function as at the top, where it read beyond the list
(defun bind-skips (r) (bind '(& vel & spin) r) (list vel spin))
(assert-list-eq "bind & skips" '(11 13) (bind-skips '(10 11 12 13)))
(assert-eq "bind & past the end" :caught (catch (bind-skips '(10 11)) (progn :caught)))
(assert-eq "bind & past the end again" :caught (catch (bind-skips '(10 11)) (progn :caught)))
(assert-eq "bind & of none" :caught (catch (bind '(& a) '()) (progn :caught)))
