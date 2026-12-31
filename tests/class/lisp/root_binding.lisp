(report-header "Binding: apply of any seq, export, and what bind skips")
(import "lib/consts/numbers.inc")

; --- apply ---
;a native function is given a seq that is not a list as a list of its
;elements, a lambda binds from any seq
(assert-eq "apply nums of a nums" (nums 1 2 3) (apply (const nums) (nums 1 2 3)))
(assert-eq "apply + of a doubles" 3.0 (n2q (apply (const +) (doubles +double_1 +double_2))))
(assert-eq "apply cat of a str, its chars" "abc" (apply (const cat) "abc"))
(assert-eq "apply a lambda of a str" "b" (apply (lambda (a b) b) "ab"))

; --- Core Environment Utils ---
((lambda () (defq local_sym 555)
		(export-symbols '(local_sym))))
(assert-eq "export-symbols" 555 (get 'local_sym))

((lambda () (defclass TestClassExtra () :nil (defmethod :test (this) 123))
		(export-classes '(TestClassExtra))))
(assert-true "export-classes" (not (nil? (get 'TestClassExtra))))

; --- Quasi-Quotation (static-qq) ---
(assert-list-eq "static-qqp" '(1 2 3) (static-qqp (1 2 3)))

; --- nested #
(defq out_b (list))
(map (# (map (# (bind '(a b) %0) (push out_b a b)) %0))
	'(((1 a) (2 b) (3 c)) ((4 d) (5 e) (6 f)) ((7 x) (8 y) (9 z))))
(assert-list-eq "nested #" '(1 a 2 b 3 c 4 d 5 e 6 f 7 x 8 y 9 z) out_b)

; --- & skips a value there is: past the end of a short list an error,
; in a function as at the top, where it read beyond the list
(defun bind-skips (r) (bind '(& vel & spin) r) (list vel spin))
(assert-list-eq "bind & skips" '(11 13) (bind-skips '(10 11 12 13)))
(assert-error "bind & past the end" (bind-skips '(10 11)) {(bind (param ...) seq) wrong_num_of_args})
(assert-error "bind & of none" (bind '(& a) '()) {(bind (param ...) seq) wrong_num_of_args})
