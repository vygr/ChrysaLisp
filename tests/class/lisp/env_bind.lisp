(report-header "Bind: what it gives, the last but one kinds of name, and lists in lists")

(defun eb-bind (names vals) (bind names vals))
(test-cases
	;the last value bound, :nil if none was
	(eb-bind '(a b) '(1 2)) 2
	(eb-bind '() '()) :nil
	(eb-bind '(a &rest b) '(1 2 3)) '(2 3)
	(eb-bind '((a b)) '((1 2))) 2)

;&most, all but the last, is of a kind with the seq, and a name comes after
(defun eb-most (vals) (bind '(a &most b c) vals) (list a b c))
(test-cases
	(eb-most '(1 2 3 4)) '(1 (2 3) 4)
	(eb-most '(1 2)) '(1 () 2)
	(eb-most "wxyz") '("w" "xy" "z")
	(eb-most (nums 1 2 3)) '(1 (2) 3))
(assert-true "a nums of a nums" (nums? (second (eb-most (nums 1 2 3)))))
(assert-error "nothing after it for the last" (eb-bind '(&most a) '(1 2)) {(bind (param ...) seq) wrong_num_of_args})

;names in names, as deep as the values, each with its own &optional and &rest
(assert-list-eq "lists in lists" '(1 2 (3 4) :nil 5)
	(progn (bind '((a (b &rest c)) (&optional d) e) '((1 (2 3 4)) () 5)) (list a b c d e)))
(assert-list-eq "a str and a nums taken apart in one" '("a" "b" 1 2)
	(progn (bind '((a b) (c d)) (list "ab" (nums 1 2))) (list a b c d)))
(assert-error "too few in one of them" (eb-bind '((a b) c) '((1) 2)) {(bind (param ...) seq) wrong_num_of_args})
(assert-error "too many in one" (eb-bind '((a) c) '((1 2) 2)) {(bind (param ...) seq) wrong_num_of_args})
(assert-error "one that is no seq" (eb-bind '((a)) '(1)) {(bind (param ...) seq) not_a_sequence})
(assert-error "a name that is no name" (eb-bind '(a 5) '(1 2)) {(bind (param ...) seq) not_a_list})
(assert-error "names that are no list" (eb-bind 'a '(1)) {(bind (param ...) seq) not_a_list})
(assert-list-eq "an error has the names and the values" '((a b) (1)) (catch (eb-bind '(a b) '(1)) %3))

;a call of a lambda binds by a quick path of its own: more names than it
;has room for, and the same name twice
(defun eb-many (a b c d e f g h i j k l) (list a b c d e f g h i j k l))
(assert-list-eq "a call of a dozen" '(1 2 3 4 5 6 7 8 9 10 11 12) (eb-many 1 2 3 4 5 6 7 8 9 10 11 12))
(assert-error "one too few of them" (eb-many 1 2 3 4 5 6 7 8 9 10 11) {(bind (param ...) seq) wrong_num_of_args})
(assert-error "one too many" (eb-many 1 2 3 4 5 6 7 8 9 10 11 12 13) {(bind (param ...) seq) wrong_num_of_args})
(assert-eq "a name twice is its last value, in a call as in a bind" 2 ((lambda (a a) a) 1 2))
(assert-eq "here" 2 (progn (eb-bind '(a a) '(1 2))))
