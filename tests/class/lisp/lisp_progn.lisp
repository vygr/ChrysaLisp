(report-header "Progn, if, cond and the loops: errors in a test, in a body, and in what they are given")

(defq pn_n 0)
;an error ends the forms, and the loop, it is in
(assert-error "a form of a progn" (progn (++ pn_n) (throw "pn form" 1) (++ pn_n)) {pn form})
(assert-error "the test of an if" (if (throw "pn if" 1) (++ pn_n) (++ pn_n)) {pn if})
(assert-error "of an ifn" (ifn (throw "pn ifn" 1) (++ pn_n) (++ pn_n)) {pn ifn})
(assert-error "of a cond" (cond ((throw "pn cond" 1) (++ pn_n)) (:t (++ pn_n))) {pn cond})
(assert-error "of a condn" (condn ((throw "pn condn" 1) (++ pn_n)) (:nil (++ pn_n))) {pn condn})
(assert-error "of a while" (while (throw "pn while" 1) (++ pn_n)) {pn while})
(assert-error "of an until" (until (throw "pn until" 1) (++ pn_n)) {pn until})
(assert-eq "nothing after any of them was run, but the one before the first" 1 pn_n)
(assert-error "the body of a while" (while (< pn_n 5) (if (= (++ pn_n) 3) (throw "pn body" pn_n))) {pn body})
(assert-eq "stops it there" 3 pn_n)
(assert-error "and of an until" (until (> pn_n 9) (if (= (++ pn_n) 6) (throw "pn body" pn_n))) {pn body})
(assert-eq "as well" 6 pn_n)

;what a loop gives, and one with no body
(test-cases
	(while (< pn_n 8) (++ pn_n)) :nil
	(until (if (> pn_n 9) :done) (++ pn_n)) :done
	pn_n 10
	(until (> (++ pn_n) 12)) :t
	pn_n 13)

;only the first clause that is so is looked at
(assert-eq "a cond stops at the first" 1 (progn (setq pn_n 0) (cond ((++ pn_n)) ((++ pn_n))) pn_n))
(assert-eq "a condn at the first that is not" 2 (progn (setq pn_n 0) (condn ((++ pn_n)) ((progn (++ pn_n) :nil)) ((++ pn_n))) pn_n))

(assert-error "an if of a test alone" (if 1) {(if tst form [else_form ...]) wrong_num_of_args})
(assert-error "an ifn" (ifn 1) {(ifn tst form [else_form ...]) wrong_num_of_args})
(assert-error "a while of nothing" (while) {(while tst [body]) wrong_num_of_args})
(assert-error "an until" (until) {(until tst [body]) wrong_num_of_args})
(assert-error "a cond's clause that is no list" (cond (:nil 1) 5) {(cond [(tst [body])] ...) not_a_list})
(assert-error "one of nothing" (cond ()) {(cond [(tst [body])] ...) wrong_num_of_args}) ;check off
(assert-error "a condn's that is no list" (condn (1) 5) {(condn [(tst [body])] ...) not_a_list})
(assert-error "one of nothing" (condn ()) {(condn [(tst [body])] ...) wrong_num_of_args}) ;check off
