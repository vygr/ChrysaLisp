(report-header "One double: angles in a turn, a number slow at both ends, a spring")

(import "lib/math/scalar.inc")

(defq tsc_tiny (const (/ +double_1 (n2d 1000000000))))
(defun tsc-near (a b)
	(< (abs (- a b)) tsc_tiny))

(assert-true "an angle as the one within half a turn" (every (lambda (a to) (tsc-near (angle-near (n2d a)) (n2d to)))
	'(0.0 1.0 -1.0 3.0 -3.0) '(0.0 1.0 -1.0 3.0 -3.0)))
(assert-true "whole turns on it make no difference" (every (lambda (turns) (tsc-near (angle-near (+ +double_1 (* +double_2pi (n2d turns)))) +double_1)) '(-3 -1 0 1 4)))
(assert-true "and as the one from 0 on" (every (lambda (turns) (tsc-near (angle-round (- (* +double_2pi (n2d turns)) +double_1)) (- +double_2pi +double_1))) '(-3 -1 0 1 4)))
(assert-eq "never a whole turn, just under 0" +double_0 (angle-round (neg (/ tsc_tiny (const (n2d 1000000000))))))
(assert-true "slow at both ends, and no further" (every (lambda (k to) (tsc-near (ease-unit (n2d k)) (n2d to))) '(-1.0 0.0 0.25 0.5 0.75 1.0 2.0) '(0.0 0.0 0.15625 0.5 0.84375 1.0 1.0)))

(defun tsc-sprung (steps dt zeta)
	;how far one gets from 0 toward 1, and the furthest it was
	(defq x +double_0 v +double_0 most +double_0)
	(times steps
		(bind '(nx nv) (if zeta (spring-step x v +double_1 dt +double_2 zeta) (spring-step x v +double_1 dt +double_2)))
		(setq x nx v nv most (max most x)))
	(list x most))

(defq tsc_dt (const (/ +double_1 (n2d 60))))
(bind '(x most) (tsc-sprung 600 tsc_dt :nil))
(assert-true "a spring comes to where it is to go" (< (abs (- x +double_1)) (const (/ +double_1 (n2d 1000)))))
(assert-true "and never past it" (<= most +double_1))
(assert-true "one damped less swings past" (> (second (tsc-sprung 600 tsc_dt +double_1/4)) (const (n2d 1.2))))
(assert-list-eq "a step is no longer than a tenth of a second" (tsc-sprung 1 +double_1/10 :nil) (tsc-sprung 1 +double_4 :nil))
