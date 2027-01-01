(report-header "One double: angles in a turn, a number slow at both ends, a spring")

(import "lib/math/scalar.inc")

(defq tsc_tiny (const (/ 1d 1000000000d)))
(defun tsc-near (a b)
	(< (abs (- a b)) tsc_tiny))

(assert-true "an angle as the one within half a turn" (every (lambda (a to) (tsc-near (angle-near (n2d a)) (n2d to)))
	'(0.0 1.0 -1.0 3.0 -3.0) '(0.0 1.0 -1.0 3.0 -3.0)))
(assert-true "whole turns on it make no difference" (every (lambda (turns) (tsc-near (angle-near (+ 1d (* +double_2pi (n2d turns)))) 1d)) '(-3 -1 0 1 4)))
(assert-true "and as the one from 0 on" (every (lambda (turns) (tsc-near (angle-round (- (* +double_2pi (n2d turns)) 1d)) (- +double_2pi 1d))) '(-3 -1 0 1 4)))
(assert-eq "never a whole turn, just under 0" 0d (angle-round (neg (/ tsc_tiny 1000000000d))))
(assert-true "slow at both ends, and no further" (every (lambda (k to) (tsc-near (ease-unit (n2d k)) (n2d to))) '(-1.0 0.0 0.25 0.5 0.75 1.0 2.0) '(0.0 0.0 0.15625 0.5 0.84375 1.0 1.0)))

(defun tsc-sprung (steps dt zeta)
	;how far one gets from 0 toward 1, and the furthest it was
	(defq x 0d v 0d most 0d)
	(times steps
		(bind '(nx nv) (if zeta (spring-step x v 1d dt 2d zeta) (spring-step x v 1d dt 2d)))
		(setq x nx v nv most (max most x)))
	(list x most))

(defq tsc_dt (const (/ 1d 60d)))
(bind '(x most) (tsc-sprung 600 tsc_dt :nil))
(assert-true "a spring comes to where it is to go" (< (abs (- x 1d)) (const (/ 1d 1000d))))
(assert-true "and never past it" (<= most 1d))
(assert-true "one damped less swings past" (> (second (tsc-sprung 600 tsc_dt 0.25d)) 1.2d))
(assert-list-eq "a step is no longer than a tenth of a second" (tsc-sprung 1 0.1d :nil) (tsc-sprung 1 4d :nil))
