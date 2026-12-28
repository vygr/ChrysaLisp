(report-header "A race's plan: a place on its canvas, and back")

(import "gui/lisp.inc")
(import "lib/nav/race_plan.inc")

;a plan 40 metres by 90 fitted into a square canvas: a place on it is found again
(defq rp_plan (list) rp_back :nil)
(times +race_plan_size (push rp_plan 0))
(elem-set rp_plan +race_plan_w 40)
(elem-set rp_plan +race_plan_h 90)
(each (lambda ((size what))
	(elem-set rp_plan +race_plan_what what)
	(defq fit (plan-fit rp_plan size size 10.0))
	(each (lambda ((x y))
			(bind '(px py) (plan-point fit x y))
			(assert-true "it is on the canvas" (and (<= 0.0 px (n2q size)) (<= 0.0 py (n2q size))))
			(bind '(bx by) (plan-place fit px py))
			(assert-true "and the place there is the place it was" (< (max (abs (- bx (n2d x))) (abs (- by (n2d y)))) +double_1/10)))
		'((0 0) (40 90) (12 71)))) '((160 :plan) (480 :plan) (480 :plan_turned)))
;one that is turned has its corner at the bottom right, the far one at the top left
(defq rp_fit (plan-fit rp_plan 200 200 10.0))
(bind '((ax ay) (bx by)) (list (plan-point rp_fit 0 0) (plan-point rp_fit 40 90)))
(assert-true "one that is turned is half round" (and (> ax bx) (> ay by)))
