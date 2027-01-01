(import "lib/consts/numbers.inc")

(report-header "The numbers with names")

;as near as each kind holds them, by what they are for and not by their digits
(assert-list-eq "a half turn, a quarter and a whole" '(:t :t :t :t :t)
	(list (eql +double_pi (* 4d (atan 1d))) (eql +double_hpi (/ +double_pi 2d)) (eql +double_2pi (* +double_pi 2d))
		(eql +float_pi (n2f +double_pi)) (eql +float_2pi (* +float_hpi 4f))))
(assert-list-eq "a third, its negative, and a second in microseconds" '(1.0d -1.0d :t)
	(list (* +double_1/3 3d) (* +double_-1/3 3d) (= +double_second (n2d +second))))
