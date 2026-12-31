(report-header "Fixeds Vectors")

; Unary Operations
(defq v_fp (fixeds 1.5 -2.5 3.75))
(assert-eq "Fixeds Floor" (fixeds 1.0 -3.0 3.0) (fixeds-floor v_fp))
(assert-eq "Fixeds Ceil" (fixeds 2.0 -2.0 4.0) (fixeds-ceil v_fp))
(assert-eq "Fixeds Frac" (fixeds 0.5 0.5 0.75) (fixeds-frac v_fp))

; Trig (Scalar)
(assert-eq "Fixed Pow" 8.0 (pow 2.0 3.0))
(assert-eq "Fixed Pow root" 2.0 (pow 4.0 0.5))
(assert-eq "Fixed Pow less than 0" 0.5 (pow 2.0 -1.0))
;exp, log and tanh are of the real numbers, a double and a float, not of
;fixed point, what drawing works in
(assert-error "Fixed Exp" (exp 1.0) {(exp double) wrong_types})
(assert-error "Fixed Log" (log 2.0) {(log double) wrong_types})
(assert-error "Fixed Tanh" (tanh 0.5) {(tanh double) wrong_types})

;a fixed printed is the nearest five places, and read is the nearest
;fixed, so every fraction comes back to the bit, whole part and sign, and
;one printed and read again and again never drifts: what a .tre, a printed
;message or a config does to it
(defq +fx_step (/ 1.0 65536.0))
(defq fx_bad 0)
(each (lambda (whole)
		(defq v whole)
		(times 65536
			(unless (= (str-to-num (str v)) v) (setq fx_bad (inc fx_bad)))
			(setq v (+ v +fx_step))))
	'(0.0 7.0 -3.0))
(assert-eq "every fraction printed and read back, at three whole parts" 0 fx_bad)
(assert-eq "1/3 printed is the nearest" "0.33333" (str (/ 1.0 3.0)))
(assert-eq "0.1 read is the nearest fixed" 6554 (n2i (* 0.1 65536.0)))
