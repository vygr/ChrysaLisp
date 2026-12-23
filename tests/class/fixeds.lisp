(report-header "Fixeds Vectors")

(defq v1 (fixeds 1.0 2.0 3.0))
(defq v2 (fixeds 4.0 5.0 6.0))
(defq v3 (fixeds -1.0 -2.0 -3.0))

; Basic Arithmetic
(assert-eq "Fixeds Add" (fixeds 5.0 7.0 9.0) (nums-add v1 v2))
(assert-eq "Fixeds Sub" (fixeds -3.0 -3.0 -3.0) (nums-sub v1 v2))
(assert-eq "Fixeds Mul" (fixeds 4.0 10.0 18.0) (nums-mul v1 v2))
(assert-eq "Fixeds Div" (fixeds 0.25 0.4 0.5) (nums-div v1 v2))
(assert-eq "Fixeds Mod" (fixeds 1.0 2.0 3.0) (nums-mod v1 v2))

; Vector Operations
(assert-eq "Fixeds Dot" 32.0 (nums-dot v1 v2))
(assert-eq "Fixeds Scale" (fixeds 2.0 4.0 6.0) (nums-scale v1 2.0))
(assert-eq "Fixeds Abs" (fixeds 1.0 2.0 3.0) (nums-abs v3))
(assert-eq "Fixeds Sum" 6.0 (nums-sum v1))
(assert-eq "Fixeds Max" (fixeds 4.0 5.0 6.0) (nums-max v1 v2))
(assert-eq "Fixeds Min" (fixeds 1.0 2.0 3.0) (nums-min v1 v2))

; Unary Operations
(defq v_fp (fixeds 1.5 -2.5 3.75))
(assert-eq "Fixeds Floor" (fixeds 1.0 -3.0 3.0) (fixeds-floor v_fp))
(assert-eq "Fixeds Ceil" (fixeds 2.0 -2.0 4.0) (fixeds-ceil v_fp))
(assert-eq "Fixeds Frac" (fixeds 0.5 0.5 0.75) (fixeds-frac v_fp))

; Trig (Scalar)
(assert-eq "Fixed Sin 0" 0.0 (sin 0.0))
(assert-eq "Fixed Pow" 8.0 (pow 2.0 3.0))
(assert-eq "Fixed Pow root" 2.0 (pow 4.0 0.5))
(assert-eq "Fixed Pow less than 0" 0.5 (pow 2.0 -1.0))
(assert-eq "Fixed Cos 0" 1.0 (cos 0.0))
; pi/2 is approx 1.570796. +fp_hpi is 1.570796.
(assert-eq "Fixed Sin PI/2" 1.0 (sin 1.570796))
(assert-eq "Fixed Cos PI/2" 0.0 (cos 1.570796))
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
(defq fx_v (/ 1.0 3.0))
(times 6 (setq fx_v (str-to-num (str fx_v))))
(assert-true "printed and read six times, no drift" (= fx_v (/ 1.0 3.0)))
