;assures class/double
(report-header "Doubles (Floating Point)")

(import "lib/consts/numbers.inc")
(defq +td_16_0 16.0d)

;three quarters
(defq +three_quarters 0.75d)

; Scalar Arithmetic
(assert-eq "Double Add" +double_3 (+ +double_1 +double_2))
(assert-eq "Double Sub" +double_-1 (- +double_1 +double_2))
(assert-eq "Double Mul" +double_6 (* +double_2 +double_3))
(assert-eq "Double Div" +double_1/2 (/ +double_1 +double_2))
; 5.3 % 2.5 = 0.3
(assert-eq "Double Mod" 0.25d (% 5.25d 2.5d))

; Scalar Min/Max
(assert-eq "Double Min" +double_3 (min +double_3 +double_5))
(assert-eq "Double Max" +double_5 (max +double_3 +double_5))

; Unary Operations
(assert-eq "Double Recip" +double_2 (recip +double_1/2))
(assert-eq "Double Abs"   3.5d (abs -3.5d))
(assert-eq "Double Neg"   +double_-4 (neg +double_4))
(assert-eq "Double Floor" +double_3 (floor 3.7d))
(assert-eq "Double Ceil"  +double_4 (ceil 3.7d))
(assert-eq "Double Frac"  0.75d (frac 3.75d))
(assert-eq "Double Sign"  +double_1 (sign +double_5))
(assert-eq "Double Sqrt"  +double_3 (sqrt +double_9))
(assert-eq "Double Pow"   +double_8 (pow +double_2 +double_3))
(assert-eq "Double Pow root" +double_2 (pow +double_4 +double_1/2))
(assert-eq "Double Pow less than 0" +double_1/2 (pow +double_2 +double_-1))
(assert-eq "Double Pow of 0" +double_0 (pow +double_0 +double_2))
(assert-error "Double Pow of another type" (pow +double_2 3) {(pow num power) wrong_types})

; Exp and Log, each within a bit or so of the nearest double
(defq e_near (lambda (a b) (<= (abs (- a b)) (* (abs b) 4e-16))))
(assert-eq "Double Exp 0" +double_1 (exp +double_0))
(assert-true "Double Exp 1" (e_near (exp +double_1) 2.718281828459045d))
(assert-true "Double Exp -10" (e_near (exp +double_-10) 4.5399929762484854e-05))
(assert-true "Double Exp 700" (e_near (log (exp 700.0d)) 700.0d))
(assert-true "Double Exp above range" (> (exp 710.0d) 1e308))
(assert-eq "Double Exp below range" +double_0 (exp -750.0d))
(assert-eq "Double Log 1" +double_0 (log +double_1))
(assert-true "Double Log 10" (e_near (log +double_10) 2.302585092994046d))
(assert-true "Double Log 1e-300" (e_near (log 1e-300) -690.7755278982137d))
(assert-true "Double Log subnormal" (e_near (log 5e-324) -744.4400719213812d))
(assert-true "Double Log 0" (< (log +double_0) -1e308))
(assert-error "Double Exp of another type" (exp 3) {(exp double) wrong_types})

;the compares are the CPU's, as IEEE has them: -0.0 is = 0.0, though eql
;is of the bits and tells them apart, and a NaN is not =, <, <=, > nor >=
;anything, itself too, only /=
(defq dc_inf (exp 1000d) dc_nan (- dc_inf dc_inf) dc_z +double_0 dc_mz (neg dc_z) dc_one +double_1)
(assert-true "Double -0.0 = 0.0, and is not eql" (and (= dc_mz dc_z) (not (/= dc_mz dc_z)) (nql dc_mz dc_z)
	(<= dc_mz dc_z) (>= dc_mz dc_z) (not (< dc_mz dc_z)) (not (> dc_mz dc_z))))
(assert-list-eq "Double NaN = itself, /= itself, eql itself" '(:nil :t :t) (list (= dc_nan dc_nan) (/= dc_nan dc_nan) (eql dc_nan dc_nan)))
;no compare with it is true, so the first given is kept
(assert-list-eq "Double min and max of a NaN" (list dc_nan dc_z dc_nan dc_z)
	(list (min dc_nan dc_z) (min dc_z dc_nan) (max dc_nan dc_z) (max dc_z dc_nan)))
(assert-true "Double NaN no order with 0"
	(nor (< dc_nan dc_z) (<= dc_nan dc_z) (> dc_nan dc_z) (>= dc_nan dc_z)
	(< dc_z dc_nan) (<= dc_z dc_nan) (> dc_z dc_nan) (>= dc_z dc_nan)))
(assert-true "Double NaN in a chain" (not (< dc_z dc_nan dc_one)))
(assert-true "Double = chain" (and (= dc_one dc_one dc_one) (not (= dc_one dc_one dc_z))))
(assert-true "Double /= no two equal" (and (/= dc_z dc_one dc_inf) (not (/= dc_z dc_one dc_mz))))

;tanh, within two of its last bits of the true one, d_tanh: of each way it
;is worked out, the series below 0.55 and by exp above, 1 from 22 on, and
;odd
(defq t_near (lambda (a b) (<= (abs (- a b)) (* (abs b) 5e-16))))
(assert-eq "Double Tanh 0" +double_0 (tanh +double_0))
(assert-true "Double Tanh small" (t_near (tanh 1e-8) 1e-8))
(assert-true "Double Tanh 0.25" (t_near (tanh 0.25d) 0.24491866240370913d))
(assert-true "Double Tanh 3" (t_near (tanh +double_3) 0.9950547536867305d))
(assert-eq "Double Tanh 30" +double_1 (tanh 30.0d))
(assert-true "Double Tanh -0.75" (t_near (tanh -0.75d) -0.6351489523872873d))
;the inverse turns, within two of the last bits of the true ones: atan,
;and of it atan2 in each quarter and on the axes, asin and acos; past 1
;not a number, and of a fixed an error
(assert-eq "Double Atan 0" +double_0 (atan +double_0))
(assert-eq "Double Atan 1" (/ +double_pi +double_4) (atan +double_1))
(assert-true "Double Atan 0.5" (t_near (atan 0.5d) 0.46364760900080615d))
(assert-true "Double Atan -3" (t_near (atan +double_-3) -1.2490457723982544d))
(assert-eq "Double Atan2 1 0" (/ +double_pi +double_2) (atan2 +double_1 +double_0))
(assert-eq "Double Atan2 -1 0" (neg (/ +double_pi +double_2)) (atan2 +double_-1 +double_0))
(assert-eq "Double Atan2 0 -1" +double_pi (atan2 +double_0 +double_-1))
(assert-eq "Double Atan2 0 0" +double_0 (atan2 +double_0 +double_0))
(assert-true "Double Atan2 1 -1" (t_near (atan2 +double_1 +double_-1) 2.356194490192345d))
(assert-true "Double Atan2 -1 -1" (t_near (atan2 +double_-1 +double_-1) -2.356194490192345d))
(assert-true "Double Atan2 -0.5 2" (t_near (atan2 -0.5d +double_2) -0.24497866312686414d))
(assert-eq "Double Asin 1" (/ +double_pi +double_2) (asin +double_1))
(assert-true "Double Asin 0.5" (t_near (asin 0.5d) 0.5235987755982988d))
(assert-eq "Double Acos 1" +double_0 (acos +double_1))
(assert-eq "Double Acos -1" +double_pi (acos +double_-1))
(assert-true "Double Acos -0.75" (t_near (acos -0.75d) 2.4188584057763776d))
(assert-true "Double Asin 2, not a number" (defq t_nan (asin +double_2) t_nan (/= t_nan t_nan)))
(assert-error "Double Atan of another type" (atan 3) {(atan double) wrong_types})
(assert-error "Double Atan2 of two types" (atan2 +double_1 +float_1) {(atan2 y x) wrong_types})

; random, a double from 0 to it, not only whole numbers
(defq dr_got (map! (lambda () (random +double_1)) '() 0 200))
(assert-true "random of a double is below it" (every (# (and (>= %0 +double_0) (< %0 +double_1))) dr_got))
(assert-true "spread over it" (and (some (# (< %0 +double_1/4)) dr_got) (some (# (> %0 +three_quarters)) dr_got)))

; str-to-double, the nearest double, by its bits
(defq s2r_bits (lambda (s) (get-long (set-double (str-alloc 8) 0 (str-to-double s)) 0)))
(each (lambda ((s want)) (assert-eq (cat "Double from " s) want (s2r_bits s)))
	'(("0.1" 0x3FB999999999999A) ("2.718281828459045" 0x4005BF0A8B145769)
	("1e308" 0x7FE1CCF385EBC8A0)
	("1.7976931348623157e308" 0x7FEFFFFFFFFFFFFF) ("2.2250738585072011e-308" 0x000FFFFFFFFFFFFF)
	("5e-324" 0x1) ("2.4703282292062327e-324" 0x0) ("2.4703282292062328e-324" 0x1)
	("9007199254740993" 0x4340000000000000) ("1e23" 0x44B52D02C7E14AF6)
	("3.141592653589793238462643383279" 0x400921FB54442D18) ("-0.5" 0xBFE0000000000000)
	("1e400" 0x7FF0000000000000) ("1e-400" 0x0)))

; Trig (Scalar)
(assert-eq "Double Sin 0" 0.0 (n2q (sin +double_0)))
(assert-eq "Double Cos 0" 1.0 (n2q (cos +double_0)))
; pi/2 itself, a double: a fixed 1.57079632679 is 1.5707855, its sine short of 1
(assert-eq "Double Sin PI/2" 1.0 (n2q (sin (/ +double_pi +double_2))))

; Quantization is round(v / tol) * tol
(assert-eq "Double Quant 2" +double_3 (quant 2.9d +double_1/2))

(report-header "Doubles Vectors")

(defq rv_fp (doubles 1.5d -2.5d 3.75d))
(assert-eq "Doubles Floor" (doubles +double_1 +double_-3 +double_3) (fixeds-floor rv_fp))
(assert-eq "Doubles Ceil"  (doubles +double_2 +double_-2 +double_4) (fixeds-ceil rv_fp))
(assert-eq "Doubles Frac"  (doubles +double_1/2 +double_1/2 0.75d) (fixeds-frac rv_fp))

(defq rv_q (doubles 1.2d 0.8d 2.1d -0.6d))
(assert-eq "Doubles Quant" (doubles +double_1 +double_1 +double_2 +double_-1/2) (doubles-quant rv_q +double_1/2))
