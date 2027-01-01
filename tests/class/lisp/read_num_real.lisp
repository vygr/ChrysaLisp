(report-header "Lisp: numbers that say their kind, written and read")

;assures sys/str/class

;a letter says what kind, and if there is none an exponent is a double, a point a fixed, and the rest a num
(assert-list-eq "the kind of each" '(:num :num :num :fixed :fixed :fixed :fixed :double :double :double :double :double :float :float :float)
	(map (# (last (type-of %0))) (list 1 0x1d 0x1f 1.5 1q 1.5q 15e-1q 1d 1.5d 1e9 1.5e-3 -2E+3d 1f 1.5f -1e-3f)))
(assert-list-eq "written or worked out it is the one number" '(:t :t :t :t :t :t)
	(list (eql 1d (- 3d 2d)) (eql -1.5f (/ -3f 2f)) (eql 1q 1.0) (eql 0.1d (/ 1d 10d)) (eql 1e9 (* 100000d 10000d)) (eql -0.0d (neg 0d))))
(assert-list-eq "the sign of an exponent is of the number, and no other is" '(3 2 2)
	(list (length '(1e-3 1.5 -3)) (length '(1 -3)) (length '(0x1e -3))))

;the nearest there is, a tie the even one, worked out elsewhere by whole fractions
(defq nr_double (str-alloc 8) nr_bits (# (get-long (set-double nr_double 0 %0) 0)))
(assert-list-eq "the nearest double" '(4607182418800017408 -4719553642628780659 4591870180066957722 4950912855330343670 4845873199050653696 4845873199050653697 4845873199050653696 4503599627370495 4503599627370496 1 0 1 9218868437227405311 9218868437227405311 9218868437227405312 9218868437227405312 0 4962933279127225623)
	(map (# (nr_bits (str-to-double %0))) '("1" "-1.25e-7" "0.1" "1e23" "9007199254740993" "9007199254740993.0000000000000000000000000001" "9007199254740992.99999" "2.2250738585072011e-308" "2.2250738585072014e-308" "4.9406564584124654e-324" "2.4703282292062327e-324" "2.4703282292062328e-324" "1.7976931348623157e308" "1.7976931348623158e308" "1.7976931348623159e308" "1e309" "1e-400" "  +6.02214076E+23 mol")))
(assert-list-eq "the nearest float, by one rounding and not by way of a double" '(1065353216 1036831949 1266679808 1266679810 1065353217 1065353218 2139095039 2139095040 2139095040 1 0 1)
	(map (# (get-uint (set-float nr_double 0 (str-to-float %0)) 0)) '("1" "0.1" "16777217" "16777219" "1.00000017881393432617187499" "1.00000017881393432617187501" "3.4028235e38" "3.4028236e38" "1e39" "1.4e-45" "7.0064923216240853e-46" "7.0064923216240854e-46")))

(assert-list-eq "as they are printed" '("1.0d" "0.1d" "-2.5e-7d" "0.001d" "0.0001d" "123456789.125d" "1.0e21d" "0.3333333333333333d" "1e999d" "-1e999f" "0nand" "-0.0d" "5.0e-324d" "16777216.0f" "0.1f" "(1.0d 2.5d)" "(0.1f)")
	(map (const str) (list 1d 0.1d -2.5e-7 0.001d 1e-4 123456789.125d 1e21 (/ 1d 3d) 1e999 -1e999f 0nan -0.0d 4.9e-324 16777216f 0.1f (doubles 1d 2.5d) (floats 0.1f))))

;every one is read back to the bit: each power of 2, whose neighbours are not as far off either side, and others
(defq nr_back? (# (eql (first (read (string-stream (str %0)))) %0)) nr_double_of (# (get-double (set-long nr_double 0 %0) 0)))
(assert-list-eq "doubles not read back as they were" '()
	(filter (# (not (nr_back? %0))) (map! (# (nr_double_of (<< (!) 52))) '() 0 2047)))
(assert-list-eq "others" '()
	(filter (# (not (nr_back? %0))) (map! (# (nr_double_of (logand (* (inc (!)) 0x1e3779b97f4a7c15) 0x7fdfffffffffffff))) '() 0 500)))
(assert-list-eq "floats not read back as they were" '()
	(filter (# (not (nr_back? %0))) (map! (# (get-float (set-int nr_double 0 (logand (* (inc (!)) 0x1e3779b1) 0x7f7fffff)) 0)) '() 0 500)))
