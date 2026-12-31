(report-header "String Utilities")
(import "lib/consts/numbers.inc")

; Trimming
(assert-eq "trim-start" "abc  " (trim-start "  abc  "))
(assert-eq "trim-end"   "  abc" (trim-end "  abc  "))

; --- Reflow ---
(defq words (list "The" "quick" "brown" "fox" "jumps" "over" "the" "lazy" "dog"))
(defq lines (reflow words 15))
(assert-list-eq "reflow" '("The quick" "brown fox" "jumps over the" "lazy dog") lines)

; --- Math Utils ---
(test-cases
	(align 0 8) 0		(align 1 8) 8
	(align 8 8) 8		(align 9 8) 16
	(align 5 1) 5)

; --- Hex / UTF8 ---
(assert-list-eq "a byte, a short, an int, one below 0, and a long to hex" '("0A" "00FF" "000000FF" "FFFFFFFF" "123456789ABCDEF0")
	(list (byte-to-hex-str 10) (short-to-hex-str 255) (int-to-hex-str 255) (int-to-hex-str -1) (long-to-hex-str 0x123456789ABCDEF0)))
(assert-list-eq "num-to-utf8 of 1, 2, 3 and 4 bytes" '("41" "C2A3" "E282AC" "F09F9880")
	(map (# (hex-encode (num-to-utf8 %0))) '(0x41 0xa3 0x20ac 0x1f600)))

; --- ASCII Utils ---
(assert-list-eq "ascii-code, ascii-upper and ascii-lower" '(65 65 97) (list (ascii-code "A") (ascii-upper 97) (ascii-lower 65)))

; --- Time Utils ---
(assert-eq "time-in-seconds" "1.234567" (time-in-seconds 1234567))
(assert-list-eq "tenths" '("0.0" "0.7" "41.2" "50.0" "-0.5" "-12.3") (map (const tenths) '(0 7 412 500 -5 -123)))
(assert-list-eq "tenths, short" '("0" "0.7" "50" "-3") (map (# (tenths %0 :t)) '(0 7 500 -30)))
(assert-true "time-add gives what its body gives"
	(starts-with "42\n" (test-output "(print (time-add {su_x} 42)) (time-report)")))
(defq su_report (test-output "(time-add {su_y} 1) (time-add {su_y} 2) (time-report)"))
(assert-true "time-report says the heading, its total, how many times and the longest"
	(and (starts-with "su_y 0." su_report) (found? su_report " 2x longest 0.")))

; --- String root parsing utilities ---
(assert-eq "str-to-double zero" +double_0 (str-to-double "0"))
(assert-eq "str-to-double upper E" (const (n2d 150)) (str-to-double "1.5E2"))
(assert-eq "str-to-double exp plus" (const (n2d 12300)) (str-to-double "1.23e+04"))
(assert-eq "str-to-double mantissa plus" (str-to-double "42.5") (str-to-double "+42.5"))

; --- double-to-str Tests ---
(assert-eq "double-to-str zero" "0.0" (double-to-str +double_0))
(assert-eq "double-to-str int" "42.0" (double-to-str (const (n2d 42))))
(assert-eq "double-to-str neg dec" "-123.456" (double-to-str (str-to-double "-123.456")))
(assert-eq "double-to-str small sci" "9.97231e-09" (double-to-str (str-to-double "9.97231e-09")))
(assert-eq "double-to-str large sci" "1.5e+14" (double-to-str (str-to-double "1.5e+14")))
(assert-eq "double-to-str precision" "1.2346" (double-to-str (str-to-double "1.23456789") 4))
(assert-eq "double-to-str non-double arg" "100.0" (double-to-str 100))

(defq cs "ABC\x00DEF")
(assert-eq "get-cstr" "ABC" (get-cstr cs 0))

;a time as a player shows it, and as a clock of the day does
(assert-list-eq "time-as-clock, m:ss and h:mm:ss" '("0:00" "1:05" "61:01" "1:01:01" "0:00:09")
	(list (time-as-clock 0) (time-as-clock 65) (time-as-clock 3661) (time-as-clock 3661 :t) (time-as-clock 9 :t)))
(assert-list-eq "time-as-clock, padded, and of the minutes of a day" '("09:05:30" "23:59:59" "09:05" "9:05" "00:00")
	(list (time-as-clock (+ (* 9 3600) (* 5 60) 30) :t :t) (time-as-clock 86399 :t :t)
		(time-as-clock (+ (* 9 60) 5) :nil :t) (time-as-clock (+ (* 9 60) 5)) (time-as-clock 0 :nil :t)))

;rounded up into one more figure, before the point and before the e
(assert-list-eq "double-to-str, all nines" '("1000.0" "1.0e+21")
	(list (double-to-str (str-to-double "999.9996") 3) (double-to-str (str-to-double "9.99999999999999e20") 3)))
