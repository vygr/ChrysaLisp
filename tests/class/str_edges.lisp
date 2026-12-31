(report-header "String Edges: empty strings, conversions, trimming, splitting")

; --- str and sym ---
(test-cases
	(str) ""
	(str -5) "-5"
	(str :nil) ":nil"
	(str "a" 1 :b (list 1 "x")) {a1:b(1 "x")}
	(str -0.25) "-0.25000"
	(eql (sym "abc") 'abc) :t
	(length :nil) 4)
(assert-true "gensym gives a sym" (sym? (gensym)))

; --- char and code ---
(test-cases
	(char 0x4142 2) "BA"
	(code "AB") 65
	(code "AB" 2) 16961
	(code "ABC" 1 1) 66
	;not a letter, left alone
	(ascii-upper 33) 33)

; --- hex, two digits per byte ---
(test-cases
	(hex-encode "ABC") "414243"
	(hex-decode "414243") "ABC"
	(hex-encode "") ""
	(hex-decode "") "")

; --- cmp, 0 when equal, else the sign gives the order ---
(test-cases
	(cmp "a" "a") 0
	(sign (cmp "a" "b")) -1		(sign (cmp "b" "a")) 1
	(sign (cmp "" "a")) -1
	(sign (cmp "ab" "a")) 1		(sign (cmp "A" "a")) -1)

; --- split, runs of separators give no empty strings ---
(test-cases
	(split "" ",") '()
	(split ",,," ",") '()
	(split "abc" ",") '("abc")
	(split ",a,,b," ",") '("a" "b")
	(split "abc" "") '("abc")
	;more than one separator must be a sorted char class
	(split "a b,c" (char-class " ,")) '("a" "b" "c"))

; --- trim ---
(test-cases
	(trim "  a b  ") "a b"
	(trim "") ""
	(trim "   ") ""
	(trim "xxaxx" "x") "a"
	(trim-start "   ") ""
	(trim-end "   ") "")

; --- starts-with and ends-with, (starts-with prefix str) ---
(test-cases
	(starts-with "" "abc") :t
	(starts-with "abcd" "abc") :nil
	(ends-with "" "abc") :t
	(ends-with "abcd" "abc") :nil)

; --- searching, (found? text substr) ---
(test-cases
	(found? "" "a") :nil
	(substr "abcd" "abc") '(((0 3)))
	(replace-str "aXbXc" "X" "--") "a--b--c"
	(replace-str "abc" "z" "--") "abc"
	(replace-str "aaa" "a" "") "")

; --- padding and case ---
(test-cases
	(pad "a" 3) "  a"
	(pad "abc" 2) "abc"
	(pad 5 3 "0") "005"
	(rpad "a" 3) "a  "
	(rpad "abcd" 2) "abcd"
	(to-upper "aBc1") "ABC1"
	(to-lower "aBc1") "abc1")

;eight at a time and what is left over, of every length to two of those: the
;letters alone, not what is next to them, nor those with a top bit more
(defq se_mix (cat "@AMZ[`amz{" (char 193) (char 225) "Zz@A" (char 218)) se_up (cat "@AMZ[`AMZ{" (char 193) (char 225) "ZZ@A" (char 218))
	se_down (cat "@amz[`amz{" (char 193) (char 225) "zz@a" (char 218)))
(assert-list-eq "case, every length" '()
	(filter (# (or (nql (to-upper (slice se_mix 0 %0)) (slice se_up 0 %0)) (nql (to-lower (slice se_mix 0 %0)) (slice se_down 0 %0))))
		(map! (const !) '() 0 18)))

; --- tabs, (expand str tab_width idx) and (compress str tab_width idx), idx is the column the string starts at ---
(test-cases
	(expand "\tb" 4 0) "    b"
	(expand "\t b" 4 1) "    b"
	(compress "    a" 4 0) "\ta"
	(compress "   b" 4 1) "\tb"
	(compress " d" 4 3) " d"
	(compress "e" 4 4) "e"
	(compress "x   a" 4 0) "x\ta")

; --- char class scanning ---
(test-cases
	(bskip "ab" "" 0) 0
	(bfind "a" "") :nil)
