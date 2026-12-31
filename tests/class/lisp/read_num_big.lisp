(report-header "Reader: a number with a point that is too big for a fixed")

;a fixed has 47 bits before its point. A number with a point that needs
;more can not be right, but it must be a number, and reading it must not
;stop the node, which on x86_64 it did
(defun rb-read (text)
	(first (read (string-stream text))))

(assert-list-eq "texts read that gave no number" '() (filter (# (not (num? (rb-read %0))))
	'("1791408183000000.0" "99999999999999999.5" "140737488355328.0" "9223372036854775807.0"
		"-1791408183000000.0" "18446744073709551615.25")))
(assert-list-eq "and by str-to-num" '() (filter (# (not (num? (str-to-num %0))))
	'("1791408183000000.0" "-99999999999999999.5" "18446744073709551615.25")))
;what does fit is as it was
(assert-true "a big one that does fit" (starts-with "1000000000000.5" (str (rb-read "1000000000000.5"))))
(assert-eq "a whole number is not a fixed" 1791408183000000 (rb-read "1791408183000000"))
