(report-header "Reader: symbols, where one ends, and that there is one of each")
(import "./read_slow.inc")

(defun sy-read (text)
	(first (read (string-stream text))))

(assert-true "it is a symbol" (sym? (sy-read "abc")))
(assert-eq "the one there is of that name, however it is come by" (weak-ref (sym "sy_one")) (weak-ref (sy-read "sy_one")))
(assert-eq "a character at a time too" (weak-ref (sym "sy_one")) (weak-ref (first (read (rs-stream "sy_one ")))))

;it ends at a space, of any kind, and at a bracket, and at nothing else
(assert-list-eq "what ends one" '(a b c d () e) (rs-forms (string-stream "a b\tc\nd()e")))
(assert-list-eq "and as it is read a character at a time" '(a b c d () e) (rs-forms (rs-stream "a b\tc\nd()e")))
(each (# (assert-eq (cat "one symbol: " %0) %0 (str (sy-read %0))))
	'("a'b" "a,b" "a;b" "a{b}" "+1" "*a*" "./b" "&rest" ":k" "a1.5"))
(assert-eq "a character of more than one byte" 4 (length (sy-read "a\xe2\x82\xac")))

(defq sy_long (pad "" 3000 "xyz"))
(assert-eq "a long one, whole" sy_long (str (sy-read (cat sy_long " "))))
(assert-eq "and a character at a time" sy_long (str (first (read (rs-stream sy_long)))))
