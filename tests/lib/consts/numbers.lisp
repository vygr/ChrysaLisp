;the double and float constants: each is what its name says
(report-header "Number constants: each what its name says")

(import "lib/consts/numbers.inc")

(defun nc-get (kind name)
	; (nc-get kind name) -> num
	(get (sym (cat "+" kind "_" (str name)))))

(defq nc_bad (list) +nc_tiny (/ +double_1 (n2d 1000000000000000)))
(each! (lambda ()
		(unless (eql (nc-get "double" (!)) (n2d (!))) (push nc_bad (list "double" (!))))
		(unless (eql (nc-get "float" (!)) (n2f (!))) (push nc_bad (list "float" (!))))) '() -10 11)
(assert-list-eq "-10 to 10" '() nc_bad)

;a part and its sign, so many of it 1, to the last bit or so of a double
(each! (lambda ()
		(defq n (n2d (!)) up (nc-get "double" (cat "1/" (str (!)))) down (nc-get "double" (cat "-1/" (str (!)))))
		(unless (< (abs (- (* up n) +double_1)) +nc_tiny) (push nc_bad (list "double 1/" (!))))
		(unless (eql down (neg up)) (push nc_bad (list "double -1/" (!))))
		(unless (eql (nc-get "float" (cat "1/" (str (!)))) (n2f up)) (push nc_bad (list "float 1/" (!))))
		(unless (eql (nc-get "float" (cat "-1/" (str (!)))) (n2f down)) (push nc_bad (list "float -1/" (!)))))
	'() 2 21)
(assert-list-eq "1/2 to 1/20, and under 0" '() nc_bad)

;pi is where a sine is 0 between 3 and 4, a half where a cosine is, and it
;is twice for a turn
(assert-true "double pi" (and (< +double_3 +double_pi +double_4) (< (abs (sin +double_pi)) +nc_tiny)))
(assert-true "double half pi" (and (< +double_1 +double_hpi +double_2) (< (abs (cos +double_hpi)) +nc_tiny)))
(assert-eq "double 2 pi" (+ +double_pi +double_pi) +double_2pi)
(assert-list-eq "the same of a float" (map (const n2f) (list +double_pi +double_hpi +double_2pi))
	(list +float_pi +float_hpi +float_2pi))
