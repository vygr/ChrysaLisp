(report-header "Reader: a minus sign, as a symbol, the start of one, and of a number")

(defun rm-read (text)
	;the first form the reader gives for the text
	(first (read (string-stream text) (ascii-code " "))))

(assert-list-eq "a minus alone, two, and one in a longer symbol: those that are not the symbol" '()
	(filter (# (nql (rm-read %0) (sym %0))) '("-" "--" "-+-")))
(assert-list-eq "a minus in a form, by a space, a bracket of either kind, and another"
	'("(- ax 24)" "(-)" "(- (a) b)" "(-- i)" "(a -)")
	(map (# (str (rm-read %0))) '("(- ax 24)" "(-)" "(-(a) b)" "(-- i)" "(a -)")))
(assert-eq "a negative number" -12 (rm-read "-12"))
(assert-eq "a negative fixed point number" -0.5 (rm-read "-0.5"))
