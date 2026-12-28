(report-header "Str streams: one written to as long as it needs be, and what it gives")

(defq sc_a (cat "a" "b") sc_s (string-stream sc_a))
;the str is grown as it is written, whatever the length of a write
(defun sc-made (part total)
	(defq s (string-stream (cat "")) text (apply (const cat) (map! (# (char (+ 33 (% (!) 90)))) '() 0 total)) at 0)
	(while (< at total)
		(write-blk s (slice text at (min total (+ at part))))
		(setq at (+ at part)))
	(eql text (str s)))
(assert-list-eq "written a few at a time, or all at once" '(:t :t :t :t) (map (# (sc-made (first %0) (second %0))) '((1 300) (7 5000) (64 64) (9000 9000))))
(assert-true "a char at a time" (progn (defq sc_c (string-stream (cat ""))) (times 1000 (write-char sc_c 65))
	(eql (str sc_c) (apply (const cat) (map! (lambda () "A") '() 0 1000)))))

;(str) gives what was written up to where it is, and it may be written on
(defq sc_w (string-stream (cat "")))
(write-blk sc_w "one")
(assert-eq "what is written so far" "one" (str sc_w))
(write-blk sc_w " two")
(assert-eq "and after more" "one two" (str sc_w))

(assert-error "of nothing" (string-stream) {(string-stream str) wrong_types})
(assert-error "of two" (string-stream "a" "b") {(string-stream str) wrong_types})
(assert-error "of a num" (string-stream 5) {(string-stream str) wrong_types})
