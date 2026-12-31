(report-header "Memoize Macro")

(defq mem_count 0)
(defun test-memo (x)
	(memoize x (progn (++ mem_count) (* x 2)) 11))

(assert-list-eq "one asked for again is not worked out again, another is" '(20 20 1 40 2)
	(list (test-memo 10) (test-memo 10) mem_count (test-memo 20) mem_count))
