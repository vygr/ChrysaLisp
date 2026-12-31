(report-header "Motion: a chart's range")

(import "lib/motion/chart.inc")

(defq ct_lines '((:a 0 ((1 5) (2 -3) (3 9))) (:b 0 ((3 4)) :t)))
(test-cases
	(chart-range (list)) :nil
	(chart-range '((:a 0 ()))) :nil
	(chart-range '((:a 0 ((7 0))))) '(0 0)
	(chart-range ct_lines) '(-3 9)
	;from its first step on, that one in it, and past the last nothing
	(chart-range ct_lines 3) '(4 9)
	(chart-range ct_lines 4) :nil)
