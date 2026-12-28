;assures lib/math/mean
(report-header "Math: a running mean")

(import "lib/math/mean.inc")

(defq mn (Mean 3))
(assert-list-eq "of what there is, then of the last three" '(10 15 20 30 40 13)
	(map (# (. mn :next %0)) '(10 20 30 40 50 -50)))
