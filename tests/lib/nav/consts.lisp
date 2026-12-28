(report-header "Floods: what is not known yet is under all that is, and a node's row holds all it is said to")
(import "lib/nav/consts.inc")

;of each way on what it adds, what the last adds, two uses wasted, one spare
(assert-eq "a row: the ways, the last, the two wasted and one spare" +flood_row (+ +flood_ways 1 2 1))
(assert-eq "the ways of a node are a power of two, they are shifted and masked by" 0 (logand +flood_ways (dec +flood_ways)))
;what is under half of the first is not known, lib/nav/lisp.vp, which any
;use taken from it, up to a million million, is
(assert-true "two marks, neither the other nor any sum" (and (/= +flood_ask +flood_each)
	(every (# (< %0 (+ %0 1000000000000) (/ +flood_ask 2) 0)) (list +flood_ask +flood_each))))
