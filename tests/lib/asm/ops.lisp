(report-header "VP ops: each the once, its number is its place, and each compare with its other")
(import "lib/asm/ops.inc")

(defq vo_names (map (const str) +vp_emit_ops))
(assert-eq "none is there twice" (length vo_names) (length (unique (sort (cat vo_names)))))
(defun vo-has? (fmt tails) (every (# (find (sym (cat (first fmt) %0 (second fmt))) +vp_emit_ops)) tails))
;six compares of a constant and of two registers, of singles and of doubles
(assert-true "all six compares of each kind" (every (# (vo-has? (list "b" (cat "-" %0)) '("eq" "ne" "lt" "gt" "le" "ge"))) '("cr" "rr" "ff" "dd")))
(assert-true "a load and a store of each width, by an offset and by a register"
	(and (vo-has? '("load-rcr" "") '("" "-b" "-s" "-i" "-ub" "-us" "-ui")) (vo-has? '("load-rrr" "") '("" "-b" "-s" "-i" "-ub" "-us" "-ui"))
		(vo-has? '("store-rrc" "") '("" "-b" "-s" "-i")) (vo-has? '("store-rrr" "") '("" "-b" "-s" "-i"))))
(assert-true "what a double has a single has" (every (# (and (vo-has? (list %0 "-dd") '("")) (vo-has? (list %0 "-ff") '("")))) '("add" "sub" "mul" "div" "min" "max" "sqrt" "abs" "neg")))
