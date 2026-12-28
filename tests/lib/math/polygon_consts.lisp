(report-header "Polygon constants: a band's op, its rules and its flags share one number, and none is on another")
(import "lib/math/polygon_consts.inc")

(defq pc_ops (list +poly_op_union +poly_op_intersect +poly_op_difference +poly_op_xor)
	pc_flags (list +poly_mode_a +poly_mode_b +poly_by_middle +poly_goes_on))
(assert-list-eq "each op is got back by the mask from a number with every flag" pc_ops
	(map (# (logand (+ %0 (reduce (const +) pc_flags)) +poly_op_mask)) pc_ops))
(assert-true "a flag is one bit" (every (# (= (logand %0 (dec %0)) 0)) pc_flags))
(assert-eq "and no two are the one, nor in the mask" (+ +poly_op_mask (reduce (const +) pc_flags))
	(reduce (const logior) pc_flags +poly_op_mask))
;an op past the mask, a fifth say, would be on a rule's bit
(assert-eq "every op is in the mask" +poly_op_mask (reduce (const max) pc_ops))
