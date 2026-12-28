(report-header "The kernel's lists: a header is a head and a tail node, one over the other")
(import "sys/list/struct.inc")

;the head node is the header from its start, its next the first of the list,
;its last tail, always 0. The tail node is from the tail on, its next that
;0, its last tailpred. So neither end of a walk or a remove is a case
(assert-list-eq "as a node at the head has them" (list +ln_node_succ +ln_node_pred) (list +lh_list_head +lh_list_tail))
(assert-list-eq "and one at the tail" (list +ln_node_succ +ln_node_pred)
	(map (# (- %0 +lh_list_tail)) (list +lh_list_tail +lh_list_tailpred)))
(assert-eq "no more than the two over each other" (+ +ln_node_size +ptr_size) +lh_list_size)
(assert-eq "a node of a list one way is a next" +ln_node_succ +ln_fnode_next)
