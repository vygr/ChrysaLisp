(report-header "Network Monitor: what the child on a node answers")
(import "apps/system/netmon/app.inc")

(defq nh_mbox (mail-mbox) nh_child (open-child "apps/system/netmon/child.lisp" +kn_call_pin))
(mail-send nh_child nh_mbox)
(defq nh_said (mail-read nh_mbox) nh_total (getf nh_said +reply_mem_total) nh_held (getf nh_said +reply_mem_used))
(assert-list-eq "as long as what it says is, and which node it is of" (list +reply_size (hex-encode (task-nodeid))) (list (length nh_said) (hex-encode (getf nh_said +node_told_node))))
;this test's task and the child's, at the least
(assert-true "how many tasks it has, the memory held is of what the node has had, some and not more, and a stack that has been used"
	(and (>= (getf nh_said +reply_task_count) 2) (< 0 nh_held (inc nh_total)) (> (getf nh_said +reply_max_stack) 0)))
(mail-send nh_child nh_mbox)
(assert-eq "asked again it answers again" +reply_size (length (mail-read nh_mbox)))
(mail-send nh_child "")
