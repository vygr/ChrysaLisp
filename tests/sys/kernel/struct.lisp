(report-header "What the kernel is asked, and what it says: the numbers Lisp and it share")
(import "sys/kernel/struct.inc")

;(kernel-stats) is a list by these
(assert-eq "as many of them as it says" (length (kernel-stats)) (inc +kernel_stat_mem_inuse))
(defq ks_said (kernel-stats))
(assert-true "one task at least, this" (>= (elem-get ks_said +kernel_stat_task_count) 1))
(assert-true "what is free, and what is in use, are of what it has had"
	(<= (max (elem-get ks_said +kernel_stat_mem_avail) (elem-get ks_said +kernel_stat_mem_inuse)) (elem-get ks_said +kernel_stat_mem_total)))
(assert-true "this task has used some stack" (> (elem-get ks_said +kernel_stat_max_stack) 0))

;an open is a message with the path after it, and the answer has all of the
;message first, so who reads only the id of the task still can
(assert-list-eq "what each starts with is the same" (list +kn_msg_size +kn_msg_size)
	(list +kn_msg_open_pathname +kn_msg_reply_node))
(assert-list-eq "every one has what it is for first" '(0 0 0) (list +kn_msg_func +kn_msg_signal_func +kn_msg_ping_func))
(assert-eq "an answer is a message and a node" (+ +kn_msg_size +node_id_size) +kn_msg_reply_size)

;a task that could not be started: the id is 0, and the node says who
(defq ks_mbox (mail-mbox))
(open-task "sys/no/such/task" (task-nodeid) +kn_call_pin 0x1234 ks_mbox)
(defq ks_reply (mail-read ks_mbox))
(assert-list-eq "an answer has the key it was asked with, and the node" (list 0x1234 (hex-encode (task-nodeid)))
	(list (getf ks_reply +kn_msg_key) (hex-encode (getf ks_reply +kn_msg_reply_node))))
(assert-eq "and no task" :nil (task-started? (getf ks_reply +kn_msg_reply_id)))
