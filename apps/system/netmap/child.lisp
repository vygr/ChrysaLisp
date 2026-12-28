(import "lib/net/links.inc")
(import "lib/task/child.inc")
(import "./app.inc")

(defun main ()
	(node-child +reply_size (lambda (reply)
		;this node, its load, and its links. A node whose kernel is older
		;than the count of idle time says no time, and is not shown as at work
		(defq links (net-links) stats (kernel-stats) timed (> (length stats) +kernel_stat_idle_time))
		(apply (const cat) (cat (list (setf-> reply
			(+reply_system (system-id))
			(+reply_task_count (elem-get stats +kernel_stat_task_count))
			(+reply_idle (if timed (elem-get stats +kernel_stat_idle_time) 0))
			(+reply_time (if timed (pii-time) 0))
			(+reply_num_links (length links)))) links)))))
