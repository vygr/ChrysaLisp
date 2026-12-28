(import "lib/task/child.inc")
(import "./app.inc")

(defun main ()
	(node-child +reply_size (lambda (reply)
		(bind '(task_count mem_total mem_avail max_stack &ignore) (kernel-stats))
		(setf-> reply
			(+reply_task_count task_count)
			(+reply_mem_alloc (- mem_total mem_avail))
			(+reply_mem_total mem_total)
			(+reply_max_stack max_stack)))))
