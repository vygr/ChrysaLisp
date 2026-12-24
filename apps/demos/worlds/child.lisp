(import "./asked.inc")

;a child of Worlds' farm, that does what ./asked.inc asks
(defun main ()
	(task-band :background)
	(job-child 10000000 (lambda (msg mbox)
		(mail-send (getf msg +job_reply) (asked-done msg)))))
