;bench_links.lisp's: each message sent back to the mailbox its first bytes name
(defun main ()
	(defq mbox (task-mbox) n (length mbox))
	(while (defq msg (mail-read-timeout mbox 5000000))
		(mail-send (slice msg 0 n) msg)))
