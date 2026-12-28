;read args from parent, who may be gone before it says
(defq mbox (mail-read-timeout (task-mbox) (* 10 +second)) running mbox)

;poll pii stdin
(while running
	(while (cond
			((> (defq c (pii-read-char +fd_stdin)) 0)
				(mail-send mbox (char c))
				:t)
			((= c -1)
				;stdin EOF - send Ctrl-D to trigger clean exit
				(mail-send mbox "\x04")
				(setq running :nil)
				:nil)
			(:t :nil)))
	(when running
		(task-sleep 10000)))
