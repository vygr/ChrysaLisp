;bench_links.lisp's: a node waits for a name to be heard of there, and says when
(defun main ()
	(defq mbox (task-mbox) n (length mbox) msg (mail-read mbox)
		reply (slice msg 0 n) name (slice msg n -1) t0 (pii-time))
	(mail-send reply "r")
	(until (or (nempty? (mail-enquire (cat name ","))) (> (- (pii-time) t0) (const (* 20 +second)))) (task-sleep 1000))
	(mail-send reply (str (pii-time))))
