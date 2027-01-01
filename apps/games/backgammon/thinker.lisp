;a child of ./think.inc: how the men are after what may be done, and is it to be looked into further, and what that
;is worth to who did it
(import "./think.inc")

(defq net (mind-net))

(defun work (msg mbox)
	(bind '(key ours theirs further) (job-tree-of msg))
	(job-tree-answer msg (list key (neg (men-look net theirs ours further)))))

(defun main ()
	(job-child (const (* 5 +second)) (const work)))
