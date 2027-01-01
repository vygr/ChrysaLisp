;a child of ./think.inc: how the men are after what may be done, and is it to be looked into further, and what that
;is worth to who did it
(import "./think.inc")

(defq net (mind-net))

(defun work (msg mbox)
	(bind '(key ours theirs further) (tree-load (string-stream (slice msg +job_size -1))))
	(defq out (string-stream (cat "")))
	(tree-save out (list key (neg (men-look net theirs ours further))))
	(mail-send (getf msg +job_reply) (cat (setf-> (str-alloc +job_reply_size) (+job_reply_key (getf msg +job_key))) (str out))))

(defun main ()
	(job-child (const (* 5 +second)) (const work)))
