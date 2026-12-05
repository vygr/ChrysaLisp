;a child of train.lisp's farm: a network's brain tried in a race, train.inc,
;and its score sent back. A job is a tree, (key seed sign sigma laps
;description kind params): the network made of its description, kind and
;params, moved by the noise of seed and sigma, plus with sign 1, minus with
;-1, as it is with 0, (es-trial); raced from the back of a field on the
;circuit of seed, (trial-race), so many laps, :nil params the rule in its
;seat. Its answer, (key score time touches place) as text, the score and the
;time in milliseconds. It keeps the circuits it
;has made, and goes when told to, or when it has had nothing to do a while
(import "lib/task/jobs.inc")
(import "lib/nn/es.inc")
(import "./train.inc")

(defq +child_milli (n2d 1000))

(defun main ()
	(job-child 30000000 (lambda (msg mbox)
			(bind '(key seed sign sigma laps description kind params)
				(tree-load (string-stream (slice msg +job_size -1))))
			(defq brain :nil)
			(when params
				(defq model (nn-model description kind))
				(if (/= sign 0) (setq params (es-trial params seed sigma sign)))
				(setq brain (race-brain model params)))
			(bind '(score time touches place) (trial-race seed brain laps))
			(mail-send (getf msg +job_reply)
				(cat (setf-> (str-alloc +job_reply_size) (+job_reply_key (getf msg +job_key)))
					(str (list key (n2i (* score +child_milli)) (n2i (* time +child_milli)) touches place)))))))
