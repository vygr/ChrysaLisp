;a child of ./train.lisp's farm. A job is a tree, (key :learn mind rate later seed games), so many games
;played and learnt from, a mind (units params), or (key :measure mind other seed games), other who it plays, or
;:nil for the plain player. Its answer is a tree, (key params loss throws) or (key points wins)
(import "lib/task/jobs.inc")
(import "lib/collections/tree.inc")
(import "./train.inc")

(defun work (msg mbox)
	(task-band :background)
	(bind '(key what mind &rest more) (tree-load (string-stream (slice msg +job_size -1))))
	(defq model (game-model (first mind)) params (second mind) out (string-stream (cat "")))
	(tree-save out (cond
		((eql what :learn)
			(bind '(rate later seed games) more)
			(defq loss 0f throws 0)
			(each! (lambda ()
					(task-slice)
					(bind '(learnt off many) (game-learnt model params rate later (+ seed (!))))
					(setq params learnt loss (+ loss off) throws (+ throws many)))
				'() 0 games)
			(list key params (/ loss (n2f games)) throws))
		(:t (bind '(other seed games) more)
			(cat (list key) (game-measure (game-net mind) (if other (game-net other)) seed games)))))
	(mail-send (getf msg +job_reply) (cat (setf-> (str-alloc +job_reply_size) (+job_reply_key (getf msg +job_key))) (str out))))

(defun main ()
	(job-child (const (* 30 +second)) (const work)))
