;a child of ./train.lisp's farm: so many drills, ./nerve.inc, of the levels
;of a stack, played, and learnt from or not. A job is a tree, (key what
;description params spreads seed count rate stack): what is :learn, :measure,
;the network as it is, or :bare, none; the drills of the seed; and the name
;of the stack. Its answer is a tree, (key (done lost slow secs earned)
;params spreads loss acts), params and spreads as it has learnt them, :nil
;if it did not. It keeps the stacks it has made, and as it learns it plays
;in those, with one more, the job's, only now and then, as a stack takes
;longer to make than its drills to play
(import "lib/task/jobs.inc")
(import "lib/collections/tree.inc")
(import "./make.inc")
(import "./nerve.inc")

(defq *child_stacks* (Fmap 31) *child_learnt* (list) *child_jobs* 0 +child_fresh 8
	;how often one that was not won is to be won, one time after another, to
	;be hard no more
	+child_wins 3)

(defun child-boards (stack grade)
	; (child-boards stack grade) -> (board ...)
	(defq key (cat stack " " (str grade)))
	(unless (defq boards (. *child_stacks* :find key))
		(. *child_stacks* :insert key (setq boards (map (const first) (board-stack stack grade)))))
	boards)

(defun child-stack (stack grade seed)
	; (child-stack stack grade seed) -> (board ...)
	;the levels to learn in: one more stack, or one it has
	(when (= (% (++ *child_jobs*) +child_fresh) 1)
		(push *child_learnt* (child-boards stack grade)))
	(elem-get *child_learnt* (% seed (length *child_learnt*))))

(defun child-drills (what description params spreads seed count rate stack hard)
	; (child-drills what description params spreads seed count rate stack hard) -> ((done lost slow secs earned) params spreads loss acts not_won)
	;so many drills of its own, and before them the hard ones, (drill wins),
	;those not won before and how often since, one after another: what comes
	;of its own is counted, and of both those still hard are given back
	(defq grade (+ +foe_least (logand seed 1)) boards (if (eql what :learn) (child-stack stack grade seed) (child-boards stack grade)) at (* seed 7919) done 0 lost 0 slow 0 secs 0 not_won (list)
		agent (if (nql what :bare) (nerve-agent (nn-model description :doubles) params seed spreads rate))
		nerve (if agent (Nerve agent (eql what :learn))))
	(each (lambda ((drill wins))
			(task-slice)
			(setq wins (if (eql (first (drill-play drill nerve)) :done) (inc wins) 0))
			(if (< wins +child_wins) (push not_won (list drill wins))))
		hard)
	(times count
		(task-slice)
		(bind '(drill next) (drill-made boards grade at))
		(setq at next)
		(bind '(how took) (drill-play drill nerve))
		(setq secs (+ secs took))
		(and (eql what :learn) (nql how :done) (push not_won (list drill 0)))
		(case how (:done (++ done)) (:lost (++ lost)) (:t (++ slow))))
	(defq earned (if (eql what :learn) (reduce (# (if (> (length %1) 1) (+ %0 (last %1)) %0)) (elem-get agent +rl_told) +double_0) +double_0)
		played (list done lost slow secs (/ earned (n2d (+ count (length hard))))))
	(cond
		((eql what :learn)
			(bind '(loss acts) (rl-learn agent))
			(list played (elem-get agent +rl_params) (elem-get agent +rl_spreads) loss acts not_won))
		((list played :nil :nil +double_0 0 not_won))))

(defun main ()
	(job-child (const (* 30 +second)) (lambda (msg mbox)
		(bind '(key &rest job) (tree-load (string-stream (slice msg +job_size -1))))
		(defq out (string-stream (cat "")))
		(tree-save out (cat (list key) (apply child-drills job)))
		(mail-send (getf msg +job_reply)
			(cat (setf-> (str-alloc +job_reply_size) (+job_reply_key (getf msg +job_key))) (str out))))))
