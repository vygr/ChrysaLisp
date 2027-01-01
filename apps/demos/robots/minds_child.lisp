;a child of ./minds_train.lisp's farm: a bout played by the threat controller's network,
;./threat_school.inc. A job is a tree, (key what params name grade drones secs side other
;rate passes), and what is :learn, played and learnt from, :copy, the same of the rule's bouts,
;to do as it does, or :measure, played at its best and no more. Its answer is a tree,
;(key marks params loss many), params as it has learnt them, :nil if it did not
(import "lib/task/job_tree.inc")
(import "./threat_school.inc")

(defun child-threat (what params name grade drones secs side other rate passes)
	; (child-threat what params name grade drones secs side other rate passes) -> (marks params loss many)
	(defq net (chooser-net *threat_models* params))
	(cond
		((eql what :measure) (list (bout-played name grade drones secs side (threat-played net) (threat-other other)) :nil 0d 0))
		(:t (bind '(marks runs) (threat-runs net name grade drones secs side other (if (eql what :copy) (threat-other :rule))))
			(bind '(net loss many) (threat-learn net runs rate passes (eql what :copy)))
			(list marks (first net) loss many))))

(defun main ()
	(job-child (const (* 60 +second)) (lambda (msg mbox)
		(bind '(key &rest job) (job-tree-of msg))
		(job-tree-answer msg (cat (list key) (apply child-threat job))))))
