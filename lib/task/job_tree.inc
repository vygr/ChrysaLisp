;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A job of a farm, ./jobs.inc, and its answer, as trees: whatever there is to
; say of each, and no structure made up for it. For work that is long beside the
; reading of them, a training's say.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./jobs.inc")
(import "././collections/tree.inc")

;module
(env-push)

(defun job-tree (tree)
	; (job-tree tree) -> job
	(cat (str-alloc +job_size) (tree-str tree)))

(defun job-tree-of (job)
	; (job-tree-of job) -> tree
	;what a child was given
	(str-tree (slice job +job_size -1)))

(defun job-tree-answer (job tree)
	; (job-tree-answer job tree)
	;a child's answer to a job, sent
	(mail-send (getf job +job_reply)
		(cat (setf-> (str-alloc +job_reply_size) (+job_reply_key (getf job +job_key))) (tree-str tree))))

(defun job-tree-heard (msg)
	; (job-tree-heard msg) -> :nil | tree
	;what came to the reply mailbox, :nil for a child that says only that it is going
	(if (> (length msg) +job_reply_size) (str-tree (slice msg +job_reply_size -1))))

;module
(export-symbols '(job-tree job-tree-of job-tree-answer job-tree-heard))
(env-pop)
