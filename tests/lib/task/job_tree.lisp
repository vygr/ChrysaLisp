(import "lib/task/job_tree.inc")

(report-header "Jobs and answers that are trees")

(defq tj_mbox (mail-mbox) tj_job (setf-> (job-tree (list 7 "what" (floats 1f 2f) :nil)) (+job_key 42) (+job_reply tj_mbox)))
(assert-list-eq "a job has all that was said" '(7 "what" (1.0f 2.0f) :nil) (job-tree-of tj_job))
(job-tree-answer tj_job (list 7 "done"))
(defq tj_msg (mail-read tj_mbox))
(assert-list-eq "its answer is of that job" '(42 (7 "done")) (list (getf tj_msg +job_reply_key) (job-tree-heard tj_msg)))
(assert-eq "one that says only that it is going says nothing else" :nil (job-tree-heard (str-alloc +job_reply_size)))
