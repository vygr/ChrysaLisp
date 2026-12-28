(report-header "The kernel: tasks opened, each its own, and told from each other")
(import "sys/lisp.inc")

;eight at once, asked for with a key each, answers read in any order
(defq kc_path (cat "tests/scratch/kc_" (hex-encode (task-mbox)) ".lisp") kc_reply (mail-mbox) kc_said (mail-mbox))
(save "(defq m (mail-read (task-mbox))) (mail-send (hex-decode m) (hex-encode (task-mbox)))" kc_path)
(times 8 (open-task kc_path (task-nodeid) +kn_call_pin (!) kc_reply))
(defq kc_answers (map! (lambda () (mail-read kc_reply)) '() 0 8) kc_ids (map (# (getf %0 +kn_msg_reply_id)) kc_answers))
(assert-list-eq "an answer for each key" '(0 1 2 3 4 5 6 7) (sort (map (# (getf %0 +kn_msg_key)) kc_answers) (const -)))
(assert-eq "each a task" 8 (length (filter (const task-started?) kc_ids)))
;each says its own mailbox, which is the id the kernel gave
(each (# (mail-send %0 (hex-encode kc_said))) kc_ids)
(assert-list-eq "the id is the task's mailbox" (sort (map (const hex-encode) kc_ids))
	(sort (map! (lambda () (mail-read kc_said)) '() 0 8)))
(pii-remove kc_path)
