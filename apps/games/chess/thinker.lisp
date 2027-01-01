(import "lib/task/child.inc")
(import "./think.inc")

;a child of ./think.inc: a position looked at so deep, till it is done, or it is told to leave off, or
;another has been as deep

(defq
	;how many positions between two looks at its mail, some 3 ms
	+many 20000
	mind (mind-new) table :nil table_key 0 word :nil word_key 0)

(defun work (msg mbox)
	(bind '(key_table key_word power deep asked) (getf-> msg +think_job_table +think_job_word +think_job_power +think_job_deep +think_job_asked))
	(unless (= key_table table_key)
		;on another machine there is none to share, and it has its own
		(setq table_key key_table table (ifn (mind-table power key_table) (mind-table power))))
	(unless (= key_word word_key)
		(setq word_key key_word word (buf +think_word_size key_word)))
	(mind-state-set mind (slice msg +think_job_state -1))
	(mind-ask mind (neg +worth_most) +worth_most deep)
	(defq done :nil on :t)
	(while (and on (not (setq done (mind-think mind table +many))))
		(task-slice)
		(setq on (nor (mail-waiting? mbox) (and word (<= deep (buf-get word +think_word_done +type_int))))))
	(mail-send (getf msg +job_reply)
		(setf-> (str-alloc +thought_size)
			(+job_reply_key (getf msg +job_key)) (+thought_asked asked)
			(+thought_nodes (getf mind +mind_nodes)) (+thought_worth (if done (getf mind +mind_value) 0))
			(+thought_deep (if done deep 0)) (+thought_best (getf mind +mind_best)))))

(defun main ()
	(job-child (const (* 5 +second)) (const work)))
