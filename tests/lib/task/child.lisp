;assures lib/task/child
(report-header "System: the loop every child is in")

(import "lib/task/child.inc")

(defq ch_box (mail-mbox) ch_up (mail-mbox))
(defun ch-start (timeout)
	; (ch-start timeout) -> netid
	;a child that says what it is sent back, and how its loop ended
	(open-task (str `(progn (import "lib/task/child.inc")
		(defq box (hex-decode ,(hex-encode ch_box)))
		(mail-send box (cat "went " (str (child-loop ,timeout (lambda (msg mbox)
			(mail-send box (cat msg (if (eql mbox (task-mbox)) " here" " elsewhere"))))))))))
		(task-nodeid) +kn_call_run 0 ch_up)
	(getf (mail-read ch_up) +kn_msg_reply_id))

(defq ch_kid (ch-start (const (* 30 +second))))
(mail-send ch_kid "one")
(assert-eq "what comes is given on, and the mailbox it came to" "one here" (mail-read ch_box))
(mail-send ch_kid "two")
(assert-eq "one after another" "two here" (mail-read ch_box))
(mail-send ch_kid "")
(assert-eq "an empty message tells it to go" "went :t" (mail-read ch_box))
(ch-start 1000)
(assert-eq "and with nothing for a while it goes itself" "went :nil" (mail-read ch_box))
