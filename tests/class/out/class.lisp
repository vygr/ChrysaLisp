(report-header "Out streams: what is written, in messages, and the end of it told")
(import "class/out/lisp.inc")
(import "class/in/lisp.inc")

;a mailbox read as it comes, to see the messages themselves. How long the
;data of one is is known to an in stream, and not in what (mail-read) has
(defun oc-msgs (fn)
	; (oc-msgs fn) -> (msg ...), (fn out)
	(defq mbox (mail-mbox) out (out-stream mbox) msgs (list))
	(fn out)
	(setq out :nil)
	(while (mail-poll (list mbox)) (push msgs (mail-read mbox)))
	msgs)
(defun oc-states (msgs)
	(map (# (list (getf %0 +stream_msg_seqnum) (getf %0 +stream_msg_state))) msgs))

(assert-list-eq "nothing written, the end alone"
	(list (list 0 +stream_mail_state_stopping) (list 1 +stream_mail_state_stopped))
	(oc-states (oc-msgs (lambda (&ignore) :nil))))
(defq oc_two (oc-msgs (lambda (out) (write-blk out "a") (write-blk out "b") (stream-flush out) (write-blk out "c"))))
(assert-list-eq "what is written goes when it is flushed, or when the stream does"
	(list (list 0 +stream_mail_state_started) (list 1 +stream_mail_state_started)
		(list 2 +stream_mail_state_stopping) (list 3 +stream_mail_state_stopped))
	(oc-states oc_two))
(assert-list-eq "what was written till then in each" '("ab" "c")
	(map (lambda (msg text) (slice msg +stream_msg_data (+ +stream_msg_data (length text)))) oc_two '("ab" "c")))
(assert-eq "a flush with nothing new sends nothing" 3
	(length (oc-msgs (lambda (out) (write-blk out "a") (stream-flush out) (stream-flush out)))))

;more than a message holds is more than one, and is whole at the other end
(defq oc_big (apply (const cat) (map! (# (pad (!) 5 "00000")) '() 0 3000)))
(assert-true "a long write is in several" (> (length (oc-msgs (lambda (out) (write-blk out oc_big)))) 3))
(defq oc_in (in-stream) oc_out (out-stream (in-mbox oc_in)))
(write-blk oc_out oc_big)
(setq oc_out :nil)
(assert-true "all of it is read" (eql oc_big (read-blk oc_in 20000)))
