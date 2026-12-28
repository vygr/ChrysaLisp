(report-header "In-stream, in-next-msg, in-mbox, and the state of one")
(import "class/in/lisp.inc")
(import "class/out/lisp.inc")

(defq il_in (in-stream) il_out (out-stream (in-mbox il_in)))
(assert-list-eq "its class" '(:stream :in) (type-of il_in))
(assert-list-eq "its mailbox is one of this node, whole" (list +net_id_size (hex-encode (task-nodeid)) :t)
	(list (length (in-mbox il_in)) (hex-encode (task-nodeid (in-mbox il_in))) (mail-validate (in-mbox il_in))))
(assert-eq "it has started" +stream_mail_state_started (in-get-state il_in))
(assert-list-eq "one set is had" (list +stream_mail_state_stopped +stream_mail_state_started)
	(map (# (in-get-state (in-set-state il_in %0))) (list +stream_mail_state_stopped +stream_mail_state_started)))

;the next message, waited for, is what a read then has
(write-blk il_out "one")
(stream-flush il_out)
(in-next-msg il_in)
(assert-list-eq "a message is in it" '(3 "one") (list (stream-avail il_in) (read-avail il_in)))
(setq il_out :nil)
(in-next-msg il_in)
(assert-true "the other end gone, it is told" (>= (in-get-state il_in) +stream_mail_state_stopping))

(assert-error "an in-stream takes nothing" (in-stream 1) {(in-stream) wrong_types})
(assert-error "next of what is no stream" (in-next-msg 5) {(in-next-msg in_stream) wrong_types})
(assert-error "of a stream of another kind" (in-next-msg (memory-stream)) {(in-next-msg in_stream) wrong_types})
