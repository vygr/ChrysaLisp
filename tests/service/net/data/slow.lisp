;a Net service that is a while about each thing, for tests/service/net/app.lisp.
;Sent a mailbox, it says there it is up, then answers three asked of it, each
;after longer than most are waited for
(import "service/net/app.inc")

(defun main ()
	(when (defq ready (child-said))
		(mail-send ready (task-mbox))
		(times 3
			(when (defq msg (mail-read-timeout (task-mbox) (* 30 +second)))
				(task-sleep (/ (* 5 +second) 4))
				(mail-send (getf msg +net_rpc_reply_id) (setf-> (str-alloc +net_rpc_reply_size)
					(+net_rpc_reply_server_in_mbox (mail-mbox))
					(+net_rpc_reply_handle 7)
					(+net_rpc_reply_status 0)))))))
