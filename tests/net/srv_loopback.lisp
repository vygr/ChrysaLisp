;the server of tests/net/test_loopback.sh: its ten nodes, a link listening
;on :4567, and it ends when the client it served has gone, its nodes no
;longer seen, so its session stops itself; one that no client came to in a
;minute ends too
(defq +own 10 +patience 60000000)

(defun run-server ()
	(while (< (length (lisp-nodes)) +own) (task-sleep 100000))
	(print "=== SERVER STARTED (" (length (lisp-nodes)) " nodes) ===")
	(mail-send (open-child "service/net/link" +kn_call_pin) ":4567")
	(print "=== SERVER LISTENING ON :4567 ===")
	(defq start (pii-time) served :nil)
	(while (cond
			((> (length (lisp-nodes)) +own) (setq served :t))
			(served (print "=== SERVER: the client has gone ===") :nil)
			((> (- (pii-time) start) +patience) (print "=== SERVER: no client came ===") :nil)
			(:t))
		(task-sleep 100000)))

(catch
	(run-server)
	(progn
		;report error
		(print "Server failed with error " %0)
		;signal to abort the catch
		:t))

(stream-flush (io-stream "stdout"))
(pii-exit)
