(report-header "link: the port to listen on, given or not, and nothing done unasked")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "cmd/link.lisp")
(import "lib/task/pipe.inc")

(defq lk_port :nil)
(defun lk-listen (&rest args)
	; (lk-listen arg ...) -> (port args)
	;the port that -l and these args after it make, and the args left
	(setq lk_port :nil)
	(defq left (callback (opt-listen 'lk_port) (penv) args "-l"))
	(list lk_port left))

(test-cases
	(lk-listen "4444" "-a") '(4444 ("-a"))
	(lk-listen "4444") '(4444 ())
	;none given, the port every machine goes by, and what is next is left
	(lk-listen) (list +mesh_tcp_port '())
	(lk-listen "-a") (list +mesh_tcp_port '("-a"))
	(lk-listen "-9") (list +mesh_tcp_port '("-9"))
	(lk-listen "192.168.1.100") (list +mesh_tcp_port '("192.168.1.100"))
	(lk-listen "peer2.local") (list +mesh_tcp_port '("peer2.local"))
	(lk-listen "server.local") (list +mesh_tcp_port '("server.local")))

;with no host on the command line nor on stdin, no link is asked for
(defq lk_out (list))
(pipe-run "link -v" (# (push lk_out %0)))
(assert-eq "no host, no link" "" (join lk_out ""))
