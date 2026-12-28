;a child of every node, (node-child), for tests/lib/task/global.lisp: it says
;how many times it has been asked
(import "lib/task/child.inc")
(import "./global_child.inc")

(defun main ()
	(defq asks 0)
	(node-child +gl_reply_size (lambda (reply)
		(setf-> reply (+gl_reply_asks (++ asks))))))
