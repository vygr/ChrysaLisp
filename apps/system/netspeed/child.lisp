(defq *app_root* (path-to-file))

(import "lib/task/child.inc")
(import "./app.inc")

;native versions
(ffi (cat *app_root* "vops") vops)
; (vops) -> (vops_regs vops_memory vops_doubles)

(defun main ()
	(node-child +reply_size (lambda (reply)
		(bind '(vops_regs vops_memory vops_doubles) (vops))
		(setf-> reply
			(+reply_vops_regs vops_regs)
			(+reply_vops_memory vops_memory)
			(+reply_vops_doubles vops_doubles)))))
