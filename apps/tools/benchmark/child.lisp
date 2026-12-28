; Override print and prin to suppress console output during benchmarking.
; This must precede all imports to ensure the prebinder resolves downstream
; library calls to these silent definitions.
(redefun print (&ignore))
(redefun prin (&ignore))

(import "usr/env.inc")
(import "lib/asm/asm.inc")
(import "lib/task/child.inc")

(defun main ()
	(defq files (all-vp-files))
	;a full build, as make test times it
	(child-loop (const (* 5 +second)) (lambda (reply_mbox &ignore)
		(mail-send reply_mbox (str (make-time files))))))
