; Override print and prin to suppress console output during benchmarking.
; This must precede all imports to ensure the prebinder resolves downstream
; library calls to these silent definitions.
(redefun print (&ignore))
(redefun prin (&ignore))

(import "usr/env.inc")
(import "lib/asm/asm.inc")

(enums +select 0
	(enum main timeout))

(defq +timeout (* 5 +second))

(defun main ()
	(defq select (task-mboxes +select_size)
		*working* :t files (all-vp-files))
	(while *working*
		(mail-timeout (elem-get select +select_timeout) +timeout 0)
		(defq msg (mail-read (elem-get select (defq idx (mail-select select)))))
		(cond
			((or (= idx +select_timeout) (eql msg ""))
				(setq *working* :nil))
			((= idx +select_main)
				(mail-timeout (elem-get select +select_timeout) 0 0)
				;a full build, as make test times it
				(mail-send (slice msg 0 +net_id_size) (str (make-time files)))))))
