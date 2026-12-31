;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a VP function made as a program runs
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "service/lock/app.inc")

(defun jit-native (name text)
	; (jit-native name text) -> :nil | func
	;the native function of this name, assembled from the text if this
	;CPU has not got it yet. The text may be a function that gives it,
	;called only then, that gives :nil if there is to be none
	(defq caller (penv))
	(bind '(& *cpu* *abi*) (map (const sym) (split (load-path) "/")))
	(defq obj (cat "obj/" *cpu* "/" *abi* "/" name))
	;the lock is held to bind as well, so that no task can load a
	;function that another is part way through writing. Its pieces are
	;saved before it, so if it is there they are
	(lock-claim-rpc obj)
	(when (and (= (age obj) 0) (setq text (if (str? text) text (callback text caller))))
		(save text (cat obj ".vp"))
		(within-compile-env (lambda ()
				(reach (# (vp-translate-save %0)) (vp-compile (cat obj ".vp"))))))
	(defq func (if (/= (age obj) 0) (ffi name)))
	(lock-release-rpc obj)
	(and text (not func) (sh-err "could not assemble" name))
	func)
