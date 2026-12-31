;module
(env-push)

(defun handler (state page line)
	; (handler state page line) -> state
	;the rest of a block that went wrong, to its end
	(if (match? line "^\\s*```") :text state))

;module
(export-symbols '(handler))
(env-pop)
