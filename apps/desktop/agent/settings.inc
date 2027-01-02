;the window of the Agent's settings opened, apps/desktop/agent/settings.lisp, as the file picker is

(defun settings-ask (reply)
	; (settings-ask reply) -> task
	;it has the settings there are to begin with, keeps them if they are changed, and answers the once, to the mailbox
	;reply, "kept" or "", and goes. Its task is told "" if it is to go before it answers
	(mail-send (defq task (open-child "apps/desktop/agent/settings.lisp" +kn_call_pin)) (cat reply))
	task)
