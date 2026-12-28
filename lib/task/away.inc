;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; One thing done by a task of its own, and what came of it mailed back: a
; page from the web for a window, which goes on being drawn while it comes.
; Work of many parts is a farm's, ./farm.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

(defun task-away (file form mbox)
	; (task-away file form mbox)
	;the form evaluated by a task of its own, on whichever node of this
	;machine has the least to do, with file
	;imported for it, and its value mailed to mbox, as (away-value) reads
	;it: :nil if it threw. The form and its value are plain data, as (str)
	;writes them
	(open-task (str `(progn
			(import ,file)
			(defq away_value :nil)
			(catch (setq away_value ,form) :t)
			(mail-send (hex-decode ,(hex-encode mbox)) (str away_value))))
		(task-nodeid) +kn_call_run 0 (mail-mbox)))

(defun away-value (msg)
	; (away-value msg) -> value
	;what the form came to, of the mail (task-away) sends
	(first (read (string-stream msg))))

;module
(export-symbols '(task-away away-value))
(env-pop)
