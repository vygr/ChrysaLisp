;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the loop of a child
;
; Every child an app starts waits for what it is sent, does it, and goes
; when it is told to, an empty message, or when nothing has come for a
; while, its app having gone with no word. (child-loop) is that loop, the
; one there is: a child of a farm of jobs, ./jobs.inc, one that keeps
; things, ./keepers.inc, and one of a node, ./global.inc, are each in it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(enums +child_select 0
	(enum main timer))

;what a child of a node answers, the app's own after it
(structure +node_told 0
	(nodeid node))

(defun child-loop (timeout child_fn)
	; (child-loop timeout child_fn) -> :t | :nil
	;each message that comes is given to child_fn, (child_fn msg mbox), with
	;the mailbox it came to, till the child is told to go, :t, or has had
	;nothing for timeout us, :nil
	(defq child_select (task-mboxes +child_select_size) child_up :t child_told :nil)
	(while child_up
		(mail-timeout (elem-get child_select +child_select_timer) timeout 0)
		(defq child_idx (mail-select child_select) child_msg (mail-read (elem-get child_select child_idx)))
		(cond
			((= child_idx +child_select_timer) (setq child_up :nil))
			((eql child_msg "") (setq child_up :nil child_told :t))
			(:t (mail-timeout (elem-get child_select +child_select_timer) 0 0)
				(child_fn child_msg (elem-get child_select +child_select_main)))))
	child_told)

(defun node-child (size node_fn)
	; (node-child size node_fn)
	;the loop of a child that (Global) has on every node. What it is sent is
	;where to answer, and the answer is what (node_fn reply) gives: reply is
	;a str of that size with the node in it, a +node_told, for it to fill
	(child-loop (const (* 5 +second)) (lambda (child_mbox &ignore)
		(mail-send child_mbox (node_fn (setf-> (str-alloc size) (+node_told_node (task-nodeid))))))))
