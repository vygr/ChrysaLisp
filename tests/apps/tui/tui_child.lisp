(report-header "TUI: what is typed goes to the terminal a character a mail, and the end of it as a control d")

;in a task of its own, its input this list in the place of the host's: 0 is
;nothing typed yet, -1 is the end
(defq tc_mbox (mail-mbox) tc_ready (mail-mbox) tc_done (mail-mbox))
(open-task (str `(progn
	(defq typed (list 97 0 200 10 0 0 98 -1 99))
	(redefun pii-read-char (fd)
		(defq c (first typed))
		(setq typed (rest typed))
		c)
	(mail-send (hex-decode ,(hex-encode tc_ready)) (task-mbox))
	(import "apps/tui/tui_child.lisp")
	(mail-send (hex-decode ,(hex-encode tc_done)) (str (length typed)))))
	(task-nodeid) +kn_call_pin 0 (mail-mbox))
(mail-send (mail-read tc_ready) tc_mbox)
(assert-eq "it reads no more after the end" "1" (mail-read tc_done))
(defq tc_said (list))
(while (mail-poll (list tc_mbox)) (push tc_said (mail-read tc_mbox)))
(assert-list-eq "each typed, in its order, a byte as it is, and then the end"
	(list "a" (char 200) "\n" "b" (char 4)) tc_said)
