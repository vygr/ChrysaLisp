(report-header "Away: a form done by a task of its own, and what it came to mailed back")
(import "lib/task/away.inc")

(defq aw_file "lib/math/polygon_consts.inc" aw_mbox (mail-mbox))
(defun aw-came-to (form)
	; (aw-came-to form) -> value
	(task-away aw_file form aw_mbox)
	(away-value (mail-read aw_mbox)))
(assert-list-eq "lists, strings and numbers come as they are" '(1 "two {}" (:three (-4)) ()) (aw-came-to ''(1 "two {}" (:three (-4)) ())))
(assert-eq "the file is there for the form" :t (aw-came-to '(progn (import "lib/text/searching.inc") (found? "abc" "b"))))
(assert-true "it is done by another task" (nql (aw-came-to '(hex-encode (task-mbox))) (hex-encode (task-mbox))))
(assert-eq "one that throws is :nil, and is answered" :nil (aw-came-to '(throw "aw, on purpose" 1)))
(assert-eq "and one that comes to nothing" :nil (aw-came-to '(find 3 '(1 2))))
