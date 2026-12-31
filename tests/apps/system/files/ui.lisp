(report-header "The file picker: what is done of each thing asked of it, and what it answers")
(defq main :nil)
(import "apps/system/files/child.lisp")

(defq fu_root (cat "tests/scratch/files_ui_" (str (pii-pid))) reply_mbox (mail-mbox) *running* :t
	*save* :nil *names* :nil *given* (list) *exts* (list) *app* :nil *app_places* (list "") *pattern* "" fu_wrong 0
	*folder* "." *items* (list) *replace* :nil *place_list* (list))
(each (# (save "some text" (cat fu_root %0))) '("/a.txt" "/b.md" "/in/c.txt"))
(go-to fu_root)
(defun fu-act (event)
	;what the window's event does: the module sends out no more of them
	((. *event_map* :find event)))
(defun fu-answer ()
	; (fu-answer) -> :nil | path
	;what it has answered, if it has, and it is as it was before
	(defq said (if (mail-poll (list reply_mbox)) (mail-read reply_mbox)))
		(if (eql (not said) *running*) :nil (++ fu_wrong))
	(setq *running* :t)
	said)
(defun fu-ok (name)
	(. *name* :set_text name)
	(fu-act +event_ok)
	(fu-answer))
(defun fu-note () (get :text *note*))

;to open
(assert-list-eq "no name is no answer, nor one that is not there, and it says which"
	'((:nil "Take a file, or write its name.") (:nil "No file z.txt here.")) (map (# (list (fu-ok %0) (fu-note))) '(" " "z.txt")))
(assert-list-eq "one that is, and one in a folder in it" (list (cat fu_root "/a.txt") (cat fu_root "/in/c.txt")) (map (const fu-ok) '(" a.txt " "in/c.txt")))
(defq fu_in (list (fu-ok "in") *folder* *items* (. *name* :get_text)))
(fu-act +event_up)
(assert-list-eq "a folder is gone into, not answered, the one open, the name let go of, and up is out of it"
	(list (list :nil (cat fu_root "/in") '("c.txt") "") (list fu_root '("in/" "a.txt" "b.md"))) (list fu_in (list *folder* *items*)))

;a row
(action-item 0)
(defq fu_went *folder*)
(fu-act +event_up)
(action-item 1)
(defq fu_taken (list (. *name* :get_text) (fu-answer)))
(action-item 1)
(assert-list-eq "a folder's goes in, a file's takes its name, no more, and again is the answer" (list (cat fu_root "/in") '("a.txt" :nil) (cat fu_root "/a.txt"))
	(list fu_went fu_taken (fu-answer)))

;the fields
(. *path* :set_text (cat " ./" fu_root "/in/ "))
(fu-act +event_path)
(setq fu_went *folder*)
(. *path* :set_text "no/such")
(fu-act +event_path)
(assert-list-eq "a folder written, and one not there is not gone to, and it says so" (list (cat fu_root "/in") (cat fu_root "/in") "No folder no/such.") (list fu_went *folder* (fu-note)))
(fu-act +event_up)
(. *kinds* :set_text ".md .cwb")
(fu-act +event_kinds)
(defq fu_kinds *items*)
(. *kinds* :set_text "")
(fu-act +event_kinds)
(. *filter* :set_text " ^a ")
(fu-act +event_filter)
(assert-list-eq "the kinds written, and the filter" '(("b.md") ("a.txt")) (list fu_kinds *items*))
(. *filter* :set_text "")
(fu-act +event_filter)

;to save
(setq *save* :t)
(assert-list-eq "no name is no answer, and it says so, of saving, one not there is, and one that is there is asked of, by its name"
	(list '(:nil "Write a name.") (cat fu_root "/new.txt") '(:nil "a.txt is here. OK again to replace it."))
	(list (list (fu-ok "") (fu-note)) (fu-ok "new.txt") (list (fu-ok "a.txt") (fu-note))))
(assert-list-eq "another is asked of too, so the first is once more, and the second time is the answer" (list :nil :nil (cat fu_root "/a.txt"))
	(map (const fu-ok) '("b.md" "a.txt" "a.txt")))
(defun fu-kind (exts name) (setq *exts* exts) (fu-ok name))
(assert-list-eq "of one kind, the name is of that kind, not twice, and of two it is as it is written"
	(list (cat fu_root "/drawing.cwb") (cat fu_root "/drawing.cwb") (cat fu_root "/drawing"))
	(map (const fu-kind) '((".cwb") (".cwb") (".cwb" ".md")) '("drawing" "drawing.cwb" "drawing")))
(fu-act +event_close)
(assert-list-eq "closed, it is none, and it went each time it had answered, and not before" '("" 0) (list (fu-answer) fu_wrong))
(pii-remove fu_root)
