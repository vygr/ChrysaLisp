(report-header "A script run as a task: its forms, its main, and what it has of its own")
(import "sys/lisp.inc")

(defq ru_path (cat "tests/scratch/ru_" (hex-encode (task-mbox)) ".lisp") ru_reply (mail-mbox))
(defun ru-run (text)
	; (ru-run text) -> str, what a task of that script says to reply, sent to it
	(save text ru_path)
	(mail-send (open-child ru_path +kn_call_run) (hex-encode ru_reply))
	(mail-read ru_reply))
(defq ru_say "(defun say (text) (mail-send (hex-decode (mail-read (task-mbox))) text)) ")

(assert-eq "one of forms and no main" "forms" (ru-run (cat ru_say "(say {forms})")))
(assert-eq "a main is called once the file is read, whatever comes after it in the file" "main 2"
	(ru-run (cat ru_say "(defq ru_n 1) (defun main () (say (cat {main } (str ru_n)))) (setq ru_n 2)")))
;a task has none of the names of the one that opened it
(defq ru_mine 1)
(assert-eq "its names are its own" ":nil" (ru-run (cat ru_say "(say (str (get 'ru_mine)))")))
(pii-remove ru_path)
