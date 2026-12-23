(report-header "History: the search of a terminal's history, Ctrl-R in the Terminal and the TUI")

(defq +state_filename "tmp_test_history.tre")
(import "apps/system/terminal/state.inc")

(defq *meta_map* (scatter (Emap) :history (list "make" "make docs" "tests -a" "nodes -s ring -n 8" "make it" "echo hi"))
	*history_idx* 6)
(assert-eq "the latest with what is typed in it" "make it" (history-find "mak"))
(assert-eq "and where the history is now" 4 *history_idx*)
(assert-eq "asked again with what it gave, the one before" "make docs" (history-find "make it"))
(assert-eq "and before that" "make" (history-find "make docs"))
(assert-eq "after the oldest, the latest again" "make it" (history-find "make"))
(assert-eq "it is anywhere in a command, not only the start" "nodes -s ring -n 8" (history-find "ring"))
(assert-eq "a line that was changed is a new search" "tests -a" (history-find "tests"))
(assert-eq "one that none has gives none" :nil (history-find "zzz"))
(assert-eq "and leaves the place in the history where it was" 2 (progn (history-find "tests") (history-find "zzz") *history_idx*))
(assert-eq "nothing typed is every command, the latest first" "echo hi" (history-find ""))
(assert-eq "and the one before it" "make it" (history-find "echo hi"))
(scatter *meta_map* :history (list))
(assert-eq "an empty history has nothing to find" :nil (history-find "make"))

;the Terminal app loads this as part of a module, apps/system/terminal/
;actions.inc, and what a module does not send out is gone when it has
;loaded. What the search keeps from one press to the next has to be sent
;out, a function is found without, a variable is not. It was not, and
;the first Ctrl-R in the Terminal app was an error
(defq hs_said (test-output (cat
			"(import {usr/env.inc}) (import {gui/lisp.inc})"
			" (defq +state_filename {tmp_test_history.tre})"
			" (import {apps/system/terminal/widgets.inc}) (import {apps/system/terminal/actions.inc})"
			" (print (if (and (def? (quote *history_find*)) (def? (quote *history_found*))) {kept} {gone})"
			" (if (. *key_map_control* :find (ascii-code {r})) { and bound to a key} { and no key}))")))
(assert-eq "as the Terminal app loads it, what the search keeps is there, and Ctrl-R is a key"
	"kept and bound to a key\n" hs_said)

;the history kept, read and saved. One that does not read as a history, a
;file edited by hand and broken, is the user's to mend: left as it is,
;never saved over, and said so as a terminal starts. It was read as an
;empty history, and the next save put that session's alone over it
(defq *env* (env 1))
(def *env* :home "tests/scratch/")
(defq hs_key (cat (get :home *env*) +state_filename))
(defun hs-write (text)
	(write-blk (defq out (file-stream hs_key +file_open_write)) text)
	(stream-flush out))
(defun hs-tree (tree)
	(defq ss (string-stream (cat "")))
	(tree-save ss tree)
	(str ss))
(defun hs-load ()
	(setq *state_unread* :nil)
	(config-load))

(hs-write (hs-tree (scatter (Emap) :version +config_since :history (list "ls" "make") :zoom 1.5)))
(assert-eq "one kept, read" 2 (hs-load))
(assert-eq "and not said to be broken" "" (config-note))
(push (first (gather *meta_map* :history)) "echo hi")
(config-save)
(assert-eq "saved, with what was typed since" (str (list "ls" "make" "echo hi"))
	(str (first (gather (config-read hs_key) :history))))

(each (lambda ((why text))
		(hs-write text)
		(assert-eq (cat why ", read as no history") 0 (hs-load))
		(assert-true (cat why ", said as it starts") (nempty? (substr (config-note) +state_filename)))
		(scatter *meta_map* :history (list "typed since"))
		(config-save)
		(assert-eq (cat why ", not saved over") text (load hs_key)))
	(list
		(list "a quote left out" (cat "((:Emap 1)\n\t:history\n\t((:list 3)\n\t\t\qls\q\n\t\t\qmake]\n"
			"\t\t\qecho hi\q\n\t)\n)\n"))
		(list "a bracket left out" "((:Emap 1)\n\t:history\n\t((:list 2)\n\t\t\qls\q\n\t\t\qmake\q\n")
		(list "not a map" "42\n")
		(list "its history not a list" (hs-tree (scatter (Emap) :history 42)))))

;one kept before the encoding of a .tre changed, older than +config_since,
;its lines bracketed: a new history, and saved over, nothing to say
(hs-write (hs-tree (scatter (Emap) :history (list "[ls]" "[make]"))))
(assert-eq "one of the encoding before, a new history" 0 (hs-load))
(assert-eq "and nothing to say of it" "" (config-note))
(scatter *meta_map* :history (list "typed since"))
(config-save)
(assert-eq "and saved over, with what was typed since" (str (list "typed since"))
	(str (first (gather (config-read hs_key) :history))))

(pii-remove hs_key)
(assert-eq "none kept, no history" 0 (hs-load))
(assert-eq "and nothing to say" "" (config-note))
(config-save)
;load of no file is :nil, and nempty? of :nil is :t
(assert-true "saved, there is one" (nempty? (ifn (load hs_key) "")))
(pii-remove hs_key)
