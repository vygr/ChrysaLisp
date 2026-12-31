(report-header "History: the search of a terminal's history, Ctrl-R in the Terminal and the TUI")

(defq +state_filename "tmp_test_history.tre")
(import "apps/system/terminal/state.inc")

(defq *meta_map* (scatter (Emap) :history (list "make" "make docs" "tests -a" "nodes -s ring -n 8" "make it" "echo hi"))
	*history_idx* 6)
(defun hs-finds (&rest texts) (map (const history-find) texts))
(assert-list-eq "the latest with what is typed in it, asked again with what it gave, the one before, and after the oldest, the latest again" '("make it" "make docs" "make" "make it")
	(hs-finds "mak" "make it" "make docs" "make"))
(assert-list-eq "it is anywhere in a command, not only the start, a line that was changed is a new search, and nothing typed is every command, the latest first" '("nodes -s ring -n 8" "tests -a" "echo hi" "make it")
	(hs-finds "ring" "tests" "" "echo hi"))
(assert-list-eq "one that none has gives none, and leaves the place in the history where it was" '(:nil 2) (progn (history-find "tests") (list (history-find "zzz") *history_idx*)))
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
(assert-list-eq "one kept, read, and not said to be broken" '(2 "") (list (hs-load) (config-note)))
(push (first (gather *meta_map* :history)) "echo hi")
(config-save)
(assert-eq "saved, with what was typed since" (str (list "ls" "make" "echo hi"))
	(str (first (gather (config-read hs_key) :history))))

(each (lambda ((why text))
		(hs-write text)
		(defq hs_read (hs-load) hs_note (config-note))
		(scatter *meta_map* :history (list "typed since"))
		(config-save)
		(assert-list-eq (cat why ", read as no history, said as it starts, and not saved over") (list 0 :t text)
			(list hs_read (nempty? (substr hs_note +state_filename)) (load hs_key))))
	(list
		(list "a quote left out" (cat "((:Emap 1)\n\t:history\n\t((:list 3)\n\t\t\qls\q\n\t\t\qmake]\n"
			"\t\t\qecho hi\q\n\t)\n)\n"))
		(list "a bracket left out" "((:Emap 1)\n\t:history\n\t((:list 2)\n\t\t\qls\q\n\t\t\qmake\q\n")
		(list "not a map" "42\n")
		(list "its history not a list" (hs-tree (scatter (Emap) :history 42)))))

;one kept before the encoding of a .tre changed, older than +config_since,
;its lines bracketed: a new history, and saved over, nothing to say
(hs-write (hs-tree (scatter (Emap) :history (list "[ls]" "[make]"))))
(defq hs_old (list (hs-load) (config-note)))
(scatter *meta_map* :history (list "typed since"))
(config-save)
(assert-list-eq "one of the encoding before, a new history, nothing to say of it, and saved over, with what was typed since" '(0 "" ("typed since"))
	(push hs_old (first (gather (config-read hs_key) :history))))

(pii-remove hs_key)
(assert-list-eq "none kept, no history, and nothing to say" '(0 "") (list (hs-load) (config-note)))
(config-save)
;load of no file is :nil, and nempty? of :nil is :t
(assert-true "saved, there is one" (nempty? (ifn (load hs_key) "")))
(pii-remove hs_key)
