(report-header "TUI: a line edited by its keys, what is written to the terminal, and what a line starts")
(defq main :nil)
(import "usr/env.inc")
(import "lib/task/pipe.inc")
;what is written is kept, not the terminal's, and what a line starts is told
;what it is given and does nothing: both are found as the file is loaded
(defq tu_out "" tu_cmd :nil)
(redefun pii-write-char (fd c) (setq tu_out (cat tu_out (char c))))
(defclass Tu-cmd (line) :nil
	(def this :line line :wrote "" :ended :nil)
	(defmethod :write (text) (def this :wrote (cat (get :wrote this) text)) this)
	(defmethod :eof () (def this :ended :t) this))
(redefun Pipe (line &ignore) (if (eql line "bad") (throw "no such command" line) (setq tu_cmd (Tu-cmd line))))
(import "apps/tui/tui.lisp")

;as (main) has them, of no user's history, and as a script's, so none is saved
(defq cmd :nil buffer "" cursor 0 esc_state +esc_state_normal last_input 0 prompted :t *eof* :nil
	*tui_scripted* :t *select* (list (mail-mbox)) *history* (list "make" "nodes" "make it") *history_idx* 3
	*meta_map* (scatter (Emap) :history *history*) *env* (env 1))
(def *env* :terminal_prompt "> ")
(defun tu-keys (keys)
	; (tu-keys keys) -> (buffer cursor)
	;typed, each a byte of it
	(each (# (terminal-input (code %0))) keys)
	(list buffer cursor))
(defun tu-line (keys)
	;typed on a new line
	(setq buffer "" cursor 0 esc_state +esc_state_normal *history_idx* 3)
	(tu-keys keys))
(defun tu-wrote (keys)
	;what is written as they are typed
	(setq tu_out "")
	(tu-keys keys)
	tu_out)

(each (lambda ((name keys want)) (assert-list-eq name want (tu-line keys))) (list
	(list "typed" "abc" '("abc" 3))
	(list "left, and typed there" "abc\x1b[D\x1b[DX" '("aXbc" 2))
	(list "left at the start stays, right at the end too" "a\x1b[D\x1b[D\x1b[C\x1b[C\x1b[Cb" '("ab" 2))
	(list "home and end" "abc\x1b[HX\x1b[FY" '("XabcY" 5))
	(list "home and end, the other way they are sent" "abc\x1b[1~X\x1b[4~Y" '("XabcY" 5))
	(list "a backspace takes the one before" "abc\x1b[D\x7f" '("ac" 1))
	(list "and the other one there is" "abc\x08" '("ab" 2))
	(list "at the start there is none" "abc\x1b[H\x7f" '("abc" 0))
	(list "a delete takes the one after" "abc\x1b[H\x1b[3~" '("bc" 0))
	(list "and so does control d, with a line there" "abc\x1b[H\x04" '("bc" 0))
	(list "at the end there is none" "abc\x1b[3~\x04" '("abc" 3))
	(list "a sequence of none known is passed over" "a\x1b[Zb\x1bOc" '("abc" 3))
	(list "a control key of none known too" "a\x01b" '("ab" 2))
	(list "up is the last line there was" "zz\x1b[A" '("make it" 7))
	(list "and up the ones before, no further than the first" "\x1b[A\x1b[A\x1b[A\x1b[A" '("make" 4))
	(list "down again" "\x1b[A\x1b[A\x1b[B" '("make it" 7))
	(list "down past the last is a line of none" "\x1b[A\x1b[B" '("" 0))
	(list "control r is the last with it in" "nod\x12" '("nodes" 5))
	(list "again with nothing older, round to the last" "make\x12\x12\x12" '("make it" 7))))

;what the terminal is sent: the line alone after a prompt, else all of the
;line again, and the cursor put back to where it is
(tu-line "")
(setq prompted :t)
(assert-eq "the first after a prompt is no more than itself" "a" (tu-wrote "a"))
(assert-eq "then all of the line, and what is after it cleared" "\r> ab\x1b[K" (tu-wrote "b"))
(assert-eq "left of its end the cursor is put back" "\r> ab\x1b[K\x1b[1D" (tu-wrote "\x1b[D"))
(defun tu-print (&rest args)
	(setq tu_out "" *column* 0)
	(apply print args)
	tu_out)
(test-cases
	(tu-print) "\r\n"
	(tu-print "a" 12) "a12"
	(tu-print "\tb") "    b"
	(tu-print "ab\tc") "ab  c"
	(tu-print "abcd\te") "abcd    e"
	(tu-print "abc\n\tb") "abc\n    b"
	(tu-print "abc\x08\tb") "abc\x08  b"
	(tu-print "\x1b[31ma\tb") "\x1b[31ma   b")

;enter: a line starts a command, and one of nothing does not
(tu-line "")
(assert-eq "a line of nothing is a new prompt" "\r\n> " (slice (tu-wrote "\r") -5 -1))
(assert-eq "and a line feed after the return is not another" "" (tu-wrote "\n"))
(assert-eq "nothing was started" :nil tu_cmd)
(tu-line "bad\r")
(assert-list-eq "one that can not be started is said so, and there is a prompt" '(:nil :t :t)
	(list cmd prompted (if (found? tu_out "Pipe Error !") :t)))
(tu-line "nodes -s\r")
(assert-list-eq "a command started, of that line, the line gone" '("nodes -s" "" 0) (list (get :line tu_cmd) buffer cursor))
(tu-keys "to it\r")
(tu-keys "more\n")
(assert-eq "while it runs a line is its input" "to it\nmore\n" (get :wrote tu_cmd))
(assert-list-eq "a script's lines are not kept as history" '("make" "nodes" "make it") (first (gather *meta_map* :history)))
(assert-eq "it has not ended its input" :nil (get :ended tu_cmd))
(tu-keys "\x04")
(assert-list-eq "control d on no line ends it, and the terminal when it is done" '(:t :t) (list (get :ended tu_cmd) *eof*))
