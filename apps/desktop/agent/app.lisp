;debug options
(case :nil
	(0 (import "lib/debug/frames.inc")))

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/consts/chars.inc")
(import "lib/consts/scodes.inc")
(import "lib/files/config.inc")
(import "service/clipboard/app.inc")
(import "service/model/app.inc")

;our UI widgets
(import "./widgets.inc")
(import "./page.inc")

(enums +select 0
	(enum main tip child))

(enums +ask 0
	;one question on its way: its number, the child at it, and the session it is of, "" a new one's
	(enum key child session))

(defq +config_version 100 +config_file (cat (get :home *env*) "agent.tre") +model_url "http://127.0.0.1:8000/v1"
	*config* :nil *select* :nil *running* :t
	;the sessions there are, ((id title when) ...), the one shown, "" a new one, and the questions on their way
	*known* (list) *session* "" *asks* (list) *keys* 0 *dropping* :nil
	;what is shown, its parts and the rows of all but the last, which may have more to come, and the first row in sight
	*parts* (list) *rows* (list) *done* 0 *top* 0 *stale* :nil *follow* :t)

(import "./actions.inc")

(defun child-heard (said)
	;what a question of ours has come to, shown if it is of the session that is
	(defq key (pfind said :key) ask (some (# (if (= (elem-get %0 +ask_key) key) %0)) *asks*))
	(when ask
		(defq shown (eql ask (ask-shown)))
		(cond
			((not (pfind said :end)) (if shown (part-add (pfind said :kind) (pfind said :text))))
			(:t (setq *asks* (filter (# (nql %0 ask)) *asks*))
				(if shown (setq *session* (pfind said :session)))
				(sessions-show)
				(if shown (ask-ended (pfind said :why) (pfind said :timings)))))))

(defun main ()
	(setq *select* (task-mboxes +select_size))
	(def *window* :tip_mbox (elem-get *select* +select_tip))
	(def *sessions* :item_fn (const session-item) :item_h (second (. (session-button " " :nil) :pref_size)))
	(config-load)
	(.-> *window* (:connect +event_layout) :open)
	(page-size)
	(sessions-show)
	(session-show (if (some (# (eql (first %0) *session*)) *known*) *session* ""))
	(while *running*
		;drawn when there is no more to hear, as many come at once
		(and *stale* (not (mail-poll *select*)) (page-show))
		(defq *msg* (mail-read (elem-get *select* (defq idx (mail-select *select*)))))
		(cond
			((= idx +select_tip) (. *window* :tip *msg*))
			((= idx +select_child) (child-heard (str-tree *msg*)))
			;Esc leaves off, whatever has the keys
			((and (= (getf *msg* +ev_msg_type) +ev_type_key_down) (= (getf *msg* +ev_msg_key_scode) +sc_escape)) (action-stop))
			((= (getf *msg* +ev_msg_type) +ev_type_wheel) (page-scroll (* -3 (getf *msg* +ev_msg_wheel_y))))
			((. *window* :dispatch *msg*))
			((. *window* :event *msg*))))
	(each (# (mail-send (elem-get %0 +ask_child) "stop")) *asks*)
	(config-save)
	(. *window* :close))
