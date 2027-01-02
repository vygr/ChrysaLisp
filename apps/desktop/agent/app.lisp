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
(import "lib/task/away.inc")
(import "lib/agent/settings.inc")
(import "lib/text/completer.inc")
(import "lib/files/files.inc")

;our UI widgets
(import "./widgets.inc")
(import "./settings.inc")
(import "././docs/page.inc")
(import "./page.inc")

;a picture of the page: which part, the view it is in, how many rows it covers, and the first of them
(enums +held 0
	(enum part view rows row))

(enums +select 0
	(enum main tip child timer state setup))

(enums +ask 0
	;one question on its way: its number, the child at it, the session it is of, "" a new one's, and if it waits to be
	;told whether a change is to be made, when it was asked, and what it is at
	(enum key child session waits began doing))

(defq +config_version 100 +config_file (cat (get :home *env*) "agent.tre")
	;how many questions are kept, and the rows that page up and page down go by
	+history_most 200 +page_step 10
	;how many seconds between looks at if the model is in memory, and how long one may take
	+state_every 3 +state_patience (* 5 +second)
	;what holds the page, and the pictures and the pieces of files in it, each a +held, and what the handlers of
	;Docs that make them want, ././docs/page.inc
	*talk* :nil *pictures* (list) handlers (Emap) syntax (Syntax) *mem_stream* :nil
	;what a Tab goes by, made as the first is pressed
	*completer* :nil
	;the server of the model there is, which of its models and the key for it, and the window they are set in
	*url* +model_url *model* "" *api_key* "" *setup* :nil
	*config* :nil *kept* "" *select* :nil *running* :t
	;the questions there have been, which is in the line, one past the last of them what is being typed, and that
	*history* (list) *history_at* 0 *draft* ""
	;the sessions there are, ((id title when) ...), the one shown, "" a new one, and the questions on their way
	*known* (list) *session* "" *asks* (list) *keys* 0 *dropping* :nil
	;what the line of status says, and of the model, when that was last asked, and the seconds gone
	*said* "" *state* :nil *state_asked* 0 *ticks* 0
	;the panel of what was said, and if there is a cursor in it, how many rows it has the text of
	*page* :nil *picking* :nil
	;what is shown, its parts and the rows of all but the last, which may have more to come, and the first row in sight
	*parts* (list) *rows* (list) *done* 0 *top* 0 *stale* :nil *follow* :t)

(import "./actions.inc")

(defun child-heard (said)
	;what a question of ours has come to, shown if it is of the session that is
	(defq key (pfind said :key) ask (some (# (if (= (elem-get %0 +ask_key) key) %0)) *asks*))
	(when ask
		(defq shown (eql ask (ask-shown)))
		(cond
			((not (pfind said :end))
				(elem-set ask +ask_waits (eql (defq kind (pfind said :kind)) :change))
				(elem-set ask +ask_doing (case kind (:command "running a command") (:thought "thinking") (:text "answering") (:t "waiting for the model")))
				(when shown
					(part-add kind (pfind said :text))
					(doing-show)))
			(:t (setq *asks* (filter (# (nql %0 ask)) *asks*))
				(if shown (setq *session* (pfind said :session)))
				(sessions-show)
				(if shown (ask-ended (elem-get ask +ask_began) (pfind said :why) (pfind said :timings)))))))

(defun key-moved? (msg)
	; (key-moved? msg) -> :nil | :t
	;up and down an earlier question and a later, page up and down the page, Tab the word or the path begun,
	;and what is pasted goes in the line, whatever was clicked last
	(when (= (getf msg +ev_msg_type) +ev_type_key_down)
		(defq code (getf msg +ev_msg_key_scode))
		(cond
			;a line that is clicked in would take the first line of it alone
			((and (= code +sc_v) (bits? (getf msg +ev_msg_key_mod) +ev_key_mod_control +ev_key_mod_meta)) (action-paste) :t)
			((= code +sc_tab) (tab-words) :t)
			((= code +sc_up) (history-move -1) :t)
			((= code +sc_down) (history-move 1) :t)
			((= code +sc_pageup) (page-scroll (- +page_step)) :t)
			((= code +sc_pagedown) (page-scroll +page_step) :t))))

(defun main ()
	(setq *select* (task-mboxes +select_size))
	;as many cells at the least, and as it would like
	(def (setq *page* (Page)) :min_width 60 :min_height 16 :want_width 90 :want_height 36 :vdu_width 60 :vdu_height 16
		:ink +argb_grey14 :font (get :font_terminal *env*))
	(.-> *page* (:set_select_color +argb_grey5) (:set_ink_color 0))
	(. *page_flow* :add_back (setq *talk* (Talk *page*)))
	(def *window* :tip_mbox (elem-get *select* +select_tip))
	(def *sessions* :item_fn (const session-item) :item_h (second (. (session-button " " :nil) :pref_size)))
	(defq placed (config-load))
	(settings-took)
	(mail-timeout (elem-get *select* +select_timer) +second 0)
	(.-> *window* (:connect +event_layout) (:open (if placed :here)))
	(page-size)
	(sessions-show)
	(session-show (if (some (# (eql (first %0) *session*)) *known*) *session* ""))
	(while *running*
		;drawn when there is no more to hear, as many come at once
		(and *stale* (not (mail-poll *select*)) (page-show))
		(defq *msg* (mail-read (elem-get *select* (defq idx (mail-select *select*)))))
		(cond
			((= idx +select_tip) (. *window* :tip *msg*))
			((= idx +select_timer)
				(mail-timeout (elem-get *select* +select_timer) +second 0)
				(doing-show)
				(state-ask)
				;kept as it goes, as a desktop that is quit closes no window
				(if (= (% *ticks* +state_every) 0) (config-save)))
			((= idx +select_state)
				(setq *state* (first (ifn (away-value *msg*) '(:nil))) *state_asked* 0)
				(status *said*))
			((= idx +select_setup) (settings-took))
			((= idx +select_child) (child-heard (str-tree *msg*)))
			;Esc leaves off, whatever has the keys
			((and (= (getf *msg* +ev_msg_type) +ev_type_key_down) (= (getf *msg* +ev_msg_key_scode) +sc_escape)) (action-stop))
			;and the keys that go through what was asked and up and down the page
			((key-moved? *msg*))
			((. *window* :dispatch *msg*))
			((. *window* :event *msg*))))
	(each (# (mail-send (elem-get %0 +ask_child) "stop")) *asks*)
	(if *setup* (mail-send *setup* ""))
	(config-save)
	(. *window* :close))
