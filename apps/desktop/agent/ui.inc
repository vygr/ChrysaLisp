;;;;;;;;;;;;;
; the page
;;;;;;;;;;;;;

(defun page-rows ()
	;every row there is: those of the parts that are whole, kept, and those of the last
	(defq last_part (dec (length *parts*)) width (get :vdu_width *page*))
	(while (< *done* last_part)
		(bind '(kind text) (elem-get *parts* *done*))
		(setq *rows* (cat *rows* (part-rows kind text width)))
		(++ *done*))
	(if (< last_part 0) *rows*
		(bind '(kind text) (last *parts*))
		(cat *rows* (part-rows kind text width))))

(defun page-show ()
	;what is in sight, the end of it if that is where it was
	(defq rows (page-rows) high (get :vdu_height *page*) most_top (max 0 (- (length rows) high)))
	(setq *top* (if *follow* most_top (clamp *top* 0 most_top)) *follow* (= *top* most_top) *stale* :nil)
	(def (. *slider* :dirty) :maximum most_top :portion high :value *top*)
	(. *page* :load rows 0 *top* -1 -1))

(defun page-scroll (by)
	(setq *top* (max 0 (+ *top* by)) *follow* :nil)
	(page-show))

(defun page-clear (parts)
	;another talk, or the same from its start
	(setq *parts* parts *rows* (list) *done* 0 *follow* :t *stale* :t))

(defun page-size ()
	;as many cells as there is room for, all of it laid in them again
	(bind '(w h) (. *page* :max_size))
	(def *page* :vdu_width (max 8 w) :vdu_height (max 1 h))
	(. *page* :layout)
	(setq *rows* (list) *done* 0)
	(page-show))

(defun status (text) (. *status* :set_text text))

(defun part-add (kind text)
	;a bit more of what it says, or something else it says or does
	(cond
		((eql kind :thought) (status "thinking"))
		((and (eql kind :text) (nempty? *parts*) (eql (first (defq part (last *parts*))) :text))
			(elem-set part 1 (cat (second part) text)))
		(:t (push *parts* (list kind text))
			(status (if (eql kind :command) "running a command" "answering"))))
	(setq *stale* :t))

;;;;;;;;;;;;;;
; the sessions
;;;;;;;;;;;;;;

(defun session-button (text lit)
	; (session-button text lit) -> button
	(def (defq button (Button)) :text text :border 0 :paper (if lit +argb_grey4 +argb_black) :ink (if lit +argb_white +argb_grey12)
		:flow_flags (bit-mask +flow_flag_right +flow_flag_align_vcenter))
	(view-variant button :font :font_body)
	button)

(defun session-item (at)
	; (session-item index) -> button
	;the row of a session, asked for by the list as it comes into sight
	(bind '(id title &ignore) (elem-get *known* at))
	(def (defq button (session-button title (eql id *session*))) :session id)
	(. button :connect +event_session))

(defun sessions-show ()
	;the list, as the service has it now
	(setq *known* (model-sessions))
	(. *sessions* :set_count (length *known*))
	(.-> *sessions_scroll* :layout :dirty_all))

(defun ask-shown ()
	; (ask-shown) -> :nil | ask
	;the question that is being answered of the session that is shown
	(some (# (if (eql (elem-get %0 +ask_session) *session*) %0)) *asks*))

(defun session-show (id)
	;another session, or "" a new one, to be made when something is said in it
	(setq *session* id *dropping* :nil)
	(page-clear (if (eql id "") (list) (talk-parts (ifn (model-talk id) '()))))
	(status (if (ask-shown) "answering" ""))
	(.-> *sessions* :refresh))

(defun ask-ended (why timings)
	;the talk as the service has it, and how it went
	(page-clear (talk-parts (ifn (model-talk *session*) '())))
	(and why (nql why "stopped") (push *parts* (list :why why)))
	(status (cond
		(why (if (eql why "stopped") why "it did not end well"))
		((and timings (defq rate (pfind timings :predicted_per_second))) (str (n2i rate) " words a second"))
		(""))))

;;;;;;;;;
; actions
;;;;;;;;;

(defun action-close () (setq *running* :nil))

(defun action-minimise () (. *window* :fit) (page-size))

(defun action-maximise () (. *window* :fit :t) (page-size))

(defun action-layout () (page-size))

(defun action-scroll ()
	(defq at (get :value *slider*))
	(page-scroll (- at *top*)))

(defun action-line-up () (page-scroll -1))

(defun action-line-down () (page-scroll 1))

(defun action-new () (session-show ""))

(defun action-session ()
	(if (defq button (. *window* :find_id (getf *msg* +ev_msg_action_source_id))) (session-show (get :session button))))

(defun action-stop ()
	(when (defq ask (ask-shown))
		(mail-send (elem-get ask +ask_child) "stop")
		(status "leaving off")))

(defun action-copy ()
	;the last it said
	(when (defq part (some! (# (if (eql (first %0) :text) %0)) (list *parts*) :nil (length *parts*) 0))
		(clip-put-rpc (second part))
		(status "copied")))

(defun action-drop ()
	;gone for good, so it is asked for twice
	(cond
		((eql *session* "") :nil)
		((nql *dropping* *session*)
			(setq *dropping* *session*)
			(status "press it again to delete this session"))
		((defq why (model-drop *session*)) (setq *dropping* :nil) (status why))
		(:t (sessions-show) (session-show ""))))

(defun action-say ()
	;what is typed asked of it, by a child, one question at a time in a session
	(defq words (trim (. *words* :get_text)))
	(cond
		((empty? words) :nil)
		((ask-shown) (status "it is still answering, Esc to stop it"))
		((not (task-started? (defq child (open-child "apps/desktop/agent/child.lisp" +kn_call_pin)))) (status "no task could be started"))
		(:t (mail-send child (tree-str (pmap :key (++ *keys*) :window (hex-encode (elem-get *select* +select_child))
				:url +model_url :session *session* :words words)))
			(push *asks* (list *keys* child *session*))
			(push *parts* (list :user words))
			(setq *follow* :t *stale* :t *dropping* :nil)
			(. *words* :set_text "")
			(status "asking"))))

;keys typed with the mouse on anything but the line are typed in it all the same
(defun action-insert (text) (. *words* :set_text (cat (. *words* :get_text) text)))

(defun action-backspace ()
	(if (nempty? (defq words (. *words* :get_text))) (. *words* :set_text (most words))))

;;;;;;;;
; config
;;;;;;;;

(defun config-default () (scatter (Emap) :version +config_version :session ""))

(defun config-load ()
	(setq *config* (config-kept +config_file +config_version (config-default)) *session* (. *config* :find :session)))

(defun config-save () (config-keep +config_file (scatter *config* :session *session*)))
