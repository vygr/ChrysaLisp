;the Agent's settings: the address of the server of a model, which of its models, and the key it asks for. A mailbox is
;sent it, that it answers the once as it goes, "kept" if they were changed, else "". See ./settings.inc

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/consts/scodes.inc")
(import "lib/task/away.inc")
(import "lib/agent/settings.inc")

(enums +select 0
	(enum main tip models))

;how many of a server's models are shown to pick from
(defq +models_most 8)

(enums +event +event_size
	(enum find keep leave local)
	(erange model +models_most))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Agent settings" (+sym_close) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-tool-bar *tools* ()
			(ui-buttons (+sym_find) +event_find)
			(ui-buttons (+sym_laptop) +event_local)
			(ui-buttons (+sym_done +sym_close) +event_keep))
		(ui-backdrop _ (:paper :paper_toolbar)))
	(ui-label _ (:text "server, or the folder a model is in" :font :font_bold))
	(ui-textfield *url* (:hint_text "http://127.0.0.1:8000/v1" :clear_text ""))
	(ui-label _ (:text "model" :font :font_bold))
	(ui-textfield *model* (:hint_text "the first it has" :clear_text ""))
	(ui-flow *models* (:flow_flags +flow_down_fill))
	(ui-label _ (:text "key" :font :font_bold))
	(ui-textfield *key* (:hint_text "none" :clear_text "" :mode :t))
	(ui-label _ (:text "folder of a small model that guesses for it" :font :font_bold))
	(ui-textfield *drafter* (:hint_text "none, or the one beside it" :clear_text ""))
	(ui-status *where* (:text "" :font :font_body :min_width 560))
	(ui-status *status* (:text "" :font :font_small)))

(ui-tool-tips *tools* '("find models" "this machine" "keep" "leave"))

(defun typed (field) (trim (. field :get_text)))

(defun url-typed ()
	;with no / at its end, and its http:// or https:// if that was left out
	(defq url (typed *url*))
	(while (ends-with "/" url) (setq url (most url)))
	(cond ((empty? url) +model_url) ((model-folder url) url) ((found? url "://") url) ((model-local? (defq here (cat "http://" url))) here) ((cat "https://" url))))

(defun where-show ()
	;where what is asked goes, as it is typed
	(defq url (url-typed))
	(. *where* :set_text (cond
		((model-folder url) "Run by this machine itself: nothing you ask leaves it")
		((model-local? url) "On this machine: nothing you ask leaves it")
		((not (model-key-goes? url)) (cat "NOT on this machine, and can be read on its way: a key is not sent to " (model-host url)))
		((cat "NOT on this machine: what you ask and the files it reads go to " (model-host url))))))

(defun models-show (names)
	;so many of them, those with what is typed in their names first, each a button that puts it in the field
	(each (# (. %0 :sub)) (cat (. *models* :children)))
	(defq part (to-lower (typed *model*)) like (filter (# (found? (to-lower %0) part)) (if (empty? part) '() names))
		shown (cat like (filter (# (not (find %0 like))) names)))
	(each! (lambda (name)
			(def (defq button (Button)) :text name :border 0 :flow_flags (bit-mask +flow_flag_right +flow_flag_align_vcenter))
			(view-variant button :font :font_body)
			(. *models* :add_child (. button :connect (+ +event_model (!)))))
		(list shown) 0 (min (length shown) +models_most))
	(. *window* :fit))

(defun main ()
	(when (defq reply (child-said))
		(defq select (task-mboxes +select_size) running :t answer "")
		(bind '(url model key drafter) (model-settings))
		(. *url* :set_text url) (. *model* :set_text model) (. *key* :set_text key) (. *drafter* :set_text drafter)
		(where-show)
		(def *window* :tip_mbox (elem-get select +select_tip))
		(. *window* :open)
		(while running
			(defq msg (mail-read (elem-get select (defq idx (mail-select select)))))
			(cond
				((= idx +select_tip) (. *window* :tip msg))
				((= idx +select_models)
					(defq names (ifn (first (ifn (away-value msg) '(:nil))) '()))
					(. *status* :set_text (if (empty? names) "it did not answer" (str "it has " (length names) (if (= (length names) 1) " model" " models"))))
					(models-show names))
				((eql msg "") (setq running :nil))
				((or (= (defq id (getf msg +ev_msg_target_id)) +event_close) (= id +event_leave)
						(and (= (getf msg +ev_msg_type) +ev_type_key_down) (= (getf msg +ev_msg_key_scode) +sc_escape)))
					(setq running :nil))
				((= id +event_keep)
					(model-settings-keep (url-typed) (typed *model*) (typed *key*) (typed *drafter*))
					(setq running :nil answer "kept"))
				((= id +event_local)
					(. *url* :set_text +model_url) (. *model* :set_text "") (. *key* :set_text "")
					(where-show))
				((= id +event_find)
					(. *status* :set_text "asking it")
					(task-away "lib/agent/chat.inc" `(list (chat-models ,(url-typed) ,(typed *key*))) (elem-get select +select_models)))
				((within id +event_model)
					(. *model* :set_text (get :text (. *window* :find_id (getf msg +ev_msg_action_source_id)))))
				(:t (. *window* :event msg)
					(where-show))))
		(. *window* :close)
		(mail-send (slice reply 0 +net_id_size) answer)))
