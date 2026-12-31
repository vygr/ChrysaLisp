(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/task/cmd.inc")
(import "lib/text/document.inc")
(import "service/lock/app.inc")
(import "lib/files/config.inc")

;our UI widgets and events
(import "./widgets.inc")

(enums +select 0
	(enum main tip embedded))

;the documents of the Docs app: the folder they are under, and what they
;end with. The tree at the left is these, a search is of these, and a link
;is followed only to one of these. Change them here and all three follow.
;The kinds are a list, and a + constant is put in place of its name as the
;code is read, so it is quoted twice, as the Editor's +file_types is.
;Quoted once, the list is put there bare and is run as a call
(defq +doc_root "docs" +doc_types ''(".md"))

(defq +margin_width (* 8 3)
	+doc_font (first (font-info (get :font_window *env*)))
	+doc_font_bold (cat (first (split (first (font-info (get :font_window *env*))) "-")) "-Bold.ctf")
	+doc_font_italic (cat (first (split (first (font-info (get :font_window *env*))) "-")) "-Italic.ctf")
	+doc_font_bold_italic (cat (first (split (first (font-info (get :font_window *env*))) "-")) "-BoldItalic.ctf")
	+terminal_font (first (font-info (get :font_terminal *env*))) +symbol_font (first (font-info (get :font_symbol *env*)))
	+config_version 100 +config_file (cat (get :home *env*) "docs.tre"))

(defun config-default ()
	(scatter (Emap) :version +config_version :zoom 1.0))

(defun config-load ()
	(setq *config* (config-kept +config_file +config_version (config-default)))
	(def *window* :zoom (. *config* :find :zoom)))

(defun config-save ()
	(config-keep +config_file (scatter *config* :zoom (get :zoom *window*))))

;lisp handler environment and embedded enum override ! The events of an app
;shown in a page are all 0, so it does nothing. Any other set is as it is
;written, the libraries the app loads count by theirs
(defq true-enums enums)
(redefmacro enums (name base &rest lines)
	; (enums name base [(enum field ...)] ...)
	(ifn (eql name '+event) (cat (list 'true-enums name base) lines)
		(defq syms (list) values (list))
		(each (# (each! (#
						(push syms (sym (cat name "_" %0)))
						(push values 0))
					(list %0) 1)) lines)
		(push syms (sym (cat name "_size")))
		(push values 0)
		(static-qq (bind ',syms ',values))))

((# (def (penv) '*handler_env* (env))
		(def *handler_env* 'enums enums)))

(defun handler-func (state)
	(unless (defq handler (. handlers :find state))
		(defq module (cat (const (cat *app_root* "handlers/")) (rest state) ".inc"))
		(with-read-lock module
			(repl (file-stream module) module))
		(. handlers :insert state handler))
	handler)

(defun page-add (page view)
	; (page-add page view) -> page
	;put on the page, and if it is wider, in a scroll as wide as the page. It
	;is on it as it is measured, as what it does not set it finds there
	(. page :add_child view)
	(defq width (get :min_width page))
	(when (> (first (. view :pref_size)) width)
		(def (defq scroll (Scroll +scroll_flag_horizontal)) :min_width width :fit_height 100)
		(. page :add_child scroll)
		(. scroll :add_child view))
	page)

(defun state-failed (state line)
	; (state-failed state line) -> state
	;what comes after a line that went wrong: the rest of its block is gone
	;over, so the end of it is not taken for the start of another
	(if (eql (eql state :text) (if (match? line "^\\s*```") :t)) :skip :text))

(defun populate-page (file)
	(setq *last_widget* :nil)
	(when file
		;min width of an 80 column terminal !
		(def (defq vdu (Vdu))
			:font (create-font +terminal_font (page-scale 16))
			:vdu_width 80 :vdu_height 1)
		(ui-root page_flow (Flow) (:flow_flags +flow_right_fill
				:font (create-font +doc_font (page-scale 18))
				:filled :paper_page :paper :paper_page :ink :ink_page)
			(ui-label _ (:min_width +margin_width))
			(ui-flow page (:flow_flags +flow_down_fill
					:font_bold (create-font +doc_font_bold (page-scale 18))
					:font_italic (create-font +doc_font_italic (page-scale 18))
					:font_bold_italic (create-font +doc_font_bold_italic (page-scale 18))
					:font_terminal (create-font +terminal_font (page-scale 18))
					:font_symbol (create-font +symbol_font (page-scale 24))
					:font_terminal_small (get :font vdu)
					:min_width (first (. vdu :pref_size))))
			(ui-label _ (:min_width +margin_width)))
		;on the user's root till it is shown, for what is measured on it
		(. (env-root) :add_back page_flow)
		(defq state :text)
		(with-read-lock file
			(lines! (lambda (line)
					(task-slice)
					(catch (setq state ((handler-func state)
								state page (trim-end line "\r")))
						(progn (prin %0) (print) (setq state (state-failed state line)) :t))
					:nil)
				(file-stream file)))
		(catch ((handler-func state) state page "```")
			(progn (prin %0) (print) (setq state :text) :t))
		(setq *search_widgets*
				(reduce (# (cat %0 (. %1 :get_search_widgets)))
					(filter (const Md?) (. page :children)) (list)))
		(def (get :vslider *page_scroll*)
			:value (if (defq pos (. scroll_pos :find file)) pos 0))
		(.-> *page_scroll* (:add_child page_flow) :layout)
		(.-> *doc_flow* :layout :dirty_all)))

;import actions
(import "./actions.inc")

(defun main ()
	(defq select (task-mboxes +select_size) handlers (Emap) syntax (Syntax)
		scroll_pos (Fmap) *running* :t *config* :nil *current_file* (cat +doc_root "/ai_digest/summary.md")
		*regexp* :nil *whole_words* :nil *ignore_case* :nil *last_key* "" *last_files* (list)
		*history* (list) *history_idx* -1
		*last_widget* :nil *search_widgets* (list) *mem_stream* :nil)
	(.-> *file_selector* (:populate +doc_root +doc_types) :pref_size)
	(def *window* :tip_mbox (elem-get select +select_tip))
	(config-load)
	(def *page_scroll* :want_height 800)
	;pictures are shared by every reader on the node, from a cache. One
	;that no reader is showing is let go of here, so a picture that was
	;drawn again since, a diagram of make docs, is read again
	(canvas-flush)
	(populate-page *current_file*)
	(. *file_selector* :select_node *current_file*)
	(setq *history* (list *current_file*) *history_idx* 0)
	(. *window* :open)
	(while *running*
		(defq *msg* (mail-read (elem-get select (defq idx (mail-select select)))))
		(cond
			((= idx +select_tip)
				;tip event
				(. *window* :tip *msg*))
			((= idx +select_embedded)
				;embedded event, only process internal events, not actions
				;and don't allow window events, but the wheel, which moves no
				;window: over a title or border it goes up to the page's scroll
				(when (neg? (defq id (getf *msg* +ev_msg_target_id)))
					(defq view (. *window* :find_id id))
					(if (or (= (getf *msg* +ev_msg_type) +ev_type_wheel)
							(nor (Window? view) (Title? view)))
						(. *window* :event *msg*))))
			;must be +select_main
			((. *window* :dispatch *msg*))
			(:t (. *window* :event *msg*)
				;save scroll position
				(. scroll_pos :insert *current_file* (get :value (get :vslider *page_scroll*))))))
	(undef (penv) '*handler_env*)
	(config-save)
	(. *window* :close))
