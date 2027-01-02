(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/text/buffer.inc")
(import "lib/text/utf8.inc")
(import "lib/task/pipe.inc")

;our UI widgets
(import "./widgets.inc")

(enums +select 0
	(enum main tip pipe))

(bind '(+edit_font +edit_size) (font-info (get :font_terminal *env*)))
(defq +state_filename "terminal.tre" +line_wrap_len 120)

(defun input-poll ()
	(cond
		(*pipe*
			;active pipe running
			(. *pipe* :poll))
		(:t ;no active pipe running
			(mail-poll *select*))))

(defun input-select ()
	(cond
		(*pipe*
			;active pipe running
			(defq msg (. *pipe* :read))
			(cond
				((eql msg :t)
					;user select msg
					(defq msg (mail-read (elem-get *select* (defq idx (mail-select *select*))))))
				(:t ;pipe closed or pipe data
					(defq idx +select_pipe))))
		(:t ;no active pipe running
			(defq msg (mail-read (elem-get *select* (defq idx (mail-select *select*)))))))
	(list msg idx))

(defun refresh-display ()
	;load the vdu widgets with the text and selection
	(bind '(sx sy) (. *edit* :get_scroll))
	;the masks made again, the edit and all in it to be drawn again
	(.-> *edit* :underlay :dirty)
	;the lines in sight a cell a character, the cursor's place in its line too
	(bind '(cx cy &ignore) (. *edit* :get_cursor))
	(defq lines (.-> *edit* :get_buffer :get_buffer_lines) vdu (. *edit* :get_vdu_text)
		line (if (< cy (length lines)) (elem-get lines cy) ""))
	(. vdu :load (map! (const utf8-cells) (list lines) (min sy (length lines)) (min (length lines) (+ sy (second (. vdu :vdu_size)))))
		sx 0 (+ (length (utf8-cells (slice line 0 (min cx (length line))))) (max 0 (- cx (length line)))) (- cy sy)))

(defun refresh-sliders ()
	;set slider values
	(bind '(w h) (.-> *edit* :get_buffer :get_size))
	(bind '(sx sy) (. *edit* :get_scroll))
	(bind '(vw vh) (.-> *edit* :get_vdu_text :vdu_size))
	(defq smaxx (max 0 (- w vw -1)) smaxy (max 0 (- h vh))
		sx (clamp sx 0 smaxx) sy (clamp sy 0 smaxy))
	(def (. *xslider* :dirty) :maximum smaxx :portion vw :value sx)
	(def (. *yslider* :dirty) :maximum smaxy :portion vh :value sy)
	(. *edit* :set_scroll sx sy))

(defun refresh ()
	(if (or *key* (not (input-poll)))
		(progn
			;refresh display and ensure cursor is visible
			(setq *key* :nil *needs_refresh* :nil)
			(bind '(cx cy &ignore) (. *edit* :get_cursor))
			(bind '(sx sy) (. *edit* :get_scroll))
			(bind '(w h) (.-> *edit* :get_vdu_text :vdu_size))
			(if (< cx sx) (setq sx cx))
			(if (< cy sy) (setq sy cy))
			(if (>= cx (+ sx w)) (setq sx (- cx w -1)))
			(if (>= cy (+ sy h)) (setq sy (- cy h -1)))
			(. *edit* :set_scroll sx sy)
			(refresh-sliders) (refresh-display))
		(setq *needs_refresh* :t)))

(defun window-resize ()
	;layout the window and size the vdu to fit
	(bind '(w h) (. *edit* :max_size))
	(set *edit* :vdu_width w :vdu_height h)
	(. *edit* :constrain)
	(refresh-sliders) (refresh-display))

(defun vdu-resize (w h)
	;size the vdu and layout the window to fit
	(def *edit* :vdu_width w :vdu_height h :want_width w :want_height h)
	(. *window* :fit)
	(window-resize))

;import actions, bindings and app ui classes
(import "./actions.inc")

(defun main ()
	(defq *select* (task-mboxes +select_size)
		*cursor_x* 0 *cursor_y* 0 *running* :t *pipe* :nil
		*edit* (Terminal-edit) *key* :nil
		*meta_map* :nil *history_idx* (config-load) *needs_refresh* :nil)
	(. *edit* :set_select_color +argb_green6)
	(def *edit* :min_width +vdu_min_width :min_height +vdu_min_height
		:vdu_width +vdu_min_width :vdu_height +vdu_min_height
		:font (create-font +edit_font (page-scale +edit_size)))
	(. *edit_flow* :add_back *edit*)
	(def *window* :tip_mbox (elem-get *select* +select_tip))
	(.-> *window* (:connect +event_layout) :open)
	(window-resize)
	(action-insert (cat "ChrysaLisp Terminal" "\n" (kept-code-note) (config-note) (get :terminal_prompt *env*)))
	(defq *margin_x* *cursor_x*)
	(while *running*
		(and *needs_refresh* (not (input-poll)) (refresh))
		(bind '(*msg* idx) (input-select))
		(cond
			((= idx +select_pipe)
				;pipe event
				(cond
					((eql *msg* :nil)
						;pipe finished
						(. *pipe* :close)
						(setq *pipe* :nil *key* :t)
						(action-insert (cat "\n" (get :terminal_prompt *env*))))
					((action-insert *msg* +line_wrap_len)))
				(setq *margin_x* *cursor_x*))
			((= idx +select_tip)
				;tip time mail
				(. *window* :tip *msg*))
			((. *window* :dispatch *msg*))
			((. *window* :event *msg*))))
	;nobody is left to read what it says
	(if *pipe* (. *pipe* :abort))
	(config-save)
	(. *window* :close))
