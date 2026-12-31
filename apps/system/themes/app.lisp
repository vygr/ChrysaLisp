(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")

;The theme of the desktop, chosen. A small window for each theme, drawn as
;it draws one, and a row for each of the symbol fonts, as any theme may have
;any symbols. Press one and every window that is open is drawn so, and it is
;what an app starts in from then on.

(defq *all_looks* (theme-looks)
	;the button of each look with its window, and of each symbol font
	*samples* (list) *symbols* (list)
	;some symbols to show a font by, and a size that no toolbar uses, so a
	;row keeps its own font when the rest of the desktop changes
	+show (apply (const cat) (map (const num-to-utf8) `(
				,+sym_undo ,+sym_redo ,+sym_cut ,+sym_copy ,+sym_paste ,+sym_save ,+sym_open
				,+sym_find ,+sym_play ,+sym_grid ,+sym_zoom_in ,+sym_delete)))
	+show_size 30 +columns 2
	+max_symbols (length +theme_symbols))

(enums +event +event_size
	(erange symbols +max_symbols)
	;a look each from here on
	(enum look))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Themes" (+sym_close) +event_close)
	(ui-grid *looks* (:grid_width +columns))
	(ui-grid *rows* (:grid_width 1)))

(defun sample-window (look)
	; (sample-window look) -> window
	;what most of a theme is seen by: a title, groups of buttons, a field
	(ui-root sample (Window) (:font :font_window :ink :ink_window :paper :paper_window
			:border :border_window :shadow :shadow_window)
		(ui-flow _ (:flow_flags +flow_down_fill)
			(ui-title-bar _ look (+sym_close +sym_max +sym_min) 0)
			(ui-tool-bar _ ()
				(ui-buttons (+sym_undo +sym_redo) 0)
				(ui-buttons (+sym_cut +sym_copy +sym_paste) 0))
			(ui-grid _ (:grid_width 2 :font :font_button)
				(ui-button _ (:text "Yes")) (ui-button _ (:text "No")))
			(ui-textfield _ (:hint_text "words"))))
	sample)

(defun sample-dress (holder look symbols)
	; (sample-dress holder look symbols)
	;all of a theme on the view its window is in, where it is found first
	(each (lambda ((key val)) (def holder key val)) (theme-props look (theme-file symbols)))
	(view-resolve holder))

(defun show-current ()
	;the ones the user has are lit, and each look has the symbols they have
	(bind '(look symbols) (theme-parts (theme-current (get :home *env*))))
	(each (lambda (name (button holder))
			(sample-dress holder name symbols)
			(def button :highlighted (eql name look)))
		*all_looks* *samples*)
	(each (lambda ((name &ignore) button)
			(def button :highlighted (eql name symbols)))
		+theme_symbols *symbols*))

(defun pick (look symbols)
	;it is kept, for what starts next, and the GUI tells what is open, this
	;window too, that then shows it, (action-theme)
	(defq name (theme-named look symbols))
	(theme-save (get :home *env*) name)
	(gui-theme-rpc name))

(defun main ()
	;each theme's window is in a button, that has every press on it
	(each (lambda (look)
			(defq holder (Flow) button (Button))
			(def holder :flow_flags +flow_down_fill)
			(. holder :add_child (sample-window look))
			(def button :text "" :flow_flags (bit-mask +flow_flag_down +flow_flag_align_hcenter +flow_flag_align_vcenter))
			(view-variant button :border :border_button)
			(. button :connect (+ +event_look (!)))
			(. button :add_child holder)
			(each (# (. %0 :set_flags 0 +view_flag_solid)) (. holder :flatten))
			(push *samples* (list button holder))
			(. *looks* :add_child button))
		*all_looks*)
	(each (lambda ((name symbols_file))
			(defq row (Flow) button (Button) strip (Label))
			(def row :flow_flags +flow_right_fill)
			(def button :text name :min_width 96)
			(view-variant button :font :font_button)
			(view-variant button :border :border_button)
			(def strip :text +show :font (create-font symbols_file +show_size) :border 0)
			(. button :connect (+ +event_symbols (!)))
			(push *symbols* button)
			(.-> row (:add_child button) (:add_child strip))
			(. *rows* :add_child row))
		+theme_symbols)
	(show-current)
	(. *window* :open)
	(defq id :t)
	(while id
		(defq msg (mail-read (task-mbox)) action (= (getf msg +ev_msg_type) +ev_type_action))
		(bind '(look symbols) (theme-parts (theme-current (get :home *env*))))
		(cond
			((= (setq id (getf msg +ev_msg_target_id)) +event_close)
				(setq id :nil))
			((and action (= id +event_theme))
				(show-current)
				(. *window* :event msg))
			((and action (within id +event_symbols))
				(pick look (first (elem-get +theme_symbols (- id +event_symbols)))))
			((and action (<= +event_look id (+ +event_look (length *all_looks*) -1)))
				(pick (elem-get *all_looks* (- id +event_look)) symbols))
			((. *window* :event msg))))
	(. *window* :close))
