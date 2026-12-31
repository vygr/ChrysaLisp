(report-header "GUI spinner: its number has the room it wants, however its value was set")

(import "usr/env.inc")
(import "gui/lisp.inc")

;An app sets the value of a spinner itself, and lays it out: the number was
;drawn in the room of the one before, so 10 after 1 was cut short, as the
;label that holds it was no bigger and so was not laid out again

(ui-window sp_window ()
	(ui-spinner sp_spinner (:value 1 :minimum 1 :maximum 10)))
(bind '(sp_w sp_h) (. sp_spinner :pref_size))
(. sp_spinner :change 0 0 sp_w sp_h)
(defq sp_text (get :label_text (get :value_label sp_spinner)))
(assert-list-eq "its text is what it was set to, wider, then less, with room for all of it" (map (# (list %0 (first (font-glyph-bounds (get :font sp_text) %0)))) '("10" "1"))
	(map (lambda (value)
			(def sp_spinner :value value)
			(. sp_spinner :layout)
			(list (get :text (get :value_label sp_spinner)) (first (. sp_text :get_size))))
		'(10 1)))
(assert-list-eq "and the spinner wants no more room than it did" (list sp_w sp_h) (. sp_spinner :pref_size))

;beside the buttons of a bar, in a theme with a pad and a gap as in one with none
(ui-window sp_row (:border_gap 2 :border_pad 6 :border_radius 6)
	(ui-tool-bar sp_bar () (ui-buttons (+sym_undo) 1))
	(ui-spinner sp_low (:value 1 :minimum 1 :maximum 10)))
(. sp_row :pref_size)
(assert-true "a spinner is no taller than a button of a bar" (<= (second (. sp_low :get_constraint)) (second (. sp_bar :get_constraint))))
