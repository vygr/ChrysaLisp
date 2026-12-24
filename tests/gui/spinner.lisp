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
(each (lambda (value)
		(def sp_spinner :value value)
		(. sp_spinner :layout)
		(assert-eq (cat "its text is what it was set to, " (str value)) (str value) (get :text (get :value_label sp_spinner)))
		(assert-list-eq (cat "with room for all of it, " (str value))
			(font-glyph-bounds (get :font sp_text) (str value)) (. sp_text :get_size)))
	'(1 9 10 1))
(assert-list-eq "and the spinner wants no more room than it did" (list sp_w sp_h) (. sp_spinner :pref_size))
