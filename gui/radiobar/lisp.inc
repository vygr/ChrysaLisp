;;;;;;;;;;;;;;;;
; radiobar widget
;;;;;;;;;;;;;;;;

(import "././flow/lisp.inc")
(import "././button/lisp.inc")

(defclass Radiobar (symbols &optional mode) (Flow)
	; (Radiobar symbols [mode]) -> radiobar
	(def this :flow_flags +flow_right :mode mode)
	(setq symbols (map (# (if (num? %0) (num-to-utf8 %0) %0)) symbols))
	(each (# (def (defq button (Button)) :text %0)
			(. this :add_child (. button :connect (. this :get_id)))) symbols)

	(defmethod :add_button (symbol)
		; (. radiobar :add_button symbol) -> radiobar
		;a button more at its end, of a symbol's code or a text
		(def (defq button (Button)) :text (if (num? symbol) (num-to-utf8 symbol) symbol))
		(. this :add_child (. button :connect (. this :get_id))))

	(defmethod :remove_button (index)
		; (. radiobar :remove_button index) -> radiobar
		;the button at index taken out, those after it one place on
		(if (defq button (elem-get (. this :children) index)) (. button :sub))
		this)

	(defmethod :get_states ()
		; (. radiobar :get_states) -> states
		(map (# (if (def? :paper %0) :t)) (. this :children)))

	(defmethod :set_states (states)
		; (. radiobar :set_states states) -> this
		(defq radio_col (canvas-brighter (get :paper this)))
		(each (# (undef (. %0 :dirty) :paper)
				(if %1 (def %0 :paper radio_col)))
			(. this :children) states)
		this)

	(defmethod :set_selected (index)
		; (. radiobar :set_selected idx) -> this
		(defq radio_col (canvas-brighter (get :paper this)))
		(each (# (undef (. %0 :dirty) :paper)
				(if (= (!) index) (def %0 :paper radio_col)))
			(. this :children))
		this)

	(defmethod :get_selected ()
		; (. radiobar :get_selected) -> :nil | idx
		(some (# (if (def? :paper %0) (!))) (. this :children)))

	(defmethod :action (event)
		; (. radiobar :action event) -> radiobar
		(defq button (. this :find_id (getf event +ev_msg_action_source_id)))
		(if (get :mode this)
			;toggle mode
			(if (def? :paper (. button :dirty))
				(undef button :paper)
				(def button :paper (canvas-brighter (get :paper this))))
			;radio mode, this one selected and no other
			(. this :set_selected (find button (. this :children))))
		(. this :emit)))
