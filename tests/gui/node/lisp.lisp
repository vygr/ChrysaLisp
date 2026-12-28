(report-header "Node: a text pressed as a button is, let go of out of it for nothing")
;nothing before it, so what it needs and does not import is an error here
(import "gui/node/lisp.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")

;one that counts what it tells of
(defclass Nd-told () (Node)
	(def this :told 0)
	(defmethod :emit ()
		(def this :told (inc (get :told this)))
		this))
(ui-window nd_window (:paper 0xff112233)
	(ui-element nd_node (Nd-told) (:text "a node")))
(assert-list-eq "it has no paper of its own, a text has" '(:nil 0) (list (def? :paper nd_node) (def? :paper (Text))))
(assert-eq "but what is behind it" 0xff112233 (get :paper nd_node))

(. nd_node :set_bounds 5 5 20 10)
(defun nd-does (&rest events)
	; (nd-does [event ...]) -> ((state told) ...)
	;the state of it and what it has told of after each event, in or out of it
	(map (lambda ((method x))
			((.? nd_node method) nd_node method (setf-> (str-alloc +ev_msg_mouse_size)
				(+ev_msg_type +ev_type_mouse) (+ev_msg_mouse_rx x) (+ev_msg_mouse_ry 3)
				(+ev_msg_mouse_buttons +button_left)))
			(list (get :state nd_node) (get :told nd_node)))
		events))

(assert-list-eq "pressed and let go of, it tells of it the once, as it is let go"
	(list (list +text_state_pressed 0) (list 0 1)) (nd-does '(:mouse_down 0) '(:mouse_up 0)))
(assert-list-eq "dragged out it is not pressed, and let go of there it tells of nothing"
	(list (list +text_state_pressed 1) (list 0 1) (list 0 1)) (nd-does '(:mouse_down 0) '(:mouse_move 20) '(:mouse_up 20)))
(assert-list-eq "dragged out and in again it is"
	(list (list +text_state_pressed 1) (list 0 1) (list +text_state_pressed 1) (list 0 2))
	(nd-does '(:mouse_down 19) '(:mouse_move -1) '(:mouse_move 19) '(:mouse_up 19)))
(def nd_node :state +text_state_selected)
(assert-list-eq "one that is selected stays so"
	(list (list (bit-mask +text_state_selected +text_state_pressed) 2) (list +text_state_selected 3))
	(nd-does '(:mouse_down 0) '(:mouse_up 0)))
