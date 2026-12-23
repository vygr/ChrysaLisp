(report-header "Esc as the button that runs and holds an app, lib/events/escape.inc")

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/consts/scodes.inc")
(import "lib/events/escape.inc")

(ui-window *window* ()
	(ui-textfield hk_name (:clear_text ""))
	(ui-button hk_button (:text "go")))

(defun hk-msg (type scode id)
	(setf-> (str-alloc +ev_msg_key_size) (+ev_msg_target_id id) (+ev_msg_type type) (+ev_msg_key_scode scode)))
(defun hk-key (type scode &optional id)
	(view-event (hk-msg type scode (ifn id 7)) 99))
(assert-list-eq "Esc is the button once a press, its repeats and its let go are not" '(99 7 7 7 99)
	(map (# (hk-key %0 +sc_escape)) (list +ev_type_key_down +ev_type_key_down +ev_type_key_down +ev_type_key_up +ev_type_key_down)))
(assert-eq "another key is what it was" 7 (hk-key +ev_type_key_down +sc_w))
(assert-eq "and so is the pointer" 7 (view-event (setf-> (str-alloc +ev_msg_mouse_size) (+ev_msg_target_id 7) (+ev_msg_type +ev_type_mouse)) 99))

;what is typed in a text field is the field's
(defq hk_field (. hk_name :get_id) hk_other (. hk_button :get_id))
(hk-key +ev_type_key_up +sc_escape)
(assert-eq "Esc typed in a text field is the field's" hk_field (hk-key +ev_type_key_down +sc_escape hk_field))
(hk-key +ev_type_key_up +sc_escape hk_field)
(assert-eq "and on another view it is the button" 99 (hk-key +ev_type_key_down +sc_escape hk_other))
(assert-list-eq "a key of the field is typing, pressed or let go, one of another view is not" '(:t :t :nil :nil)
	(list (. *window* :typing (hk-msg +ev_type_key_down +sc_b hk_field)) (. *window* :typing (hk-msg +ev_type_key_up +sc_b hk_field))
		(. *window* :typing (hk-msg +ev_type_key_down +sc_b hk_other)) (. *window* :typing (hk-msg +ev_type_key_down +sc_b 7))))
(assert-eq "nor is the pointer on the field" :nil
	(. *window* :typing (setf-> (str-alloc +ev_msg_mouse_size) (+ev_msg_target_id hk_field) (+ev_msg_type +ev_type_mouse))))
