(report-header "Fingers as the mouse and as a pinch, lib/gui/touch.inc")

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/gui/touch.inc")

;a finger's message, down or up, and what comes of it: a mouse's buttons and
;place, or :nil if it is no mouse's; and the ratios it was pinched by
(defq th_ratios (list))
(defun th-finger (id down x y)
	(defq out (touch-event (setf-> (str-alloc +ev_msg_pointer_size) (+ev_msg_type +ev_type_pointer) (+ev_msg_target_id 7)
			(+ev_msg_pointer_id id) (+ev_msg_pointer_contact down)
			(+ev_msg_pointer_x x) (+ev_msg_pointer_y y) (+ev_msg_pointer_rx x) (+ev_msg_pointer_ry y))
		(lambda (ratio) (push th_ratios (n2q ratio)))))
	(if (= (getf out +ev_msg_type) +ev_type_mouse)
		(list (getf out +ev_msg_mouse_buttons) (getf out +ev_msg_mouse_rx) (getf out +ev_msg_mouse_ry))))

(defq th_mouse (setf-> (str-alloc +ev_msg_mouse_size) (+ev_msg_type +ev_type_mouse) (+ev_msg_mouse_buttons +button_right)))
(assert-eq "a mouse's message is as it was" th_mouse (touch-event th_mouse (const (lambda (&)))))
(assert-eq "one finger is the mouse, its button down while it touches" "((1 10 20) (1 15 25) (0 15 25))"
	(str (list (th-finger 1 1 10 20) (th-finger 1 1 15 25) (th-finger 1 0 15 25))))
(assert-true "with no pinch" (empty? th_ratios))
(assert-eq "one that is only near is no mouse" :nil (th-finger 1 0 15 25))

(assert-eq "a second finger lets go of the mouse, and none of a pinch is the mouse's" "((1 0 0) (0 100 0) :nil :nil :nil)"
	(str (list (th-finger 2 1 0 0) (th-finger 3 1 100 0) (th-finger 3 1 200 0) (th-finger 2 1 100 0) (th-finger 9 1 500 500))))
(assert-list-eq "twice as far apart is 2, and half as far a half" '(2.0 0.5) th_ratios)
(th-finger 9 1 600 600)
(assert-eq "a third finger pinches nothing" 2 (length th_ratios))
(assert-eq "one lifted, what is left is no drag" "(:nil :nil :nil)" (str (list (th-finger 9 0 600 600) (th-finger 3 0 200 0) (th-finger 2 1 120 0))))
(assert-eq "and pinches nothing" 2 (length th_ratios))
(th-finger 2 0 120 0)
(assert-eq "all of them lifted, the next is the mouse again" "((1 5 5) (0 5 5))" (str (list (th-finger 4 1 5 5) (th-finger 4 0 5 5))))
