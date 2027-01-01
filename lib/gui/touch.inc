;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fingers, for an app whose loop reads the mouse on a view of its own: one
; finger is the mouse, its left button down while it touches, and two are a
; pinch, for whatever the wheel does.
;
; A finger comes as a pointer event of its own, each touch with its own id,
; and only a widget's methods are given a mouse made of the first of them,
; (. window :event). A loop that asks for +ev_type_mouse hears none of it, so
; it passes each message through (touch-event) first.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "gui/lisp.inc")
(import "././math/vector.inc")

;module
(env-push)

;the fingers down, each (id place), the first to land first; and have there
;been two since the last time there were none, so what is left of a pinch as
;one is lifted is no drag; and the nearest two are taken as, pixels
(defq *touches* (list) *touch_pinch* :nil +touch_least 8d)

(defun touch-apart ()
	; (touch-apart) -> double
	;how far apart the first two fingers are
	(max +touch_least (vec-dist (second (first *touches*)) (second (second *touches*)))))

(defun touch-mouse (msg buttons)
	; (touch-mouse msg buttons) -> msg
	;a pointer's message as the mouse's
	(setf-> (str-alloc +ev_msg_mouse_size)
		(+ev_msg_type +ev_type_mouse)
		(+ev_msg_target_id (getf msg +ev_msg_target_id))
		(+ev_msg_mouse_buttons buttons)
		(+ev_msg_mouse_count 1)
		(+ev_msg_mouse_x (getf msg +ev_msg_pointer_x))
		(+ev_msg_mouse_y (getf msg +ev_msg_pointer_y))
		(+ev_msg_mouse_rx (getf msg +ev_msg_pointer_rx))
		(+ev_msg_mouse_ry (getf msg +ev_msg_pointer_ry))))

(defun touch-event (msg &optional pinched)
	; (touch-event msg [pinched]) -> msg
	;a message of the window's as the app's loop is to read it: a finger's, or
	;a pen's, as the mouse's, and any other as it is. The mouse is let go of
	;as a second finger lands, and then (pinched ratio) is called as the two
	;move, if there is a wheel it is to do the work of, over 1 the further apart
	;they go, till all are lifted
	(defq caller (penv) out msg)
	(when (= (getf msg +ev_msg_type) +ev_type_pointer)
		(defq id (getf msg +ev_msg_pointer_id) touching (/= (getf msg +ev_msg_pointer_contact) 0)
			at (doubles (n2d (getf msg +ev_msg_pointer_x)) (n2d (getf msg +ev_msg_pointer_y)))
			had (some (# (if (= (first %0) id) (!))) *touches*))
		(cond
			((and touching had)
				(defq was (and *touch_pinch* (> (length *touches*) 1) (touch-apart)))
				(elem-set *touches* had (list id at))
				(cond
					((not *touch_pinch*) (setq out (touch-mouse msg +button_left)))
					;the first two are the pinch, any more are not
					((and was pinched (< had 2))
						(defq ratio (/ (touch-apart) was))
						(callback pinched caller ratio))))
			(touching
				(push *touches* (list id at))
				(cond
					((= (length *touches*) 1) (setq out (touch-mouse msg +button_left)))
					((not *touch_pinch*) (setq *touch_pinch* :t out (touch-mouse msg 0)))))
			(had
				(setq *touches* (erase *touches* had (inc had)))
				(unless *touch_pinch* (setq out (touch-mouse msg 0)))
				(if (empty? *touches*) (setq *touch_pinch* :nil)))))
	out)

;module
(export-symbols '(touch-event *touches* *touch_pinch*))
(env-pop)
