;;;;;;;;;;;;;;
; title widget
;;;;;;;;;;;;;;

(import "././label/lisp.inc")

;module
(env-push)

(defun title-window (title)
	;the window a title is in
	(defq window (penv title))
	(until (def? :is_window window) (setq window (penv window)))
	window)

(defclass Title () (Label)
	; (Title) -> title

	(defmethod :mouse_down (event)
		; (. title :mouse_down event) -> title
		(defq ax (getf event +ev_msg_mouse_x) ay (getf event +ev_msg_mouse_y)
			window (title-window this))
		(bind '(x y) (. window :get_pos))
		(def this :drag_offx (- x ax) :drag_offy (- y ay))
		(if (bits? (getf event +ev_msg_mouse_buttons) +button_left)
			(. window :to_front)
			(. window :to_back))
		this)

	(defmethod :mouse_move (event)
		; (. title :mouse_move event) -> title
		(defq ax (getf event +ev_msg_mouse_x) ay (getf event +ev_msg_mouse_y)
			window (title-window this))
		(. window :move_dirty (+ ax (get :drag_offx this)) (+ ay (get :drag_offy this)))
		this))

;module
(export-classes '(Title))
(env-pop)
