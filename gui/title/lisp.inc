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

	;its bar is one group, it and its window's buttons
	(defmethod :groups () :t)

	(defmethod :draw ()
		; (. title :draw) -> title
		(ifn (and (> (ifn (get :border_radius this) 0) 0) (defq face (get :paper_bar_title this)))
			(.super this :draw)
			(bind '(w h) (. this :get_size))
			(defq gap (ifn (get :border_gap this) 0) location (ifn (def? :location this) +flag_location_all)
				l (if (bits? location +flag_location_left) gap 0) r (if (bits? location +flag_location_right) gap 0))
			(. this :ctx_skin :border_skin_title 0 (get :border_radius this) face l gap (- w l r) (- h gap gap) location)))

	(defmethod :solid ()
		; (. title :solid) -> :t | :nil
		(unless (and (> (ifn (get :border_radius this) 0) 0) (get :paper_bar_title this))
			(.super this :solid)))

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
