(report-header "Scroll: its sliders have the room they ask for")

(import "usr/env.inc")
(import "gui/lisp.inc")

;a slider wider than it is high, and one higher than it is wide, so that the
;width of one is not taken for the height of it
(defq gs_scroll (Scroll +scroll_flag_both))
(def (get :vslider gs_scroll) :min_width 14 :min_height 30)
(def (get :hslider gs_scroll) :min_width 40 :min_height 12)
(def gs_scroll :min_width 100 :min_height 80 :paper +argb_white :ink +argb_black)
(. gs_scroll :constrain :t)
(assert-list-eq "it is as wide as what it shows and the upright slider, as high as that and the other"
	'(114 92) (. gs_scroll :constraint))
(. gs_scroll :set_bounds 0 0 214 192)
(. gs_scroll :layout)
(assert-list-eq "the slider along the bottom is as high as it asks" '(200 12) (. (get :hslider gs_scroll) :get_size))
(assert-eq "and the upright one as wide" 14 (first (. (get :vslider gs_scroll) :get_size)))

;what takes a turn of the wheel: the nearest up that has a use for it. A
;scroll of one way hands the other on to the one it is in
(defclass Gs-outer () (Flow)
	(def this :got (list))
	(defmethod :mouse_wheel (event)
		(push (get :got this) (list (getf event +ev_msg_wheel_x) (getf event +ev_msg_wheel_y)))
		this))
(ui-window gs_window ()
	(ui-element gs_outer (Gs-outer) ()
		(ui-scroll gs_inner +scroll_flag_vertical ()
			(ui-flow gs_page (:min_width 300 :min_height 300)
				(ui-button gs_button (:text "in it"))))))
(assert-eq "a turn over a button is its scroll's" (. gs_inner :get_id) (. (. gs_button :wheel_view) :get_id))
(assert-eq "over the scroll itself, the scroll's" (. gs_inner :get_id) (. (. gs_inner :wheel_view) :get_id))
(assert-eq "and with none round it, nobody's" :nil (. gs_window :wheel_view))
(. gs_inner :mouse_wheel (setf-> (str-alloc +ev_msg_wheel_size) (+ev_msg_type +ev_type_wheel)
	(+ev_msg_wheel_x 3) (+ev_msg_wheel_y 2)))
(assert-list-eq "across, which the inner one has no slider for, is handed on, and up and down is not"
	'((3 0)) (get :got gs_outer))

;the mouse in a view, of a mouse event: its first pixel is, and one past its last is not
(defq gs_view (View))
(. gs_view :set_bounds 50 60 20 10)
(assert-list-eq "the mouse in a view, and out of it on each side" '(:t :t :nil :nil :nil :nil)
	(map (lambda ((x y)) (if (. gs_view :mouse_inside (setf-> (str-alloc +ev_msg_mouse_size)
			(+ev_msg_mouse_rx x) (+ev_msg_mouse_ry y))) :t))
		'((0 0) (19 9) (20 0) (0 10) (-1 0) (0 -1))))
