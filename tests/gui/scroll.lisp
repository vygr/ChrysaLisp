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
(assert-list-eq "the slider along the bottom is as high as it asks, and the upright one as wide" '((200 12) 14)
	(list (. (get :hslider gs_scroll) :get_size) (first (. (get :vslider gs_scroll) :get_size))))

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
(assert-list-eq "a turn over a button is its scroll's, over the scroll itself, the scroll's, and with none round it, nobody's" (list gs_inner gs_inner :nil)
	(map (# (. %0 :wheel_view)) (list gs_button gs_inner gs_window)))
(. gs_inner :mouse_wheel (setf-> (str-alloc +ev_msg_wheel_size) (+ev_msg_type +ev_type_wheel)
	(+ev_msg_wheel_x 3) (+ev_msg_wheel_y 2)))
(assert-list-eq "across, which the inner one has no slider for, is handed on, and up and down is not"
	'((3 0)) (get :got gs_outer))

;a scroll sizes what it scrolls and is sized by it, as it is given: of a
;percentage of its child, the least it may be on a way it has no slider,
;what it would like on a way it has one
(defun gs-sized (flags w h)
	; (gs-sized flags w h) -> (scroll child)
	(defq scroll (Scroll flags) child (Backdrop))
	(def scroll :paper 0)
	(def child :min_width w :min_height h :paper 0)
	(list scroll child))
(defun gs-asks (scroll) (map (# (def? %0 scroll)) '(:min_width :want_width :min_height :want_height)))
(bind '(gs_up gs_long) (gs-sized +scroll_flag_vertical 300 900))
(def gs_up :fit_width 100 :fit_height 50)
(. gs_up :add_child gs_long)
(assert-list-eq "a scroll up and down is at least as wide as its child, of its own size, and would like half its height"
	'((300 :nil :nil 450) (300 900)) (list (gs-asks gs_up) (. gs_long :get_size)))
(bind '(gs_two gs_wide) (gs-sized +scroll_flag_both 400 100))
(def gs_two :fit_width 75)
(. gs_two :add_child gs_wide)
(defq gs_like (gs-asks gs_two))
(def gs_two :fit_min :t)
(. gs_two :fit)
(assert-list-eq "one both ways would like three quarters of its child's width, and is not held to it, unless told its fit is the least it may be"
	'((:nil 300) 300) (list (slice gs_like 0 2) (def? :min_width gs_two)))
(defq gs_mosts (map (# (def gs_two :fit_most %0) (. gs_two :fit) (def? :min_width gs_two)) '(120 300 500)))
(assert-list-eq "it is no wider than the most it is given, and as wide as its child has it if that is less" '(120 300 300) gs_mosts)
;what it scrolls fills it, at least the view less its slider, and the
;scroll is sized by what it scrolls alone, not by what it fills
(bind '(gs_fill gs_filler) (gs-sized +scroll_flag_vertical 100 50))
(def gs_fill :child_fill +scroll_flag_horizontal :fit_width 100)
(. gs_fill :add_child gs_filler)
(. gs_fill :change 0 0 400 300)
(bind '(gs_vw &ignore) (. gs_fill :view_size))
(assert-list-eq "what fills it is as wide as the view, less its slider, and its own height, and the scroll's least width is still its child's own"
	(list :t (list gs_vw 50) 100) (list (< 0 gs_vw 400) (. gs_filler :get_size) (def? :min_width gs_fill)))
(def gs_filler :min_width 1000)
(. gs_fill :place)
(defq gs_scrolled (. gs_filler :get_size))
(. gs_fill :layout)
(assert-list-eq "scrolled, nothing is sized, laid out, what is wider than the view is its own width" (list (list gs_vw 50) '(1000 50))
	(list gs_scrolled (. gs_filler :get_size)))

;a view 100 by 80, the sliders 14 and 12, over a page of 300 by 900. It goes
;no further than it must to show a thing: its far edge at the view's, or its
;near one if it was passed, and only the ways it is told
(defq gs_seen (Scroll +scroll_flag_both) gs_sheet (View) gs_far (View) gs_near (View))
(def gs_seen :paper 0) (def (get :vslider gs_seen) :min_width 14) (def (get :hslider gs_seen) :min_height 12)
(.-> gs_sheet (:set_bounds 0 0 300 900) (:add_child gs_far) (:add_child gs_near))
(. gs_far :set_bounds 150 400 20 10)
(. gs_near :set_bounds 10 20 20 10)
(. gs_seen :add_child gs_sheet)
(.-> gs_seen (:constrain :t) (:set_bounds 0 0 114 92) :place)
(defun gs-at () (map (# (get :value (get %0 gs_seen))) '(:hslider :vslider)))
(defun gs-put (h v) (def (get :hslider gs_seen) :value h) (def (get :vslider gs_seen) :value v)
	(. gs_seen :place) (gs-at))
(defun gs-show (h v view &optional flags) (gs-put h v) (. gs_seen :visible view flags) (gs-at))
(test-cases
	(gs-show 0 0 gs_far) '(70 330)
	(gs-show 100 350 gs_far) '(100 350)
	(gs-show 40 320 gs_far) '(70 330)
	(gs-show 160 405 gs_far) '(150 400)
	(gs-show 200 820 gs_near) '(10 20)
	(gs-show 0 0 gs_far +scroll_flag_vertical) '(0 330)
	(gs-show 0 0 gs_far +scroll_flag_horizontal) '(70 0)
	;never past either end, and a page that is less than the view does not move
	(gs-put 201 821) '(200 820)
	(gs-put -1 -1) '(0 0)
	(progn (. gs_seen :mouse_wheel (setf-> (str-alloc +ev_msg_wheel_size) (+ev_msg_type +ev_type_wheel)
		(+ev_msg_wheel_x 3) (+ev_msg_wheel_y -2))) (gs-at)) '(48 32)
	(progn (. gs_sheet :set_bounds 0 0 99 79) (gs-put 5 5)) '(0 0))

;what was moved is where the sliders say, and they say how much of it is seen
(. gs_sheet :set_bounds 0 0 300 900)
(gs-show 0 0 gs_far)
(test-cases
	(. gs_sheet :get_bounds) '(-70 -330 300 900)
	(. (get :hslider gs_seen) :get_bounds) '(0 80 100 12)
	(. (get :vslider gs_seen) :get_bounds) '(100 0 14 92)
	(map (# (get %0 (get :hslider gs_seen))) '(:portion :maximum)) '(100 200)
	(map (# (get %0 (get :vslider gs_seen))) '(:portion :maximum)) '(80 820)
	(. gs_seen :view_size) '(100 80)
	(progn (. gs_seen :set_bounds 0 0 5 6) (. gs_seen :view_size)) '(0 0))
;a page that is to fill it both ways, less than the view one way
(bind '(gs_both gs_page_both) (gs-sized +scroll_flag_vertical 500 50))
(def gs_both :child_fill +scroll_flag_both)
(. gs_both :add_child gs_page_both)
(. gs_both :change 0 0 400 300)
(assert-list-eq "filled up and down, and across no less than it is" '(500 300) (. gs_page_both :get_size))

;the mouse in a view, of a mouse event: its first pixel is, and one past its last is not
(defq gs_view (View))
(. gs_view :set_bounds 50 60 20 10)
(assert-list-eq "the mouse in a view, and out of it on each side" '(:t :t :nil :nil :nil :nil)
	(map (lambda ((x y)) (if (. gs_view :mouse_inside (setf-> (str-alloc +ev_msg_mouse_size)
			(+ev_msg_mouse_rx x) (+ev_msg_mouse_ry y))) :t))
		'((0 0) (19 9) (20 0) (0 10) (-1 0) (0 -1))))
