(report-header "GUI button: drawn brighter by its :highlighted, by itself, in a toolbar and in a radio bar")

(import "usr/env.inc")
(import "gui/lisp.inc")

(ui-window bt_window (:highlighted :t)
	(ui-button bt_one (:text "one"))
	(ui-tool-bar bt_tools ()
		(ui-buttons ("a" "b" "c") 1))
	(ui-radio-bar bt_radio ("a" "b" "c"))
	(ui-toggle-bar bt_toggle ("a" "b" "c")))
(defq bt-lit (lambda (bar) (map (# (get :highlighted %0)) (. bar :children)))
	;a press of a button of a bar, as the GUI tells the bar of it
	bt-press (lambda (bar which) (. bar :action (setf-> (str-alloc +ev_msg_action_size)
		(+ev_msg_action_source_id (. (elem-get (. bar :children) which) :get_id))))))

(defq bt_paper (get :paper bt_one) bt_made (get :highlighted bt_one))
(def bt_one :highlighted :t)
(assert-list-eq "one is not lit as it is made, whatever is round it, nor is its paper changed as it is" (list :nil bt_paper) (list bt_made (get :paper bt_one)))

(. bt_tools :set_states '(:t :nil :t))
(defq bt_first (bt-lit bt_tools))
(. bt_tools :set_states '(:nil :t :nil))
(assert-list-eq "a toolbar's are lit by their states, and by others" '((:t :nil :t) (:nil :t :nil)) (list bt_first (bt-lit bt_tools)))

(. bt_radio :set_selected 1)
(assert-list-eq "a radio bar has the one" '(:nil :t :nil) (. bt_radio :get_states))
(. bt_toggle :set_states '(:t :nil :t))
(assert-list-eq "a toggle bar any of them, its buttons lit so" '((:t :nil :t) (:t :nil :t)) (list (. bt_toggle :get_states) (bt-lit bt_toggle)))
(bt-press bt_toggle 0)
(bt-press bt_toggle 1)
(assert-list-eq "a press is one of them on, or off again" '(:nil :t :t) (bt-lit bt_toggle))
(bt-press bt_radio 2)
(assert-list-eq "and of a radio bar's, that one and no other" '(:nil :nil :t) (bt-lit bt_radio))

;pressed as a hand does it, 40 by 20 with an edge of 3: it tells who it is
;connected to as it comes up, and only if the mouse is on it then
(import "./ctx/draws.inc")
(defclass Bt-told () (Button)
	(def this :told 0)
	(defmethod :emit () (def this :told (inc (get :told this))) this))
(defun bt-mouse (x y) (setf-> (str-alloc +ev_msg_mouse_size) (+ev_msg_mouse_rx x) (+ev_msg_mouse_ry y)))
(defq bt_paper 0xff808080)
;square, whatever theme it is run in
(ui-window bt_round (:border_radius 0 :border_gap 0 :border_pad 0)
	(ui-element bt_told (Bt-told) (:text "one" :flow_flags (bit-mask +flow_flag_align_vcenter +flow_flag_align_hcenter)
		:paper bt_paper :border 3)))
(.-> bt_told (:constrain :t) (:set_bounds 0 0 40 20) :layout)
(defun bt-is ()
	; (bt-is) -> (state told bounds)
	;which way it is, how often it has told, and where its words are
	(list (get :state bt_told) (get :told bt_told) (. (get :label_flow bt_told) :get_bounds)))
(defq bt_up '(3 3 34 14) bt_down '(6 6 34 14))
(assert-list-eq "down and up on it, it tells the once, its words down and to the right while it is down"
	(list (list 1 0 bt_up) (list -1 0 bt_down) (list 1 1 bt_up))
	(list (bt-is) (progn (. bt_told :mouse_down (bt-mouse 5 5)) (bt-is))
		(progn (. bt_told :mouse_up (bt-mouse 5 5)) (bt-is))))
(. bt_told :mouse_down (bt-mouse 5 5))
(assert-list-eq "dragged off it is up, back on it is down, to its last pixel, and let go of off it, it does not tell"
	(list (list 1 1 bt_up) (list -1 1 bt_down) (list 1 1 bt_up) (list 1 1 bt_up))
	(cat (map (lambda ((x y)) (. bt_told :mouse_move (bt-mouse x y)) (bt-is)) '((40 5) (39 19) (5 -1)))
		(list (progn (. bt_told :mouse_up (bt-mouse 5 -1)) (bt-is)))))
;its face, then the first of its edges: bright at the top as it stands,
;dark as it is down
(defun bt-colors (state lit)
	; (bt-colors state lit) -> (face edge)
	(def bt_told :state state :highlighted lit)
	(slice (map (const second) (filter (# (eql (first %0) :color)) (draws-of bt_told))) 0 2))
(defq bt_lit (canvas-brighter bt_paper))
(assert-list-eq "it stands up, is sunk while it is down, and is brighter, its edges too, if lit"
	(list (list bt_paper (canvas-tint bt_paper)) (list bt_paper (canvas-shade bt_paper)) (list bt_lit (canvas-tint bt_lit)))
	(list (bt-colors 1 :nil) (bt-colors -1 :nil) (bt-colors 1 :t)))

;what is round has a pad in it, and there is room asked for that and the words
(ui-window bt_pads (:border_radius 6 :border_gap 2 :border_pad 6)
	(ui-element bt_padded (Button) (:text "one")))
(defun bt-room (border paper)
	; (bt-room border paper) -> :t | :nil
	;are its words given all the width they are, at the size it asks for
	(def bt_padded :border border :paper paper :paper_bar bt_paper)
	(. bt_padded :constrain :t)
	(bind '(w h) (. bt_padded :pref_size))
	(.-> bt_padded (:set_bounds 0 0 w h) :layout)
	(>= (first (. (get :label_flow bt_padded) :get_size)) (first (. (get :label_text bt_padded) :get_constraint))))
(assert-list-eq "with an edge or none, a paper or none, its words have the room they need" '(:t :t :t :t)
	(list (bt-room 1 bt_paper) (bt-room 0 bt_paper) (bt-room 1 0) (bt-room 0 0)))
