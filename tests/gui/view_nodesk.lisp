(report-header "GUI with no desktop: a view is laid out, marked as changed and asked for its glyphs on a node that has no GUI")

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/debug/loops.inc")

;A node with no GUI has views too: a test loads an app, a command lays out
;a page. Two things of a view stood on the GUI being there, and a node fell
;over, with no error, for want of them. The heap that the regions of views
;are cut from was made by the GUI as it started: it is made with the first
;view of a node, gui/view/class.vp. And a font made a texture of each glyph
;by a call to the driver: with no driver the pixels are left with no
;texture, gui/pixmap/class.vp.
;
;These are run where the tests are, a node that may or may not have a GUI.
;Each is right either way, what is tested is that it comes back

(assert-true "a font asked for the texture of a glyph gives one, or none where there is no GUI"
	(progn (font-sym-texture (get :font_editor *env*) 'A) :t))

;a Vdu, the block of docs/gui/widgets.md that a node with no GUI fell over at
(ui-window nd_window (:min_width 0 :min_height 0)
	(ui-flow _ (:flow_flags +flow_stack_fill)
		(ui-vdu nd_vdu (:vdu_width 16 :vdu_height 4 :ink +argb_green :font :font_editor))
		(ui-backdrop _ (:paper +argb_grey1 :style :plain))))
(bind '(nd_w nd_h) (. nd_vdu :pref_size))
(assert-list-eq "which is its characters by the size of one" (list nd_w nd_h)
	(progn (bind '(cw ch) (. nd_vdu :char_size)) (list (* 16 cw) (* 4 ch))))
(assert-list-eq "configured, its chars are the size it is asked for, or none are drawn"
	'(16 4) (getf-> nd_vdu (+vdu_width 0) (+vdu_height 0)))
(. nd_vdu :change 0 0 nd_w nd_h)
(assert-true "given that size, it is loaded with lines and marked as changed"
	(Vdu? (. nd_vdu :load '("This is line 1." "This is line 2." "This is line 3." "This is line 4.") 0 0 0 0)))

;a window laid out, and every view of it marked as changed, moved and marked again
(bind '(nd_w nd_h) (. nd_window :pref_size))
(. nd_window :change 0 0 nd_w nd_h)
(assert-true "a window is laid out at the size it wants, is marked as changed, all of it, and moved, and each view of it has a place"
	(and (> nd_w 0) (> nd_h 0) (View? (. nd_window :dirty)) (View? (. nd_window :change_dirty 10 20 nd_w nd_h))
		(every (# (bind '(w h) (. %0 :get_size)) (and (>= w 0) (>= h 0))) (. nd_window :flatten))))
;many views, made and let go, their regions go back to the heap
(times 200
	(ui-window nd_many () (ui-flow _ () (ui-button _ (:text "a")) (ui-button _ (:text "b"))))
	(bind '(w h) (. nd_many :pref_size))
	(.-> nd_many (:change 0 0 w h) :dirty))

;a text field whose text is set to a shorter one, and is then clicked past the end of what it showed
(ui-window nd_form () (ui-textfield nd_field (:clear_text "1024x768" :min_width 120)))
(bind '(w h) (. nd_form :pref_size))
(. nd_form :change 0 0 w h)
(. nd_field :set_text "557x415")
(defq nd_click (setf-> (str-alloc +ev_msg_mouse_size) (+ev_msg_type +ev_type_mouse) (+ev_msg_mouse_rx 110) (+ev_msg_mouse_ry 8) (+ev_msg_mouse_buttons +button_left)))
(assert-true "a text field given a shorter text, and clicked where the end of the longer was, does not throw, and its cursor is in the text it has"
	(progn (. nd_field :mouse_down nd_click) (. nd_field :mouse_move nd_click) (. nd_field :mouse_up nd_click) (<= (get :cursor nd_field) 7)))

;an app with no dispatch-action of its own has its actions called, and one that
;fails is told of, by action-failed, and the app goes on. Told here, so the
;error expected never reaches the terminal
(redefun action-failed (err) (push nd_told (str err)))
(defq nd_told (list) nd_acted 0 *event_map* (scatter (Fmap)
		7001 (lambda () (setq nd_acted (inc nd_acted)))
		7002 (lambda () (setq nd_acted (inc nd_acted)) (throw "this action fails, as it is meant to" 0)))
	nd_event (# (setf-> (str-alloc +ev_msg_mouse_size) (+ev_msg_type +ev_type_action) (+ev_msg_target_id %0))))
(assert-list-eq "an action is called, and is an event dealt with, one that fails is too, and no action of that id is not" '(:t 1 :t 2 :nil)
	(list (. nd_form :dispatch (nd_event 7001)) nd_acted (. nd_form :dispatch (nd_event 7002)) nd_acted (. nd_form :dispatch (nd_event 7003))))
(assert-list-eq "the one that failed told of, once, in its own words" '(:t 1)
	(list (if (found? (first nd_told) "this action fails, as it is meant to") :t) (length nd_told)))

;a view says the least it may be and what it would like. A window opens at what is
;wanted, and may be dragged down to the least
(ui-window nd_ww (:min_width 10)
	(ui-backdrop nd_wv (:min_width 32 :min_height 32 :want_width 400 :want_height 300))
	(ui-vdu nd_wd (:vdu_width 8 :vdu_height 2 :want_width 20)))
(bind '(nd_pw nd_ph) (. nd_ww :pref_size))
(bind '(nd_ww2 nd_wh) (. nd_ww :want_size))
(assert-true "what is wanted is more than the least" (and (> nd_ww2 nd_pw) (> nd_wh nd_ph)))
(assert-eq "a view that had no least has none" :nil (def? :min_width nd_wd))
(. nd_ww :want_size)
(assert-list-eq "and measuring what is wanted leaves it so" (list nd_pw nd_ph) (. nd_ww :get_constraint))
(bind '(nd_cw nd_ch) (. nd_wd :char_size))
(def nd_wv :want_width 0 :want_height 0)
(def nd_wd :want_width 40)
(bind '(nd_a &ignore) (. nd_ww :want_size))
(def nd_wd :want_width 41)
(bind '(nd_b &ignore) (. nd_ww :want_size))
(assert-eq "a vdu wants characters, not pixels" nd_cw (- nd_b nd_a))

;one for the middle of the desktop it is on, the least it may be, and again as
;that is sized
(defq nd_desk (View))
(def nd_desk :paper +argb_black)
(ui-window nd_mw ()
	(ui-backdrop _ (:min_width 100 :min_height 60)))
(. nd_desk :add_back nd_mw)
(bind '(nd_mx nd_my) (. nd_mw :pref_size))
(assert-list-eq "a window in the middle, and again as the desktop is sized" (map (lambda ((w h)) (list (/ (- w nd_mx) 2) (/ (- h nd_my) 2) nd_mx nd_my)) '((800 600) (1281 717)))
	(map (lambda ((w h)) (. nd_desk :change 0 0 w h) (. nd_mw :middle) (. nd_mw :get_bounds)) '((800 600) (1281 717))))
(. nd_mw :sub)

;a canvas has no paper, whatever is above it, as it is made by a form or not
(ui-window nd_cw (:paper +argb_white) (ui-canvas nd_c 8 8 1))
(assert-eq "a canvas has no paper" 0 (get :paper nd_c))

;a label given a new text fits it to it, the same text is nothing to do
(defq nd_laid 0)
(defclass Nd-label () (Label)
	(defmethod :layout ()
		(setq nd_laid (inc nd_laid))
		(.super this :layout)))
(ui-window nd_said () (ui-element nd_label (Nd-label) (:text "short" :min_width 300
			:flow_flags (bit-mask +flow_flag_right +flow_flag_align_vcenter))))
(bind '(w h) (. nd_said :pref_size))
(. nd_said :change 0 0 w h)
(bind '(nd_w &ignore) (. (get :label_text nd_label) :get_size))
(setq nd_laid 0)
(defq nd_same (. nd_label :set_text "a good deal longer than it was"))
(bind '(nd_w2 &ignore) (. (get :label_text nd_label) :get_size))
(assert-list-eq "a label's new text gives the label back, laid out for it once, and has the room" (list nd_label "a good deal longer than it was" 1 :t)
	(list nd_same (get :text nd_label) nd_laid (> nd_w2 nd_w)))
(assert-list-eq "the same text gives the label back, and is not laid out again" (list nd_label 1) (list (. nd_label :set_text "a good deal longer than it was") nd_laid))

;a window says how much of itself is solid each time it is laid out. One with
;no shadow is all solid, and has the flag that says so. Given a shadow again
;it is not, what is behind its shadow shows, and the flag has to go: it was
;left set, and a window that had been to no shadow and back left the old
;picture in its edge
(defun nd-solid? (window) (/= 0 (logand (. window :get_flags) +view_flag_opaque)))
(ui-window nd_win2 (:min_width 0 :min_height 0 :paper 0xffc0c0c0 :border_radius_window 0)
	(ui-backdrop _ (:paper +argb_grey1 :style :plain :min_width 100 :min_height 60)))
(bind '(nd_w nd_h) (. nd_win2 :pref_size))
(. nd_win2 :change 0 0 nd_w nd_h)
(defq nd_shadow (get :shadow nd_win2))
(defun nd-shadowed (shadow)
	; (nd-shadowed shadow) -> :t | :nil, solid with that shadow or not
	(def nd_win2 :shadow shadow)
	(nd-solid? (. nd_win2 :layout)))
(assert-list-eq "a window with its shadow taken away is all solid, with it put back it is not again" '(:t :nil) (map (const nd-shadowed) (list 0 nd_shadow)))

;a property of a view that holds itself or a view above it is a loop: the
;tree is never let go of, canvases and all, and stays in the node's memory
(defq nd_top (View) nd_mid (View) nd_low (View))
(.-> nd_top (:add_child nd_mid))
(. nd_mid :add_child nd_low)
(def nd_low :n 3 :sibling (View))
(assert-eq "a tree whose properties hold nothing above them has no loops" 0 (length (view-loops nd_top)))
(def nd_low :scroll nd_top :list (list 1 nd_mid))
(assert-eq "one that holds a view above it is a loop, by its key, and one in a list by the list and where in it"
	(str (list (list :nil 1) (list :t :scroll)))
	(str (sort (map (lambda ((v k)) (list (eql v nd_low) k)) (view-loops nd_top)) (lambda (a b) (cmp (str (second a)) (str (second b)))))))

;a view taken out of its parent comes back with the reference the parent
;had, and one taken out again, in no parent, does nothing: it is held as
;many times after as before. It was let go of each time, and a canvas and
;its texture were freed twice when a scroll took out a child its app had
(defq nd_parent (View) nd_child (View))
(. nd_parent :add_child nd_child)
(defq nd_held (getf nd_child +obj_count 0))
(. nd_child :sub)
(defq nd_after (getf nd_child +obj_count 0))
(times 3 (. nd_child :sub))
(assert-list-eq "taken out, held one less, by this alone, and taken out again and again, held the same" (list (dec nd_held) (dec nd_held)) (list nd_after (getf nd_child +obj_count 0)))
(undef (env) 'nd_parent 'nd_child 'nd_held 'nd_after)
(defq nd_up (View) nd_one (View) nd_two (View))
(.-> nd_up (:add_child nd_one) (:add_child nd_two))
(. nd_one :hide)
(assert-list-eq "one hidden is a child no more" (list nd_two) (. nd_up :children))
(. nd_up :add_child nd_one)
(defq nd_was (first (. nd_up :children)))
(. nd_was :to_back)
(assert-list-eq "one put at the back is the last of the two" (list 2 nd_was)
	(list (length (. nd_up :children)) (last (. nd_up :children))))
(undef (env) 'nd_up 'nd_one 'nd_two 'nd_was)
