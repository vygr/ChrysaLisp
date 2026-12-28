(report-header "GUI service: a window found by its title, what is where, what is in it, and who is told to close")
;The service is not run here, nor its file imported: that is a desktop, and
;puts what the apps share in the environment of the node. What it answers a
;grab, a tree, a locate and an at with is read out of the file, each
;function as it is written there, and called on a screen of this task's own
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "service/gui/actions.inc")
(import "lib/text/searching.inc")
(import "lib/collections/tree.inc")

(defq ai_wants '(mouse-type close-app window-title find-window view-asked widget-tree locate window-at +mouse_type) ai_had (list)
	ai_stream (file-stream "service/gui/app_impl.lisp"))
(while (defq ai_form (first (read ai_stream)))
	(when (and (find (first ai_form) '(defun enums)) (find (second ai_form) ai_wants))
		(push ai_had (second ai_form))
		(eval (macrobind ai_form))))
(defun ai-do (name &rest args)
	; (ai-do name [arg ...]) -> val
	;one of them called
	(apply (get name) args))
(assert-eq "all it is asked with is there" (length ai_wants) (length ai_had))

;two windows, the second over a part of the first, and a mouse
(defq ai_mbox (mail-mbox) *screen* (View) *mouse* (View) *mouse_x* 0 *mouse_y* 0 *mouse_buttons* 0
	*old_mouse_x* -1 *old_mouse_y* -1 *mouse_type* +mouse_type_arrow)
(. *screen* :set_bounds 0 0 400 300)
(ui-window ai_under (:min_width 200 :min_height 100)
	(ui-title-bar _ "Under it" (+sym_close) 100)
	(ui-label ai_label (:text "a label")))
(ui-window ai_over (:min_width 100 :min_height 100)
	(ui-title-bar _ "Over it" () 100)
	(ui-slider ai_slider))
(ui-window ai_plain () (ui-label _ (:text "no title")))
(each (lambda (window x y)
		(bind '(w h) (. window :pref_size))
		(. window :change x y w h)
		(. window :set_owner ai_mbox)
		(. *screen* :add_front window))
	(list ai_plain ai_under ai_over) '(0 20 120) '(250 30 50))
(. *mouse* :set_flags 0 +view_flag_solid)
(. *screen* :add_front *mouse*)

(assert-list-eq "a window's title, none if it has none" '("Under it" "Over it" :nil) (map (# (ai-do 'window-title %0)) (list ai_under ai_over ai_plain)))
(assert-true "found by a part of its title"
	(every (# (eql (ai-do 'find-window %0) %1)) '("Under" "Over" "Neither") (list ai_under ai_over :nil)))
(assert-eq "the first in front of two that have it" ai_over (ai-do 'find-window "er it"))
(assert-eq "of no title is the screen" *screen* (ai-do 'find-window ""))
(assert-eq "a view in one, by a property" ai_label (ai-do 'view-asked "Under" "text" "a label"))
(assert-list-eq "or why there is none" (list "no text of a lable in it" "no window of that title")
	(list (ai-do 'view-asked "Under" "text" "a lable") (ai-do 'view-asked "None" "text" "a label")))

(defun ai-ask (name &rest args) (ai-do name (str args)))
(assert-list-eq "the window at a place, the one in front there" '("Under it" "Over it" "Over it" "" "")
	(map (lambda ((x y)) (ai-ask 'window-at x y)) '((30 60) (130 60) (130 100) (390 10) (10 270))))

;where a view is, and what of it is on the screen
(defun ai-where (title key value) (first (read (string-stream (ai-ask 'locate title key value :nil)))))
(bind '(ai_w ai_h) (. ai_under :get_size))
(assert-list-eq "a window all on the screen is all seen" (list 20 30 ai_w ai_h 20 30 ai_w ai_h) (ai-where "Under" "" ""))
(assert-list-eq "the screen is all of it" '(0 0 400 300 0 0 400 300) (ai-where "" "" ""))
(. ai_under :set_bounds -15 -5 ai_w ai_h)
(assert-list-eq "one off its corner is seen but for that" (list -15 -5 ai_w ai_h 0 0 (- ai_w 15) (- ai_h 5)) (ai-where "Under" "" ""))
(bind '(ai_x ai_y ai_lw ai_lh) (. ai_under :get_relative ai_label))
(assert-list-eq "a view in it is from the window's place" (list (- ai_x 15) (- ai_y 5) ai_lw ai_lh) (slice (ai-where "Under" "text" "a label") 0 4))
(. ai_under :set_bounds 500 30 ai_w ai_h)
(assert-list-eq "off the screen, it and what is in it are out of sight" '("it is out of sight" "text of a label is out of sight")
	(list (ai-ask 'locate "Under" "" "" :nil) (ai-ask 'locate "Under" "text" "a label" :nil)))
(assert-eq "and none of that title is said to be" "no window of that title" (ai-ask 'locate "None" "" "" :nil))
(. ai_under :set_bounds 20 30 ai_w ai_h)
(ai-ask 'locate "Under" "" "" :t)
(assert-eq "asked for in front, it is" "Under it" (ai-ask 'window-at 130 60))

(defq ai_tree (tree-load (string-stream (ai-ask 'widget-tree "Under" "text" "a label" -1 '(:text)))))
(assert-list-eq "the tree of a view in one" '(:Label "a label" :nil) (map (# (. ai_tree :find %0)) '(:type :text :flow_flags)))
(assert-eq "or why there is none" "no window of that title" (ai-ask 'widget-tree "None" "" "" -1 '()))

;the picture of the mouse, by what it is on
(defun ai-mouse (view x y)
	(setq *mouse_x* x *mouse_y* y)
	(ai-do 'mouse-type view)
	*mouse_type*)
(assert-list-eq "a hand on a slider, a move on a title, else an arrow" (list +mouse_type_hand +mouse_type_move +mouse_type_arrow +mouse_type_arrow)
	(map (lambda (view x) (ai-mouse view x 1)) (list ai_slider (ui-find ai_under :type "Title") ai_label :nil) '(1 2 3 4)))
(def ai_under :drag_mode +drag_right_bottom)
(setq *mouse_buttons* +button_left)
(assert-eq "a window held by its corner, the way that corner goes" +mouse_type_slant_down (ai-mouse ai_under 5 5))

;told to close, by its owner's mail
(ai-do 'close-app *mouse*)
(assert-eq "the mouse is no app" :nil (mail-poll (list ai_mbox)))
(ai-do 'close-app ai_over)
(defq ai_msg (mail-read ai_mbox))
(assert-list-eq "a window's owner is told" (list +ev_type_action +event_close (. ai_over :get_id))
	(getf-> ai_msg +ev_msg_type +ev_msg_target_id +ev_msg_action_source_id))
