(report-header "Radio bar: buttons put on and taken off, which is on, and what it tells of")
;nothing before it, so what it needs and does not import is an error here
(import "gui/radiobar/lisp.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")

;which is lit by a press is tested by tests/gui/button.lisp
(ui-window rb_window ()
	(ui-element rb_bar (Radiobar '("one" 0x41 "three")) (:border 1)))
(defun rb-texts () (map (# (get :text %0)) (. rb_bar :children)))
(assert-list-eq "a button each, a symbol of the font by its code" '("one" "A" "three") (rb-texts))
(assert-true "each tells the bar of a press"
	(every (# (eql (get :targets %0) (nums (. rb_bar :get_id)))) (. rb_bar :children)))
(assert-eq "none is on as it is made" :nil (. rb_bar :get_selected))
(. rb_bar :set_selected 2)
(assert-eq "the last can be" 2 (. rb_bar :get_selected))
(. rb_bar :set_selected 3)
(assert-eq "and of one it has not, none is" :nil (. rb_bar :get_selected))

(. rb_bar :set_selected 1)
(.-> rb_bar (:add_button 0x42) (:add_button "last"))
(assert-list-eq "two more, at the end" '("one" "A" "three" "B" "last") (rb-texts))
(assert-list-eq "neither of them on" '(:nil :t :nil :nil :nil) (. rb_bar :get_states))
(assert-eq "they tell the bar too" (nums (. rb_bar :get_id)) (get :targets (last (. rb_bar :children))))
(. rb_bar :remove_button 0)
(assert-list-eq "the first off, those after it one place on" '("A" "three" "B" "last") (rb-texts))
(assert-eq "and the one that is on with them" 0 (. rb_bar :get_selected))
(. rb_bar :remove_button 0)
(assert-eq "that one off, none is" :nil (. rb_bar :get_selected))

;a press is told of to who is connected, by the mail of the window's owner
(defq rb_mbox (mail-mbox) rb_event 77)
(. rb_window :set_owner rb_mbox)
(. rb_bar :connect rb_event)
(. rb_bar :action (action-msg (. rb_bar :get_id) (. (second (. rb_bar :children)) :get_id)))
(defq rb_msg (mail-read rb_mbox))
(assert-list-eq "a press of one is an action of the bar's" (list +ev_type_action rb_event (. rb_bar :get_id))
	(getf-> rb_msg +ev_msg_type +ev_msg_target_id +ev_msg_action_source_id))
(assert-eq "and that one is on" 1 (. rb_bar :get_selected))
