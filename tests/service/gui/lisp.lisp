(report-header "GUI service: the events it sends by their fields, and what its bindings will not take")
;nothing before it, so what it needs and does not import is an error here
(import "service/gui/lisp.inc")

;an action, for a view or an event of the app's, from a view
(defq sg_msg (action-msg +event_layout 0x123456789a))
(assert-list-eq "an action says who it is for, that it is one, and who it is from"
	(list +ev_msg_action_size +event_layout +ev_type_action 0x123456789a)
	(cat (list (length sg_msg)) (getf-> sg_msg +ev_msg_target_id +ev_msg_type +ev_msg_action_source_id)))
(assert-eq "a view's id is below 0, and is as it was" -0x7000000000000001
	(getf (action-msg -0x7000000000000001 0) +ev_msg_target_id))
(assert-eq "a theme's name is all after its action" "Neon"
	(slice (cat (action-msg +event_theme 0) "Neon") +ev_msg_theme_name -1))

(defun sg-kind (kind) (gui-pointer-kind (setf-> (str-alloc +ev_msg_pointer_size) (+ev_msg_pointer_kind kind))))
(assert-list-eq "the kind of a pointer by name, one not known a touch" '(:mouse :pen :eraser :touch :touch :touch)
	(map (const sg-kind) (list +gui_kind_mouse +gui_kind_pen +gui_kind_eraser +gui_kind_touch 4 0xffffffff)))

;the modifiers, each its own bit, as a host gives them, and each pair both of its two
(defq sg_mods (list +ev_key_mod_left_shift +ev_key_mod_right_shift +ev_key_mod_left_control +ev_key_mod_right_control
		+ev_key_mod_left_alt +ev_key_mod_right_alt +ev_key_mod_left_meta +ev_key_mod_right_meta
		+ev_key_mod_num_lock +ev_key_mod_caps_lock +ev_key_mod_mode))
(assert-list-eq "each modifier is one bit, and no two the same" '(:t :t)
	(list (every (# (= 0 (logand %0 (dec %0)))) sg_mods) (= (reduce (const +) sg_mods) (reduce (const logior) sg_mods))))
(assert-list-eq "shift, control, alt and meta are of either hand" (map (lambda ((l r)) (logior l r)) (partition (slice sg_mods 0 8) 2))
	(list +ev_key_mod_shift +ev_key_mod_control +ev_key_mod_alt +ev_key_mod_meta))

(assert-eq "a window that is there is asked for once" "(1 2 3 4)" (gui-wait (lambda () "(1 2 3 4)") 0))
(assert-eq "but no longer than it is told" "no window of that title" (gui-wait (lambda () "no window of that title") 0))
(assert-eq "nor for another answer" "no answer from the GUI" (gui-wait (lambda () "no answer from the GUI") 5))

;what the bindings refuse, before a thing is done
(assert-error "a screen that is no view" (gui-init "screen") "(gui-init screen) wrong_types")
(assert-error "nor one" (gui-init) "(gui-init screen) wrong_types")
(assert-error "a place that is no number" (gui-update 0 :nil 0) "(gui-update mx my flags) wrong_types")
(assert-error "flags left out" (gui-update 0 0) "(gui-update mx my flags) wrong_types")
(assert-error "an area short of a side" (gui-read-screen 0 0 1) "(gui-read-screen x y w h) wrong_types")
(assert-error "a side that is a str" (gui-read-screen 0 0 1 "1") "(gui-read-screen x y w h) wrong_types")
(assert-error "an event asked for with something" (gui-event 1) "(gui-event) wrong_types")
(assert-error "or the mouse and the size" (gui-info 1) "(gui-info) wrong_types")
(assert-error "or the end of it" (gui-deinit 1) "(gui-deinit) wrong_types")
(assert-eq "no size of the screen is nothing to read" :nil (gui-read-screen 0 0 0 10))
