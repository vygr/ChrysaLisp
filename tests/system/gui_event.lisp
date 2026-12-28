(report-header "Host GUI driver event")

(import "sys/pii/lisp.inc")

;the event record must match src/host/gui_event.h, field for field
(assert-list-eq "event types" '(0 1 2 3 4 5 6 7 8 9)
	(list +gui_ev_none +gui_ev_quit +gui_ev_shown +gui_ev_resized +gui_ev_key_down
		+gui_ev_key_up +gui_ev_mouse_motion +gui_ev_mouse_down +gui_ev_mouse_up +gui_ev_mouse_wheel))
(assert-list-eq "event fields" '(0 4 8 12 16 20 24)
	(list +gui_event_type +gui_event_x +gui_event_y +gui_event_buttons
		+gui_event_count +gui_event_scode +gui_event_direction))
;a pen or a finger is three more kinds of event and three more fields, after
;what was there, where 4 bytes of the record were not used
(assert-list-eq "the events of a pen or a finger come after the mouse's" '(10 11 12)
	(list +gui_ev_pointer_down +gui_ev_pointer_motion +gui_ev_pointer_up))
(assert-list-eq "and its fields after the rest" '(28 32 36)
	(list +gui_event_id +gui_event_kind +gui_event_pressure))
(assert-list-eq "the kinds of pointer" '(0 1 2 3) (list +gui_kind_mouse +gui_kind_pen +gui_kind_eraser +gui_kind_touch))
(assert-eq "event size" 40 +gui_event_size)

;a mouse down as a driver gives it
(defq msg (setf-> (str-alloc 32)
		(+gui_event_type +gui_ev_mouse_down)
		(+gui_event_x -5) (+gui_event_y 20)
		(+gui_event_buttons 3) (+gui_event_count 2)))
(assert-list-eq "event read back" (list +gui_ev_mouse_down -5 20 3 2)
	(getf-> msg +gui_event_type +gui_event_x +gui_event_y +gui_event_buttons +gui_event_count))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a pen or a finger, as a window hands it to a view
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "usr/env.inc")
(import "gui/lisp.inc")

;a view that takes pointers, and one that only knows a mouse
(defclass Ge-pointer () (View)
	(def this :got (list))
	(defmethod :pointer (event)
		(push (get :got this) (list (getf event +ev_msg_pointer_id) (getf event +ev_msg_pointer_kind)
				(getf event +ev_msg_pointer_buttons) (getf event +ev_msg_pointer_rx) (getf event +ev_msg_pointer_ry)))
		this))
(defclass Ge-mouse () (View)
	(def this :got (list))
	(defmethod :mouse_down (event) (push (get :got this) (list :down (getf event +ev_msg_mouse_buttons) (getf event +ev_msg_mouse_rx))) this)
	(defmethod :mouse_move (event) (push (get :got this) (list :move (getf event +ev_msg_mouse_buttons) (getf event +ev_msg_mouse_rx))) this)
	(defmethod :mouse_up (event) (push (get :got this) (list :up (getf event +ev_msg_mouse_buttons) (getf event +ev_msg_mouse_rx))) this))
(ui-window ge_window ()
	(ui-element ge_pointer (Ge-pointer))
	(ui-element ge_mouse (Ge-mouse)))
(defun ge-send (view id kind buttons rx ry)
	;a pointer event as the GUI service sends one, to the window that has the view
	(. ge_window :event (setf-> (str-alloc +ev_msg_pointer_size)
			(+ev_msg_type +ev_type_pointer) (+ev_msg_target_id (. view :get_id))
			(+ev_msg_pointer_id id) (+ev_msg_pointer_kind kind) (+ev_msg_pointer_buttons buttons)
			(+ev_msg_pointer_pressure 65535) (+ev_msg_pointer_contact (if (= buttons 0) 0 1)) (+ev_msg_pointer_x rx) (+ev_msg_pointer_y ry)
			(+ev_msg_pointer_rx rx) (+ev_msg_pointer_ry ry))))

(ge-send ge_pointer 0x10001 +gui_kind_touch 1 10 20)
(ge-send ge_pointer 0x20001 +gui_kind_pen 1 30 40)
(ge-send ge_pointer 0x10001 +gui_kind_touch 0 12 22)
(assert-list-eq "a view that takes pointers is given each, with its id, its kind and where"
	(list (list 0x10001 +gui_kind_touch 1 10 20) (list 0x20001 +gui_kind_pen 1 30 40) (list 0x10001 +gui_kind_touch 0 12 22))
	(get :got ge_pointer))

;a view that only knows a mouse: the first pointer that is down is its mouse
(ge-send ge_mouse 0x10001 +gui_kind_touch 1 10 20)
(ge-send ge_mouse 0x10002 +gui_kind_touch 1 90 90)
(ge-send ge_mouse 0x10001 +gui_kind_touch 1 15 20)
(ge-send ge_mouse 0x10002 +gui_kind_touch 0 90 90)
(ge-send ge_mouse 0x10001 +gui_kind_touch 0 15 20)
(assert-list-eq "for a view that knows only a mouse, the first finger down is a mouse: down, a move, up"
	'((:down 1 10) (:move 1 15) (:up 0 15)) (get :got ge_mouse))
(clear (get :got ge_mouse))
(ge-send ge_mouse 0x20001 +gui_kind_pen 0 50 50)
(assert-list-eq "a pen that is only near it does nothing" '() (get :got ge_mouse))
(ge-send ge_mouse 0x20001 +gui_kind_pen 4 50 50)
(ge-send ge_mouse 0x20001 +gui_kind_pen 0 50 50)
(assert-list-eq "a pen with the button of its barrel held is the right button" '((:down 4 50) (:up 0 50)) (get :got ge_mouse))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a pen or a finger, as the GUI service takes it from the host's driver
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;The actions of the GUI service, as it has them, service/gui/app_impl.lisp:
;they are read in as a module and done later by its loop, with what the
;loop has, the screen and the event. No test did one, and the first finger
;on a desktop stopped the GUI: what the action kept, the view each pointer
;went down on, was not to be found from the loop
(import "usr/env.inc")
(import (get :keyboard_map *env*))
(import "service/gui/actions.inc")
(import "lib/consts/scodes.inc")
(defq ga_mbox (mail-mbox) *screen* (View) ga_view (View) *mouse_x* 0 *mouse_y* 0 *mouse_id* 0 *mods* 0 *focus* :nil)
(. *screen* :set_bounds 0 0 400 300)
(. ga_view :set_bounds 100 50 200 100)
(. *screen* :add_child ga_view)
(. ga_view :set_owner ga_mbox)
(defun ga-pointer (type id x y)
	;an event of the driver done as the GUI's loop does it, a finger, which
	;has no buttons, and what was sent to the owner of the view: whether it
	;touches is from its down and up
	(defq msg (setf-> (str-alloc +gui_event_size) (+gui_event_type type) (+gui_event_x x) (+gui_event_y y)
			(+gui_event_id id) (+gui_event_kind +gui_kind_touch) (+gui_event_buttons 0) (+gui_event_pressure 65535)))
	(defq threw (catch (progn ((. *event_map* :find type)) :nil) (str %0)))
	(cond
		(threw)
		((mail-poll (list ga_mbox))
			(defq ev (mail-read ga_mbox))
			(list (getf ev +ev_msg_type) (getf ev +ev_msg_pointer_id) (getf ev +ev_msg_pointer_contact)
				(getf ev +ev_msg_pointer_rx) (getf ev +ev_msg_pointer_ry)))
		(:t :none)))
;where it is in the view is from where the view was last drawn, which here it has not been
(assert-list-eq "a finger down on a view is told to its owner, as a pointer"
	(list +ev_type_pointer 0x10007 1 150 80) (ga-pointer +gui_ev_pointer_down 0x10007 150 80))
(assert-list-eq "moved off the view it is still that view's, it went down there, and touches"
	(list +ev_type_pointer 0x10007 1 10 10) (ga-pointer +gui_ev_pointer_motion 0x10007 10 10))
(assert-list-eq "and when it comes up, it touches no more" (list +ev_type_pointer 0x10007 0 10 10) (ga-pointer +gui_ev_pointer_up 0x10007 10 10))
(assert-eq "after that, off the view, it is not" :none (ga-pointer +gui_ev_pointer_motion 0x10007 10 10))
(assert-list-eq "a second finger is its own" (list +ev_type_pointer 0x10008 1 100 50) (ga-pointer +gui_ev_pointer_down 0x10008 100 50))
(ga-pointer +gui_ev_pointer_up 0x10008 100 50)
(assert-eq "a pointer's id has room for an origin above the host's 32 bits"
	0x300010009 (getf (setf-> (str-alloc +ev_msg_pointer_size) (+ev_msg_pointer_id 0x300010009)) +ev_msg_pointer_id))

;a turn of the wheel is for the view under the mouse as it turns, and never
;for another. Chris: "you should never be able to have a scroll region
;consume wheel events that were over another scroll region, regardless of
;the speed of the scrolling !" Turns that run on over another view, soon
;after the last, go to nobody, Chris: "drop them"
(defun mouse-type (view rx ry))
(defq *mouse_buttons* 0 ga_other (View) ga_mbox2 (mail-mbox))
(def *env* :wheel_x 1 :wheel_y 1)
(. ga_other :set_bounds 100 180 200 100)
(. *screen* :add_child ga_other)
(. ga_other :set_owner ga_mbox2)
(defun ga-wheel (x y &optional dy)
	;the mouse at a point and a turn of the wheel there: which of the two views was told of it
	(setq *mouse_x* x *mouse_y* y)
	(defq msg (setf-> (str-alloc +gui_event_size) (+gui_event_type +gui_ev_mouse_wheel) (+gui_event_x 0) (+gui_event_y (ifn dy 1))) out (list))
	((. *event_map* :find +gui_ev_mouse_wheel))
	(each (lambda (mbox name)
			(while (mail-poll (list mbox))
				(if (= (getf (mail-read mbox) +ev_msg_type) +ev_type_wheel) (push out name))))
		(list ga_mbox ga_mbox2) '(:first :second))
	out)
;"at once" is to be at once: a machine that held this task longer than the
;gap between two turns has made them two, rightly, and that says nothing of
;dropping them. Each is asked only if it came within the gap
;one that did not come in the gap, the machine busy, is said to be skipped,
;so the count of what was checked is the same each run
(defq ga_t (pii-time) ga_slow "the turns did not come within the gap, the machine was busy")
(assert-list-eq "a turn of the wheel over a view is told to it" '(:first) (ga-wheel 150 80))
(defq ga_t1 (pii-time) ga_got (ga-wheel 150 230))
(if (< (- (pii-time) ga_t) 300000)
	(assert-list-eq "the mouse moves over another view and a turn comes at once: it is nobody's, it ran on" '() ga_got)
	(test-skip "the mouse moves over another view and a turn comes at once" ga_slow))
;dropped only if the one before ran on from the first, so all three are to
;have come within the gap of the first
(setq ga_got (ga-wheel 150 240))
(if (< (- (pii-time) ga_t) 300000) (assert-list-eq "and the next, while they keep coming" '() ga_got)
	(test-skip "and the next, while they keep coming" ga_slow))
(setq ga_t (pii-time) ga_got (ga-wheel 150 240 -1))
(if (< (- (pii-time) ga_t1) 300000) (assert-list-eq "but one the other way is a new push, that view's" '(:second) ga_got)
	(test-skip "but one the other way is a new push" ga_slow))
(task-sleep 500000)
(ga-wheel 150 80)
(setq ga_t (pii-time) ga_got (ga-wheel 150 240 5))
(if (< (- (pii-time) ga_t) 300000) (assert-list-eq "and one bigger by the push, the same way, is too" '(:second) ga_got)
	(test-skip "and one bigger by the push, the same way, is too" ga_slow))
(task-sleep 500000)
(assert-list-eq "after a pause a turn is a new one, for the view the mouse is over" '(:second) (ga-wheel 150 240))
(assert-list-eq "and the next, while they keep coming" '(:second) (ga-wheel 150 250))
(task-sleep 500000)
(assert-list-eq "after a pause back over the first, the first's" '(:first) (ga-wheel 150 80))
(task-sleep 500000)
;the mouse still and another view come up under it, as a page's code or
;picture of its own does as the page scrolls: it is not the mouse that moved
;but what is under it, and the run goes on with its view. Chris: "I can no
;longer smoothly scroll a document vertically with the mouse wheel unless i
;take my finger off and start a new mouse wheel interaction"
(ga-wheel 150 80)
(setq ga_t (pii-time))
(. ga_view :set_bounds 100 180 200 100)
(. ga_other :set_bounds 100 50 200 100)
(setq ga_got (ga-wheel 150 80))
(if (< (- (pii-time) ga_t) 300000)
	(assert-list-eq "another view comes under a still mouse at once: the run goes on with its own" '(:first) ga_got)
	(test-skip "another view comes under a still mouse at once" ga_slow))
(setq ga_t (pii-time) ga_got (ga-wheel 160 80))
(if (< (- (pii-time) ga_t) 300000)
	(assert-list-eq "but the mouse moved onto it, it is nobody's, it ran on" '() ga_got)
	(test-skip "but the mouse moved onto it" ga_slow))
(task-sleep 500000)
(assert-list-eq "and it was the other that was under the mouse, a new turn is its" '(:second) (ga-wheel 150 80))
(. ga_view :set_bounds 100 50 200 100)
(. ga_other :set_bounds 100 180 200 100)
(task-sleep 500000)
(def *env* :wheel_y -1)
(setq *mouse_x* 150 *mouse_y* 80)
(defq msg (setf-> (str-alloc +gui_event_size) (+gui_event_type +gui_ev_mouse_wheel) (+gui_event_x 0) (+gui_event_y 1)))
((. *event_map* :find +gui_ev_mouse_wheel))
(defq ga_turn 0)
(while (mail-poll (list ga_mbox))
	(if (= (getf (defq ga_ev (mail-read ga_mbox)) +ev_msg_type) +ev_type_wheel) (setq ga_turn (getf ga_ev +ev_msg_wheel_y))))
(assert-eq "with the wheel set the other way round, :wheel_y of the user, a turn up is a turn down" -1 ga_turn)

;the buttons, and who the keys are for. Chris: "If you click on a Textfield
;it should receive key events until you click out of it !"
(defq gb_mbox (mail-mbox) gb_field (Textfield) gb_plain (View) gb_bare (View) *key_dispatch* (Fmap))
(each (lambda (view x)
		(. view :set_bounds x 0 90 40)
		(. *screen* :add_child view)) (list gb_field gb_plain gb_bare) '(0 100 200))
(each (# (. %0 :set_owner gb_mbox)) (list gb_field gb_plain))
(defun gb-names (id)
	(cond ((= id (. gb_field :get_id)) :field) ((= id (. gb_plain :get_id)) :plain) (:t :other)))
(defun gb-do (type x y &optional buttons count)
	;an event of the driver done, the buttons each mouse message it sent has
	(defq msg (setf-> (str-alloc +gui_event_size) (+gui_event_type type) (+gui_event_x x) (+gui_event_y y)
			(+gui_event_buttons (ifn buttons 0)) (+gui_event_count (ifn count 0))) out (list))
	((. *event_map* :find type))
	(while (mail-poll (list gb_mbox))
		(if (= (getf (defq ev (mail-read gb_mbox)) +ev_msg_type) +ev_type_mouse) (push out (getf ev +ev_msg_mouse_buttons))))
	out)
(defun gb-key ()
	;a key pressed and let go, who was told of each
	(defq out (list))
	(each (lambda (type)
			(defq msg (setf-> (str-alloc +gui_event_size) (+gui_event_type type) (+gui_event_scode +sc_a)))
			((. *event_map* :find type))) (list +gui_ev_key_down +gui_ev_key_up))
	(while (mail-poll (list gb_mbox))
		(if (find (getf (defq ev (mail-read gb_mbox)) +ev_msg_type) (list +ev_type_key_down +ev_type_key_up))
			(push out (gb-names (getf ev +ev_msg_target_id)))))
	out)
;the host gives a press its button's number, 1 2 3, and a move those held as bits
(gb-do +gui_ev_mouse_motion 110 10)
(assert-list-eq "a press of each button is told as its bit" (list +button_left 0 +button_middle 0 +button_right 0)
	(reduce (lambda (out num) (cat out (gb-do +gui_ev_mouse_down 110 10 num 1) (gb-do +gui_ev_mouse_up 110 10 num 1))) '(1 2 3) '()))
(assert-list-eq "the right pressed with the left held is told as both"
	(list +button_left (logior +button_left +button_right) (logior +button_left +button_right) 0)
	(cat (gb-do +gui_ev_mouse_down 110 10 1 1) (gb-do +gui_ev_mouse_down 110 10 3 1) (gb-do +gui_ev_mouse_motion 111 10 (logior +button_left +button_right))
		(gb-do +gui_ev_mouse_up 111 10 3 1)))
(assert-eq "one let go, the other is held yet" +button_left *mouse_buttons*)
(gb-do +gui_ev_mouse_up 111 10 1 1)
(assert-eq "and none, once both are" 0 *mouse_buttons*)
(assert-list-eq "with no text field clicked the keys are for the view the mouse is on" '(:plain :plain) (gb-key))
(gb-do +gui_ev_mouse_motion 10 10)
(gb-do +gui_ev_mouse_down 10 10 1 1)
(gb-do +gui_ev_mouse_up 10 10 1 1)
(assert-list-eq "a text field clicked has the keys" '(:field :field) (gb-key))
(gb-do +gui_ev_mouse_motion 110 10)
(assert-list-eq "with the mouse gone to another view it has them yet" '(:field :field) (gb-key))
(gb-do +gui_ev_mouse_motion 120 12)
(assert-list-eq "and as it moves on, after a key" '(:field :field) (gb-key))
(gb-do +gui_ev_mouse_down 120 12 1 1)
(gb-do +gui_ev_mouse_up 120 12 1 1)
(assert-list-eq "till a click out of it" '(:plain :plain) (gb-key))
(gb-do +gui_ev_mouse_down 10 10 1 1)
(gb-do +gui_ev_mouse_up 10 10 1 1)
(gb-do +gui_ev_mouse_down 210 10 1 1)
(gb-do +gui_ev_mouse_up 210 10 1 1)
(gb-do +gui_ev_mouse_motion 110 10)
(assert-list-eq "a click on what is nobody's is out of it too" '(:plain :plain) (gb-key))
(gb-do +gui_ev_mouse_down 10 10 1 1)
(gb-do +gui_ev_mouse_up 10 10 1 1)
(gb-do +gui_ev_mouse_motion 110 10)
(. gb_field :sub)
(assert-list-eq "gone from the screen, its window closed, it has them no more" '(:plain :plain) (gb-key))
