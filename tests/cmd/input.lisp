(report-header "input: the words of a command line, as the events of a mouse, keys and contacts")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "cmd/input.lisp")

(defun in-events (&rest words)
	; (in-events word ...) -> :nil | (event ...)
	;the events of one action, given as its words, in a view that is at 100
	;200, 40 by 20, the left 10 of it out of sight. No window is asked for, so
	;no GUI is asked what is where
	(setq *words* words *next* 0 *view* (list 100 200 40 20 110 200 30 20))
	(if (defq said (action-events (next-word)))
		(partition said +gui_event_size)))

(defun in-mouse (events)
	;each its type, where, which button and which click
	(map (# (list (getf %0 +gui_event_type) (getf %0 +gui_event_x) (getf %0 +gui_event_y)
				(getf %0 +gui_event_buttons) (getf %0 +gui_event_count))) events))

(defun in-keys (events)
	;each its type and its key
	(map (# (list (getf %0 +gui_event_type) (getf %0 +gui_event_scode))) events))

(defun in-pens (events)
	;each its type, whose it is, what kind, what is held, where, and how hard
	(map (# (list (getf %0 +gui_event_type) (getf %0 +gui_event_id) (getf %0 +gui_event_kind) (getf %0 +gui_event_buttons)
				(getf %0 +gui_event_x) (getf %0 +gui_event_y) (getf %0 +gui_event_pressure))) events))

(defq in_finger (+ (<< 1 +gui_device_shift) 2) in_pen (<< 2 +gui_device_shift))
(test-cases
	;a place is from the top left of the view, the middle of what is in sight
	;if left out
	(in-mouse (in-events "move" "5" "6")) (list (list +gui_ev_mouse_motion 105 206 0 0))
	(in-mouse (in-events "move")) (list (list +gui_ev_mouse_motion 125 210 0 0))
	(in-mouse (in-events "click")) (list (list +gui_ev_mouse_motion 125 210 0 0)
		(list +gui_ev_mouse_down 125 210 +left_number 1) (list +gui_ev_mouse_up 125 210 +left_number 1))
	(in-mouse (in-events "rclick" "0" "1")) (list (list +gui_ev_mouse_motion 100 201 0 0)
		(list +gui_ev_mouse_down 100 201 +right_number 1) (list +gui_ev_mouse_up 100 201 +right_number 1))
	(rest (in-mouse (in-events "dclick" "0" "0"))) (list
		(list +gui_ev_mouse_down 100 200 +left_number 1) (list +gui_ev_mouse_up 100 200 +left_number 1)
		(list +gui_ev_mouse_down 100 200 +left_number 2) (list +gui_ev_mouse_up 100 200 +left_number 2))
	;in 8 steps from the one place to the other, the button held
	(in-mouse (in-events "drag" "8" "0" "0" "16")) (cat
		(list (list +gui_ev_mouse_motion 108 200 0 0) (list +gui_ev_mouse_down 108 200 +left_number 1))
		(map! (# (list +gui_ev_mouse_motion (- 108 (!)) (+ 200 (* 2 (!))) +button_left 0)) '() 1 9)
		(list (list +gui_ev_mouse_up 100 216 +left_number 1)))
	(in-mouse (in-events "wheel" "up" "3")) (list (list +gui_ev_mouse_wheel 0 3 0 0))
	(in-mouse (in-events "wheel" "down" "3")) (list (list +gui_ev_mouse_wheel 0 -3 0 0))
	(in-mouse (in-events "wheel" "left" "2")) (list (list +gui_ev_mouse_wheel -2 0 0 0))
	(in-mouse (in-events "wheel" "right" "2")) (list (list +gui_ev_mouse_wheel 2 0 0 0))
	;a key goes up before what was held for it, the last of those first
	(in-keys (in-events "key" "return")) (list (list +gui_ev_key_down +sc_return) (list +gui_ev_key_up +sc_return))
	(in-keys (in-events "key" "ctrl+shift+a")) (list
		(list +gui_ev_key_down +sc_lctrl) (list +gui_ev_key_down +sc_lshift) (list +gui_ev_key_down +sc_a)
		(list +gui_ev_key_up +sc_a) (list +gui_ev_key_up +sc_lshift) (list +gui_ev_key_up +sc_lctrl))
	(in-keys (in-events "key" "cmd+a")) (in-keys (in-events "key" "meta+a"))
	;a contact lands, goes in 8 steps from there, and lifts from where it got
	(in-pens (in-events "finger" "2" "down" "0" "0"))
	(list (list +gui_ev_pointer_down in_finger +gui_kind_touch +button_left 100 200 65535))
	(in-pens (in-events "finger" "2" "to" "16" "8"))
	(map! (# (list +gui_ev_pointer_motion in_finger +gui_kind_touch +button_left (+ 100 (* 2 (!))) (+ 200 (!)) 65535)) '() 1 9)
	(in-pens (in-events "finger" "2" "up")) (list (list +gui_ev_pointer_up in_finger +gui_kind_touch 0 116 208 0))
	(in-pens (in-events "pen" "down" "1" "1" "barrel"))
	(list (list +gui_ev_pointer_down in_pen +gui_kind_pen +button_right 101 201 65535))
	(getf (last (in-events "pen" "to" "2" "2")) +gui_event_buttons) +button_right
	(getf (first (in-events "eraser" "up")) +gui_event_kind) +gui_kind_eraser
	;what is none of them, or not whole
	(map (# (apply (const in-events) %0)) '(("jump") ("wheel" "round" "1") ("wheel" "up") ("key") ("key" "no_such_key")
			("key" "no_such_mod+a") ("type") ("finger" "down" "1" "1") ("pen" "over" "1" "1")))
	(map! (const (# :nil)) '() 0 9))

;each action takes its own words and leaves the next
(assert-list-eq "the words after an action are left for the next" '(3 1 5)
	(list (progn (in-events "move" "1" "2" "click") *next*) (progn (in-events "click" "click" "1") *next*)
		(progn (in-events "finger" "1" "down" "2" "3" "move" "4" "5") *next*)))

;by the keyboard map of the user, whichever that is: each key goes back to
;its character by that map, the shifted one with shift about it
(defq in_typed (in-keys (in-events "type" "aB")))
(assert-list-eq "type: a key down and up for each, in a shift if it wants one"
	(list +gui_ev_key_down +gui_ev_key_up +gui_ev_key_down +gui_ev_key_down +gui_ev_key_up +gui_ev_key_up)
	(map (const first) in_typed))
(bind '((& in_a) & (& in_shift) (& in_b) & &ignore) in_typed)
(assert-list-eq "and the keys are those of the characters" (list (code "a") +sc_lshift (code "B"))
	(list (. *normal_map* :find in_a) in_shift (. *shift_map* :find in_b)))
(assert-eq "a character no key has" :nil (in-events "type" (cat "a" (char 1))))
