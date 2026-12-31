;assures lib/gui/turn
(report-header "A turn in three sliders, lib/gui/turn.inc")

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/gui/turn.inc")
(import "lib/consts/numbers.inc")

(ui-window tu_window ()
	(. (ui-element tu_turn (Turn)) :connect 4000))
(defq tu_sliders (get :sliders tu_turn) tu_places (# (map (# (get :value %0)) tu_sliders)))
;the theme's colour, and as high as they are to be, not as the names are
(. tu_window :change 0 0 400 200)
(assert-list-eq "its sliders are the theme's, and their own height" (list (get :paper_slider *env*) (second (. (Slider) :pref_size)))
	(list (get :paper (first tu_sliders)) (second (. (first tu_sliders) :get_size))))
(assert-list-eq "it starts not turned" (list +double_0 +double_0 +double_0) (. tu_turn :get_turn))
(. tu_turn :set_turn +double_pi +double_hpi +double_0)
(assert-list-eq "set, it is what was set, and the sliders show it" (list (list +double_pi +double_hpi +double_0) '(500 250 0)) (list (. tu_turn :get_turn) (tu_places)))
(. tu_turn :spin +double_hpi +double_pi +double_hpi)
(defq tu_on (tu_places))
(. tu_turn :spin +double_pi +double_0 +double_0)
(assert-list-eq "turned on, the sliders with it, and round past the start" '((750 750 250) (250 750 250)) (list tu_on (tu_places)))

;a slider moved is the angle it is of alone: the others are not brought to
;the steps of theirs
(defq tu_fine (const (n2d 0.1234567)))
(. tu_turn :set_turn tu_fine +double_0 tu_fine)
(set (second tu_sliders) :value 500)
(. tu_turn :action (setf-> (str-alloc +ev_msg_action_size) (+ev_msg_type +ev_type_action)
	(+ev_msg_target_id (. tu_turn :get_id)) (+ev_msg_action_source_id (. (second tu_sliders) :get_id))))
(assert-list-eq "a slider moved" (list tu_fine +double_pi tu_fine) (. tu_turn :get_turn))
