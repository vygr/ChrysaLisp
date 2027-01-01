;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/controls.inc")

(report-header "Low Water: the runner's hands")

(defq tick (dbl 0.1) size '(1000 500))
(defun playing ()
	; (playing) -> session
	(defq s (session-make (progress-make)))
	(mission-start s)
	s)
(defun asked (c key) (get key (controls-input c tick)))
(defun hands (s &rest codes)
	; (hands s code ...) -> controls
	;with those keys down
	(defq c (controls-make))
	(each (# (controls-down c s %0)) codes)
	c)

;the keys
(defq s (playing))
(test-cases
	(asked (hands s) :forward) 0
	(asked (hands s +sc_w) :forward) 1
	(asked (hands s +sc_s) :forward) -1
	(asked (hands s +sc_w +sc_s) :forward) 0
	(asked (hands s +sc_a) :strafe) -1
	(asked (hands s +sc_d) :strafe) 1
	(asked (hands s +sc_e) :interact) :t
	(asked (hands s +sc_space) :jump) :t
	(asked (hands s +sc_r) :reload) :t
	(asked (hands s +sc_3) :weapon) :scatter
	(asked (hands s +sc_right) :mouse_x) 70
	(asked (hands s +sc_up) :mouse_y) -35)
(assert-true "either shift runs" (and (asked (hands s +sc_lshift) :sprint) (asked (hands s +sc_rshift) :sprint)))
(assert-true "either crouch" (and (asked (hands s +sc_lctrl) :crouch) (asked (hands s +sc_c) :crouch)))
(defq c (hands s +sc_e +sc_w))
(controls-input c tick)
(controls-down c s +sc_e)
(defq in (controls-input c tick))
(assert-list-eq "a press is one, a hold goes on" '(:nil 1) (list (get :interact in) (get :forward in)))
(controls-up c +sc_e)
(controls-down c s +sc_e)
(assert-true "let go and pressed is another" (asked c :interact))
(controls-up c +sc_w)
(assert-eq "let go is over" 0 (asked c :forward))

;the mouse
(defq c (controls-make))
(controls-mouse c s 500 250 0 0 size)
(assert-eq "where it comes in turns nothing" 0 (asked c :mouse_x))
(controls-mouse c s 512 243 0 0 size)
(defq in (controls-input c tick))
(assert-list-eq "a move turns by its pixels" '(12 -7) (list (get :mouse_x in) (get :mouse_y in)))
(assert-eq "the once" 0 (asked c :mouse_x))
(controls-mouse c s 512 243 1 1 size)
(assert-true "the left fires" (asked c :fire))
(controls-mouse c s 512 243 1 1 size)
(controls-mouse c s 512 243 0 1 size)
(assert-true "though it is let go before the step" (asked c :fire))
(assert-eq "and is one shot" :nil (asked c :fire))
(controls-mouse c s 512 243 4 0 size)
(defq in (controls-input c tick))
(assert-list-eq "a move says what is held" '(:nil :t) (list (get :fire in) (get :aim in)))
(controls-mouse c s 512 243 0 1 size)
(assert-eq "all let go" :nil (asked c :aim))
(controls-mouse c s 512 243 3 1 size)
(assert-true "the right aims" (asked c :aim))
(controls-mouse c s 1000 250 0 0 size)
(controls-input c tick)
(assert-eq "at an edge it goes on turning" 110 (asked c :mouse_x))
(controls-mouse c s 0 250 0 0 size)
(controls-input c tick)
(assert-true "at the other the other way" (<= -111 (asked c :mouse_x) -110))
(controls-away c)
(assert-eq "off the picture it does not" 0 (asked c :mouse_x))
(controls-wheel c s 1)
(assert-eq "the wheel is the next weapon" :carbine (asked c :weapon))
(controls-wheel c s 0)
(assert-eq "none by no turn" :nil (asked c :weapon))

;the pages
(defq s (playing) c (hands s +sc_w +sc_escape))
(assert-eq "escape stops it" :paused (get :mode s))
(assert-eq "and lets go of all" 0 (asked c :forward))
(controls-mouse c s 9 9 0 0 size)
(assert-eq "a move over a page is nothing" :paused (get :mode s))
(controls-wheel c s 1)
(assert-eq "nor the wheel" :nil (asked c :weapon))
(controls-mouse c s 9 9 1 1 size)
(assert-true "a click is an enter" (playing? s))
(defq s (session-make (progress-make)) c (hands s +sc_kp_enter))
(assert-eq "so is a return" :missions (get :mode s))
(controls-down c s +sc_f1)
(assert-eq "another key is nothing" :missions (get :mode s))
