;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the hands of the runner: keys and the mouse made into what a
; step of the game is asked, (controls-input), or into the presses that
; turn a session's pages, (session-press).
;
; There is no hiding of the pointer nor holding of it in a window here, so
; it looks as it moves over the picture, and goes on turning while it
; rests by an edge, the nearer to it the quicker; and the arrows look too.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./session.inc")
(import "lib/consts/scodes.inc")

;module
(env-push)

;the keys that press a page's, and those that are pressed in the game,
;each once however long it is held
(defq +page_keys (list quote (scatter (Fmap 11) +sc_up :up +sc_down :down +sc_left :left +sc_right :right
		+sc_return :enter +sc_kp_enter :enter +sc_escape :escape +sc_backspace :restart +sc_q :quit +sc_r :reload))
	+game_keys (list quote (reduce (lambda (keys (code &rest what)) (. keys :insert code what) keys)
		(list (list +sc_e :interact :t) (list +sc_space :jump :t) (list +sc_r :reload :t)
			(list +sc_1 :weapon :sidearm) (list +sc_2 :weapon :carbine) (list +sc_3 :weapon :scatter) (list +sc_4 :weapon :harpoon))
		(Fmap 11)))
	;how fast an arrow turns the head, and an edge at its very end, as
	;pixels of the mouse a second; and how much of the picture an edge is
	+look_arrow (dbl 700) +look_edge (dbl 1100) +edge (dbl 0.18))

(defun controls-make ()
	; (controls-make) -> controls
	;:held the keys down, :asked the presses not yet given to a step, :at
	;where the pointer was, :way how far it turns the head by an edge,
	;:turn_x :turn_y how far the head is still to turn
	(def (defq c (env 11)) :held '() :asked '() :at :nil :way :nil :fire :nil :aim :nil :turn_x +double_0 :turn_y +double_0)
	c)

(defun controls-clear (c)
	; (controls-clear c)
	;all let go of: a page come to, or the window left
	(def c :held '() :asked '() :at :nil :way :nil :fire :nil :aim :nil :turn_x +double_0 :turn_y +double_0))

(defun playing? (s)
	; (playing? s) -> :nil | :t
	;are the hands the runner's, and not a page's
	(and (eql (get :mode s) :play) (eql (get :status (get :game s)) :playing)))

(defun page-press (c s key)
	;a press for a page. One that starts or ends the playing lets go of all
	(defq was (playing? s))
	(session-press s key)
	(unless (eql was (playing? s)) (controls-clear c)))

(defun ask (c what)
	;asked of the next step, though the key or the button is up again by then
	(def c :asked (cat (get :asked c) what)))

(defun controls-down (c s code)
	; (controls-down c s code)
	;a key down, that comes again and again while it is held
	(unless (find code (get :held c))
		(def c :held (cat (get :held c) (list code)))
		(cond
			((and (playing? s) (/= code +sc_escape))
				(if (defq what (. +game_keys :find code)) (ask c what)))
			((defq key (. +page_keys :find code)) (page-press c s key)))))

(defun controls-up (c code)
	; (controls-up c code)
	(def c :held (filter (# (/= %0 code)) (get :held c))))

(defun edge-way (at size)
	;how far into an edge a place across the picture is, -1 to 1
	(dbls (defq x (- (/ (* 2.0 (n2d at)) (n2d size)) 1.0) into (/ (- (abs x) (- 1.0 (* 2.0 +edge))) (* 2.0 +edge)))
		(cond ((<= into 0.0) 0.0) ((< x 0.0) (- 0.0 (min 1.0 into))) ((min 1.0 into)))))

(defun controls-mouse (c s x y buttons count size)
	; (controls-mouse c s x y buttons count size)
	;the pointer over the picture, of a size: a move if count is 0, its
	;buttons those held as bits, else a press of the one of that number, or
	;with 0 the letting go of all
	(cond
		((not (playing? s)) (if (nor (= count 0) (= buttons 0)) (page-press c s :enter)))
		((= count 0) (def c :fire (bits? buttons 1) :aim (bits? buttons 4)))
		((= buttons 0) (def c :fire :nil :aim :nil))
		((= buttons 1) (def c :fire :t) (ask c '(:fire :t)))
		((= buttons 3) (def c :aim :t)))
	(when (playing? s)
		(if (defq at (get :at c))
			(def c :turn_x (+ (get :turn_x c) (n2d (- x (first at)))) :turn_y (+ (get :turn_y c) (n2d (- y (second at))))))
		(def c :at (list x y) :way (list (edge-way x (first size)) (edge-way y (second size))))))

(defun controls-away (c)
	; (controls-away c)
	;the pointer off the picture: it no longer turns the head, nor fires
	(def c :at :nil :way :nil :fire :nil :aim :nil))

(defun controls-wheel (c s way)
	; (controls-wheel c s way)
	;the wheel turned, the next weapon the runner has or the one before
	(and (playing? s) (/= way 0) (ask c (list :weapon (weapon-next (get :game s) (if (> way 0) 1 -1))))))

(defun axis (held more less)
	;-1, 0 or 1, by which of two keys are held
	(- (if (find more held) 1 0) (if (find less held) 1 0)))

(defun controls-input (c dt)
	; (controls-input c dt) -> input
	;what a step so long is asked, and what was asked once is no more. The
	;parts of a pixel over are kept for the next
	(defq held (get :held c) arrow (* +look_arrow dt) edge (* +look_edge dt))
	(bind '(way_x way_y) (ifn (get :way c) (const (list quote (list +double_0 +double_0)))))
	(defq x (+ (get :turn_x c) (* arrow (n2d (axis held +sc_right +sc_left))) (* edge way_x))
		y (+ (get :turn_y c) (* arrow +double_1/2 (n2d (axis held +sc_down +sc_up))) (* edge +double_1/2 way_y))
		in (input-make :forward (axis held +sc_w +sc_s) :strafe (axis held +sc_d +sc_a) :mouse_x (n2i x) :mouse_y (n2i y)
			:fire (get :fire c) :aim (get :aim c) :sprint (or (find +sc_lshift held) (find +sc_rshift held))
			:crouch (or (find +sc_lctrl held) (find +sc_c held))))
	(if (nempty? (get :asked c)) (apply (const def) (cat (list in) (get :asked c))))
	(def c :asked '() :turn_x (- x (n2d (n2i x))) :turn_y (- y (n2d (n2i y))))
	in)

;module
(export-symbols '(controls-make controls-clear playing? controls-down controls-up controls-mouse controls-away controls-wheel controls-input))
(env-pop)
