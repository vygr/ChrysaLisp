;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the playing of it round the game itself, from Anthony Green's
; desktop.lisp: the title, the campaign with its settings, a mission's
; briefing, the game, paused or not, how it came out, and the credits. A
; session is an env, its :mode which of them it is in. It is told what keys
; were pressed, (session-press), and that time has gone by, (session-step),
; and says what is to be done of it by others: :says the sounds to be
; heard, and :keep that its progress is to be kept.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./game.inc")
(import "./progress.inc")

;module
(env-push)

;the settings under the missions of the campaign's list
(enums +row 0
	(enum difficulty music effects))

;the arrows that open every mission, the tide in and out, and those that
;roll the credits; how much of time goes by in the moment of a kill, and
;how long that is; the most of a step; and an outcome's time till it can be
;left
(defq +code_all ''(:up :down :up :down :left :left :right :right) +code_credits ''(:left :right :left :right :up :up :down :down)
	+kill_slow (dbl 0.1) +kill_time (dbl 0.06) +step_most (dbl 0.05) +outcome_wait +double_2)

(defun title-game ()
	;what is behind the title: the service lock, its gate up, its machines
	;standing idle
	(def (defq g (mission-begin 0)) :gate_open :t :gate_time +double_5 :sector_time +double_5)
	(each (lambda (m yaw) (def m :yaw yaw)) (get :machines g) (const (list quote (list (dbl 2.6) (dbl -2.7)))))
	g)

(defun session-make (progress)
	; (session-make progress) -> session
	(def (defq s (env 31)) :mode :title :progress progress :behind (title-game) :game :nil :mission 0
		:cursor 0 :pause_row 0 :keys '() :says '() :keep :nil :clock +double_0 :mode_time +double_0 :fade +double_0
		:outcome_time +double_0 :banner_time +double_0 :slow +double_0 :sway_x +double_0 :sway_y +double_0)
	s)

(defun menu? (s)
	; (menu? s) -> :nil | :t
	;is it a page over the title's scene, and not the game's
	(and (find (get :mode s) '(:title :missions :briefing :credits)) :t))

(defun shown-game (s)
	; (shown-game s) -> game
	(if (menu? s) (get :behind s) (get :game s)))

(defun say (s what)
	(def s :says (cat (get :says s) (list what))))

(defun mode-to (s mode)
	(def s :mode mode :mode_time +double_0))

(defun setting (s key &optional val)
	;a setting of the progress, or a new one of it, kept
	(cond
		(val (. (get :progress s) :insert key val) (def s :keep :t) (say s :ui_move))
		((. (get :progress s) :find key))))

(defun mission-start (s)
	; (mission-start s)
	;the mission of the session begun
	(defq g (mission-begin (get :mission s) (setting s :difficulty) (setting s :upgrades)))
	(if (= (get :mission s) 0) (def g :notice "THE SURGE IS RISING  -  RUN THE PUMPS" :notice_time (dbl 6)))
	(def s :game g :recorded :nil :record :nil :fade +double_1 :elapsed +double_0 :outcome_time +double_0
		:deaths 0 :kills 0 :shots 0 :hits 0)
	(mode-to s :play))

(defun briefing (s mission)
	(def s :mission mission)
	(mode-to s :briefing))

(defun title-press (s key)
	(cond
		((eql key :escape) (def s :quit :t))
		(:t (say s :ui_select)
			(def s :cursor (dec (setting s :unlocked)))
			(mode-to s :missions))))

(defun code-press (s key)
	;the last arrows pressed, and what they spell
	(defq keys (cat (get :keys s) (list key)) keys (slice keys (max 0 (- (length keys) 8)) (length keys)))
	(cond
		((eql keys +code_credits) (setq keys '()) (say s :ui_select) (mode-to s :credits))
		((eql keys +code_all)
			(setq keys '())
			(setting s :unlocked (length *missions*))
			(say s :checkpoint)
			(def s :banner "ALL MISSIONS UNLOCKED" :banner_time +double_3)))
	(def s :keys keys))

(defun volume-move (s row by)
	;the music's or the effects' louder or quieter
	(defq key (if (= row +row_music) :music :effects))
	(setting s key (max 0 (min 10 (+ (setting s key) by)))))

(defun setting-press (s row key)
	;a setting changed by the arrows, or by enter, on and round
	(defq by (if (eql key :left) -1 1))
	(cond
		((= row +row_difficulty)
			(defq keys (map (const first) +difficulties) n (length keys))
			(setting s :difficulty (elem-get keys (% (+ (find (setting s :difficulty) keys) by n) n))))
		((and (eql key :enter) (= (setting s (if (= row +row_music) :music :effects)) 10)) (volume-move s row -10))
		((volume-move s row by))))

(defun missions-press (s key)
	(defq n (length *missions*) rows (+ n +row_size) cursor (get :cursor s))
	(if (find key '(:up :down :left :right)) (code-press s key))
	(cond
		((nql (get :mode s) :missions))
		((eql key :escape) (say s :ui_move) (mode-to s :title))
		((find key '(:up :down))
			(def s :cursor (% (+ cursor rows (if (eql key :up) -1 1)) rows))
			(say s :ui_move))
		((>= cursor n) (setting-press s (- cursor n) key))
		((nql key :enter))
		((mission-open? (get :progress s) cursor) (say s :ui_select) (briefing s cursor))
		((say s :dry_fire))))

(defun paused-press (s key)
	(case key
		((:up :down) (def s :pause_row (- 1 (get :pause_row s))) (say s :ui_move))
		((:left :right) (volume-move s (+ +row_music (get :pause_row s)) (if (eql key :left) -1 1)))
		((:escape :enter) (def s :mode :play))
		(:restart (mission-start s))
		(:quit (mode-to s :missions))
		(:t :nil)))

(defun won-press (s)
	;on from a mission won: the next, or after the last the credits
	(defq next (inc (get :mission s)))
	(cond
		((< (get :outcome_time s) +outcome_wait))
		((= next (length *missions*)) (mode-to s :credits))
		((briefing s next))))

(defun play-press (s key)
	(case (get :status (get :game s))
		(:playing (when (eql key :escape) (say s :ui_move) (def s :mode :paused)))
		(:lost (case key
				(:reload (def s :game (game-retry (get :game s)) :outcome_time +double_0 :fade (dbl 0.6)))
				((:quit :escape) (mode-to s :missions))
				(:t :nil)))
		(:t (if (eql key :enter) (won-press s)))))

(defun session-press (s key)
	; (session-press s key)
	;a key pressed, :up :down :left :right :enter :escape :restart :quit or
	;:reload, a click over a menu an :enter
	(case (get :mode s)
		(:title (if (find key '(:enter :escape)) (title-press s key)))
		(:missions (if (find key '(:up :down :left :right :enter :escape)) (missions-press s key)))
		(:briefing (cond
				((eql key :escape) (say s :ui_move) (mode-to s :missions))
				((and (eql key :enter) (> (get :mode_time s) (dbl 0.3))) (say s :ui_select) (mission-start s))))
		(:credits (when (and (find key '(:enter :escape)) (> (get :mode_time s) +double_1))
				(say s :ui_select)
				(def s :cursor 0)
				(mode-to s :missions)))
		(:paused (paused-press s key))
		(:t (play-press s key))))

(defun tally (s g)
	;what the runner has done, for how it came out
	(each (lambda ((kind &ignore))
			(case kind
				((:shot :carbine_shot :scatter_shot :harpoon_shot) (def s :shots (inc (get :shots s))))
				(:hit (def s :hits (inc (get :hits s))))
				(:machine_death (def s :kills (inc (get :kills s)) :slow +kill_time))
				(:t :nil)))
		(get :events g)))

(defun sway (was by most)
	;the weapon a little behind the head as it turns
	(dbls (+ (* 0.85 was) (* 0.15 (max (neg most) (min most by))))))

(defun outcome (s dt)
	;a game over: its time goes by, and one won is put down, the once
	(defq g (get :game s))
	(def g :events (list) :effects (list))
	(def s :outcome_time (+ (get :outcome_time s) dt)))

(defun game-ended (s g)
	;the step a game was won or lost
	(cond
		((eql (get :status g) :lost) (def s :deaths (inc (get :deaths s))))
		((eql (get :status g) :won)
			(def s :keep :t :record (mission-done (get :progress s) (get :mission s) (n2i (+ (get :elapsed s) +double_1/2))
				(length (get :caches g)))))))

(defun session-step (s dt in)
	; (session-step s dt in)
	;time on by so much, the game's too if it is being played: in what is
	;asked of it, (input-make)
	(setq dt (min dt +step_most))
	(each (lambda ((key by)) (def s key (+ (get key s) by))) (list (list :clock dt) (list :mode_time dt)))
	(count-down s dt :banner_time)
	(count-down s (* dt (dbl 1.4)) :fade)
	(when (eql (get :mode s) :play)
		(defq g (get :game s))
		(cond
			((eql (get :status g) :playing)
				(def s :sway_x (sway (get :sway_x s) (* (dbl -0.0006) (n2d (get :mouse_x in))) (dbl 0.04))
					:sway_y (sway (get :sway_y s) (* (dbl 0.0006) (n2d (get :mouse_y in))) (dbl 0.03))
					:elapsed (+ (get :elapsed s) dt))
				(defq slow (> (get :slow s) +double_0))
				(count-down s dt :slow)
				(game-step g (if slow (* +kill_slow dt) dt) in)
				(tally s g)
				(game-ended s g))
			((outcome s dt)))))

(defun weapon-next (g step)
	; (weapon-next g step) -> weapon
	;the one so many on from the one held, of those the runner has
	(defq had (filter (# (arm-had? g %0)) (map (const first) *arms*)) n (length had))
	(elem-get had (% (+ (find (get :weapon g) had) step n) n)))

(defun score-of (s)
	; (score-of s) -> :title | :victory | :credits | :defeat | :paused | :mission
	;what of the score is to be heard, the last mission's victory the
	;campaign's own
	(defq won (if (= (inc (get :mission s)) (length *missions*)) :credits :victory))
	(case (get :mode s)
		((:title :missions :briefing) :title)
		(:credits won)
		(:paused :paused)
		(:t (case (get :status (get :game s)) (:won won) (:lost :defeat) (:t :mission)))))

(defun rank-of (seconds deaths accuracy)
	; (rank-of seconds deaths accuracy) -> str
	(dbls (cond
			((and (= deaths 0) (< seconds 600.0) (> accuracy 0.6)) "S  FLOODMASTER")
			((and (<= deaths 1) (> accuracy 0.45)) "A  SEAWALL")
			((<= deaths 3) "B  RUNNER")
			("C  SURVIVOR"))))

;module
(export-symbols '(+row_difficulty +row_music +row_effects +row_size session-make menu? shown-game mission-start
	session-press session-step weapon-next score-of rank-of))
(env-pop)
