;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/session.inc")

(report-header "Low Water: the playing of it round the game")

(defq tick (dbl 0.05) idle (input-make))
(defun pass (s n)
	; (pass s n) -> s
	;so many ticks with nothing asked
	(times n (session-step s tick idle))
	s)
(defun press (s &rest keys)
	; (press s key ...) -> s
	;pressed one after another, long enough apart for each to be taken
	(each (# (session-press s %0) (pass s 21)) keys)
	s)
(defun fresh () (session-make (progress-make)))
(defun said (s) (get :says s))
(defun kept (s key) (. (get :progress s) :find key))
(defun begun () (press (fresh) :enter :enter :enter))
(defun ended (status &rest vals)
	; (ended status [key val] ...) -> session
	;a mission begun, and its game left so
	(defq s (begun))
	(apply (const def) (cat (list (get :game s) :status status) vals))
	s)

;the pages, one to the next and back
(test-cases
	(get :mode (fresh)) :title
	(get :mode (press (fresh) :up)) :title
	(get :mode (press (fresh) :enter)) :missions
	(get :mode (press (fresh) :enter :escape)) :title
	(get :mode (press (fresh) :enter :enter)) :briefing
	(get :mode (press (fresh) :enter :enter :escape)) :missions
	(get :mode (begun)) :play
	(get :mode (press (begun) :escape)) :paused
	(get :mode (press (begun) :away)) :paused
	(get :mode (press (begun) :escape :enter)) :play
	(get :mode (press (begun) :escape :quit)) :missions
	(get :quit (press (fresh) :escape)) :t
	(menu? (fresh)) :t
	(menu? (begun)) :nil)
(defq s (press (fresh) :enter :enter))
(def s :mode_time (dbl 0.1))
(session-press s :enter)
(assert-eq "a briefing is not passed by the press that opened it" :briefing (get :mode s))
(assert-eq "the title is over a scene of its own" (get :behind s) (shown-game s))
(defq s (begun))
(assert-eq "the game over its own" (get :game s) (shown-game s))
(assert-eq "with a word of what to do" "THE SURGE IS RISING  -  RUN THE PUMPS" (get :notice (get :game s)))

;the campaign's list
(defq s (press (fresh) :enter :down :enter))
(assert-eq "a locked mission is not begun" :missions (get :mode s))
(assert-true "and says so" (find :dry_fire (said s)))
(assert-eq "up from the first is the last of the settings" (+ (length *missions*) +row_effects) (get :cursor (press (fresh) :enter :up)))
(defq s (press (fresh) :enter :up :left :left :right))
(assert-eq "a volume by its arrows" 9 (kept s :effects))
(assert-true "to be kept" (get :keep s))
(assert-eq "a volume at its most goes round by enter" 0 (kept (press (fresh) :enter :up :enter) :effects))
(assert-eq "and on from there" 1 (kept (press (fresh) :enter :up :enter :enter) :effects))
(assert-eq "none louder than the most" 10 (kept (press (fresh) :enter :up :up :right) :music))
(defq labels (map (const first) +difficulties) s (press (fresh) :enter :up :up :up))
(each (lambda (key) (session-press s :right)) labels)
(assert-eq "the difficulties go round" :standard (kept s :difficulty))
(session-press s :left)
(assert-eq "either way" (elem-get labels (% (+ (find :standard labels) (dec (length labels))) (length labels))) (kept s :difficulty))
(defq s (press (fresh) :enter :up :down :up :down :left :left :right :right))
(assert-eq "the tide opens every mission" (length *missions*) (kept s :unlocked))
(assert-true "and says so" (> (get :banner_time s) +double_0))
(defq s (fresh))
(session-press s :enter)
(each (# (session-press s %0)) '(:left :right :left :right :up :up :down :down))
(assert-eq "the ending may be seen again" :credits (get :mode s))
(session-press s :enter)
(assert-eq "but not left at once" :credits (get :mode s))
(assert-eq "then it is" :missions (get :mode (press (pass s 21) :enter)))

;time and what is made of it
(defq s (begun) was (get :elapsed s) was_x (get :x (get :game s)))
(session-step s tick (input-make :strafe 1 :mouse_x 90 :mouse_y -90))
(assert-true "a mission is timed" (> (get :elapsed s) was))
(assert-true "the runner moves" (nql was_x (get :x (get :game s))))
(assert-true "the weapon lags the turn" (< (get :sway_x s) +double_0))
(assert-true "either way" (< (get :sway_y s) +double_0))
(session-press s :escape)
(defq was (get :elapsed s))
(assert-eq "not while paused" was (get :elapsed (pass s 3)))
(defq s (begun) was (get :elapsed s))
(session-step s (dbl 9) idle)
(assert-true "a long wait is a short step" (< (- (get :elapsed s) was) (dbl 0.06)))
(defq s (begun))
(session-step s tick (input-make :fire :t))
(assert-list-eq "a shot counted" '(1 0) (list (get :shots s) (get :kills s)))

;how a mission comes out
(defq s (ended :playing :health 0) g (get :game s))
(def g :status :lost)
(press s :up)
(assert-eq "a lost game stays till it is asked" :play (get :mode s))
(assert-eq "retried" :playing (get :status (get :game (press s :reload))))
(assert-eq "or left" :missions (get :mode (press (ended :lost) :quit)))
(defq s (ended :won))
(session-press s :enter)
(assert-eq "a win is seen a while" :play (get :mode s))
(pass s 41)
(session-press s :enter)
(assert-list-eq "then the next mission" '(:briefing 1) (list (get :mode s) (get :mission s)))
(defq s (ended :won))
(def s :mission (dec (length *missions*)))
(assert-eq "after the last the credits" :credits (get :mode (press (pass s 41) :enter)))
(defq s (press (begun) :escape) was (get :game s))
(assert-true "a mission begun again is a new game" (nql was (get :game (press s :restart))))

;the score, the weapons, and the rank
(test-cases
	(score-of (fresh)) :title
	(score-of (begun)) :mission
	(score-of (press (begun) :escape)) :paused
	(score-of (ended :won)) :victory
	(score-of (ended :lost)) :defeat
	(weapon-next (mission-begin 0) 1) :carbine
	(weapon-next (mission-begin 0) -1) :carbine
	(weapon-next (mission-begin 2) 1) :scatter
	(rank-of (dbl 500) 0 (dbl 0.7)) "S  FLOODMASTER"
	(rank-of (dbl 700) 0 (dbl 0.7)) "A  SEAWALL"
	(rank-of (dbl 500) 2 (dbl 0.7)) "B  RUNNER"
	(rank-of (dbl 500) 4 +double_1) "C  SURVIVOR")
