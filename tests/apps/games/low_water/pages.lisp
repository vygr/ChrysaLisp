;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/pages.inc")

(report-header "Low Water: what is written over the picture")

(page-new 1280 720)
(defq playing (session-make (progress-make)))
(mission-start playing)
(defun ink-of (what)
	; (ink-of what) -> ((x y w h ...) ...)
	;what a (lambda () ...) writes on a page of its own, a list for each
	(setq *ink* (doubles))
	(what)
	(partition *ink* +ink_size))
(defun wrote (what) (length (ink-of what)))
(defun game-now (&rest vals)
	; (game-now [key val] ...) -> game
	(defq g (mission-begin 0))
	(if (nempty? vals) (apply (const def) (cat (list g) vals)))
	g)

;the ways to write
(assert-eq "a letter is five dots and a gap" 34 (text-wide "ABC" 2))
(assert-eq "nothing has no width" 0 (text-wide "" 2))
(assert-eq "a rectangle is one of them" 1 (wrote (lambda () (rect 1 2 3 4 +red))))
(assert-list-eq "by its left and its top" (map (const n2d) '(1 2 3 4)) (slice (first (ink-of (lambda () (rect 1 2 3 4 +red)))) 0 4))
(assert-eq "a letter one and its shadow, a space none" 4 (wrote (lambda () (text 0 0 1 "A B" +red))))
(assert-eq "plain has no shadow" 2 (wrote (lambda () (text 0 0 1 "A B" +red +double_1 :t))))
(assert-eq "words to the right end there" (n2d 95) (first (second (ink-of (lambda () (text-right 100 0 1 "A" +red))))))
(assert-true "a blink is never out" (every (# (> (beat (n2d %0) (dbl 3)) (dbl 0.09))) '(0 1 2 3 4 5 6 7 8 9)))
(assert-true "every letter of every word is one there is" (every (lambda (m) (every (lambda (line)
	(every (# (or (eql %0 " ") (. *letters* :find %0))) line)) (cat (get :briefing m) (list (get :name m) (get :goal m) (get :epilogue m) (get :outcome m))))) *missions*))

;what to do
(defq g (game-now))
(assert-eq "the sector's own objective" (get :objective (game-sector g)) (objective-of g))
(def g :gate_open :t)
(assert-true "then its machines" (starts-with "CLEAR THE MACHINES  -  " (objective-of g)))
(def g :machines '())
(assert-eq "then the way on" (get :approach (game-sector g)) (objective-of g))
(each (# (def g :finale (first %0)) (assert-eq (str "at its end " (first %0)) (second %0) (objective-of g)))
	'((:defend "REACH THE RELAY") (:purge "SURGE PURGE - RELOAD AND PREPARE") (:reserve "CLEAR THE RESERVE MACHINES")
		(:ready "OPEN THE EVACUATION CHANNEL")))
(assert-eq "no control to hand, no prompt" :nil (prompt-of (game-now)))
(defq g (game-now) panel (get :panel (game-sector g)))
(def g :x (first panel) :z (- (second panel) (dbl 1.2)))
(assert-true "one to hand has" (second (prompt-of g)))

;what is said
(defun words-of (g) (map (const second) (messages-of g)))
(assert-list-eq "the sector come to" (list "SECTOR 1" (get :label (game-sector (game-now)))) (words-of (game-now)))
(assert-list-eq "a notice" '("HELLO") (words-of (game-now :sector_time (dbl 9) :notice "HELLO" :notice_time +double_1)))
(assert-list-eq "that it is saved" '("CHECKPOINT SAVED") (words-of (game-now :sector_time (dbl 9) :saved_time +double_1)))
(assert-list-eq "or nothing" '() (words-of (game-now :sector_time (dbl 9))))
(assert-list-eq "the flood before all of them" '("FLOOD CRITICAL  -  RUN THE PUMPS")
	(words-of (game-now :gate_open :t :flood +double_1 :notice "HELLO" :notice_time +double_1)))

;the words of numbers
(test-cases
	(clock-text 0) "0:00"
	(clock-text 754) "12:34"
	(volume-text "MUSIC" 3) "MUSIC        < ###------- >"
	(volume-text "MUSIC" 0) "MUSIC        < ---------- >"
	(volume-text "MUSIC" 10) "MUSIC        < ########## >")
(defq g (get :game playing))
(def g :status :won :caches '((0 0)))
(def playing :shots 4 :hits 3 :kills 2 :elapsed (dbl 61.4) :record :t)
(. (get :progress playing) :insert :best (list 61 :nil :nil :nil))
(assert-list-eq "how a mission came out" '("1:01  NEW BEST" "1:01" "1/2" "2" "75%" "0" "S  FLOODMASTER")
	(map (const second) (results-of playing g)))

;every page writes, and all of it on the page
(defun page-of (mode &rest vals)
	; (page-of mode [key val] ...) -> ((x y w h ...) ...)
	(defq s (session-make (progress-make)))
	(mission-start s)
	(def s :mode mode :mode_time (dbl 3) :outcome_time (dbl 4) :banner "X" :banner_time +double_1)
	(if (nempty? vals) (apply (const def) (cat (list (get :game s)) vals)))
	(ink-of (lambda () (page-draw s))))
(each (lambda ((name &rest page))
		(defq all (apply page-of page))
		(assert-true (cat name " is written") (> (length all) 60))
		(assert-true (cat name " is on the page") (every (# (and (> (+ (first %0) (third %0)) +double_0) (< (first %0) (n2d *wide*)))) all)))
	'(("the title" :title) ("the campaign" :missions) ("a briefing" :briefing) ("the credits" :credits) ("the game" :play)
		("paused" :paused) ("lost" :play :status :lost :loss_cause :drowned) ("won" :play :status :won)))

;what a game shows more of as it goes
(defq least (length (page-of :play :sector_time (dbl 9))))
(each (lambda ((name &rest vals))
		(assert-true (cat name " shows") (> (length (apply page-of (cat (list :play :sector_time (dbl 9)) vals))) least)))
	(list (list "a hit" :hit_time (dbl 0.1)) (list "a weak point hit" :hit_time (dbl 0.1) :crit_time (dbl 0.1)) (list "a kill" :kill_time (dbl 0.2))
		(list "where a blow was from" :damage_time +double_1 :damage_x (dbl 3) :damage_z (dbl 3))
		(list "a reload" :reload_time (dbl 0.5)) (list "a pickup" :pickup_time +double_1 :pickup_text "+30 HULL")
		(list "a drowning" :flood (dbl 2) :drowning (dbl 0.5)) (list "a purge" :finale :purge :purge_time (dbl 3))
		(list "machines come awake" :gate_open :t)))
