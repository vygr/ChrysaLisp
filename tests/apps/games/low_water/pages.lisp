;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/pages.inc")

(report-header "Low Water: what is written over the picture")

(import "./ink.inc")

(defq playing (session-make (progress-make)))
(mission-start playing)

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
