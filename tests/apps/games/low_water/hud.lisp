;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/hud.inc")

(report-header "Low Water: what is written over the game")

(import "./ink.inc")

;the ways to write
(assert-eq "a letter is five dots and a gap" 34 (text-wide "ABC" 2))
(assert-eq "nothing has no width" 0 (text-wide "" 2))
(assert-eq "a rectangle is one of them" 1 (wrote (lambda () (rect 1 2 3 4 +red))))
(assert-list-eq "by its left and its top" (map (const n2d) '(1 2 3 4)) (slice (first (ink-of (lambda () (rect 1 2 3 4 +red)))) 0 4))
(assert-eq "a letter one and its shadow, a space none" 4 (wrote (lambda () (text 0 0 1 "A B" +red))))
(assert-eq "plain has no shadow" 2 (wrote (lambda () (text 0 0 1 "A B" +red +double_1 :t))))
(assert-eq "words to the right end there" (const (n2d 95)) (first (second (ink-of (lambda () (text-right 100 0 1 "A" +red))))))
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
(defq g (game-now) control (get :panel (game-sector g)))
(def g :x (first control) :z (- (second control) (dbl 1.2)))
(assert-true "one to hand has" (second (prompt-of g)))

;what is said
(defun words-of (g) (map (const second) (messages-of g)))
(assert-list-eq "the sector come to" (list "SECTOR 1" (get :label (game-sector (game-now)))) (words-of (game-now)))
(assert-list-eq "a notice" '("HELLO") (words-of (game-now :sector_time (dbl 9) :notice "HELLO" :notice_time +double_1)))
(assert-list-eq "that it is saved" '("CHECKPOINT SAVED") (words-of (game-now :sector_time (dbl 9) :saved_time +double_1)))
(assert-list-eq "or nothing" '() (words-of (game-now :sector_time (dbl 9))))
(assert-list-eq "the flood before all of them" '("FLOOD CRITICAL  -  RUN THE PUMPS")
	(words-of (game-now :gate_open :t :flood +double_1 :notice "HELLO" :notice_time +double_1)))

;a wash fades up or down, said by the sign of it
(test-cases
	(elem-get (first (ink-of (lambda () (wash 0 10 +red +double_1/2 :t)))) 7) (dbl 1.5)
	(elem-get (first (ink-of (lambda () (wash 0 10 +red +double_1/2 :nil)))) 7) (dbl -0.5)
	(wrote (lambda () (panel 0 0 10 10))) 1
	(wrote (lambda () (text-middle 0 1 "A" +red))) 2
	(wrote (lambda () (text-glow 0 0 2 "A" +red +double_1))) 10)
(assert-true "words across the middle are as far from either side"
	(progn (bind '(x & w &rest &ignore) (last (ink-of (lambda () (text-middle 0 2 "A" +red)))))
		(< (abs (- (+ x x w) (n2d *wide*))) +double_2)))

;the whole of it, as the game goes
(defun hud-ink (g) (length (ink-of (lambda () (hud-draw g)))))
(defq whole (hud-ink (game-now :sector_time (dbl 9))))
(assert-true "a game has its bars and its rounds" (> whole 40))
(assert-true "more of it as the runner drowns" (> (hud-ink (game-now :sector_time (dbl 9) :flood +double_2 :drowning +double_1)) whole))
(assert-true "and with something to say" (> (hud-ink (game-now)) whole))
(assert-true "every rectangle is on the page, or a shake off it" (every (lambda ((x y &rest &ignore))
	(and (< (dbl -80) x (dbl 1360)) (< (dbl -80) y (dbl 800)))) (ink-of (lambda () (hud-draw (game-now))))))
(defq g (mission-begin 3))
(while (not (last-sector? g)) (sector-skip g (inc (get :sector g))))
(def g :sector_time (dbl 9))
(defq shut (hud-ink g))
(def g :gate_open :t)
(assert-true "the rig's cores are over it once its gate is up" (> (hud-ink g) (+ shut 10)))
