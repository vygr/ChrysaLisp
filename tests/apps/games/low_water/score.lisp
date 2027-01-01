;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(report-header "Low Water: the score, its layers, its pieces, its beds")

(import "apps/games/low_water/score.inc")

;tracks that are not there: each its name, and every sample of it a number
;of its own, so what is heard in a block says what was read; and what was
;read, and from where
(defq *files* '(("mission_exploration" 1) ("mission_tension" 10) ("mission_combat" 100)
		("core_exploration" 1) ("core_tension" 10) ("core_combat" 100) ("core_boss" 1000)
		("title" 5) ("victory" 7) ("defeat" 9) ("credits" 11) ("under" 0) ("bed_0" 0) ("bed_1" 0) ("bed_6" 0))
	reads (list))

(defun fake-open (name) (some (# (if (eql (first %0) name) %0)) *files*))

(defun fake-read ((name level) at length round)
	(push reads (list name at))
	(defq x (fill (doubles) +score_block (n2d level)))
	(list x x))

(defun fresh () (setq reads (list)) (score-make fake-open fake-read))

(defun blocks (score n &rest state)
	;so many blocks, things being so: the last sample of the last
	(score-hear score (apply (const score-state) state))
	(defq out :nil)
	(times n (setq out (score-block score)))
	(n2i (+ (last (first out)) +double_1/2)))

(defun seconds (n) (n2i (/ (n2d n) +score_time)))

(defun heard () (unique (sort (map (const first) reads) (const cmp))))

(defq second_ (seconds 1) score (fresh))

(assert-eq "nothing at first but the title coming in" :t (< (blocks score 1 :title) 5))
(assert-eq "all of it after its fade" 5 (blocks score (* 2 second_) :title))
(assert-list-eq "and no bed under a title" '("title") (heard))

;a mission: hushed, then a layer more on a bar line and not before
(setq score (fresh))
(assert-eq "the hush alone" 1 (blocks score second_ :mission))
(assert-eq "the fight waits for the bar" 1 (blocks score 10 :mission :intensity 2))
(assert-eq "and is in after it, all three" 111 (blocks score (* 3 second_) :mission :intensity 2))
(assert-eq "goes again, the bar after" 1 (blocks score (* 14 second_) :mission))

;a fight over before the bar line is heard for that bar all the same
(setq score (fresh))
(blocks score 5 :mission)
(blocks score 5 :mission :intensity 1)
(assert-eq "the hardest since the last line" 11 (blocks score (* 3 second_) :mission))

;a layer that is not heard is not read
(setq score (fresh))
(blocks score 10 :mission)
(assert-list-eq "the bed and the hush" '("bed_0" "mission_exploration") (heard))

;the layers are together: each block of each is read from one place
(setq score (fresh))
(blocks score second_ :mission :intensity 2)
(assert-eq "from one place" :t
	(every (# (= (% (second %0) +score_block) 0)) (filter (# (starts-with "mission" (first %0))) reads)))
(defq places (lambda (name) (map (const second) (filter (# (eql (first %0) name)) reads))))
(assert-list-eq "the same places" (places "mission_exploration") (places "mission_combat"))

;the last stand of the core
(setq score (fresh))
(assert-eq "its own fight in place of the other" 1011 (blocks score (* 3 second_) :mission :mission 3 :boss :t))
(setq score (fresh))
(assert-eq "no such layer elsewhere" 1 (blocks score second_ :mission :mission 0 :boss :t))

;the stingers, and what follows
(setq score (fresh))
(blocks score second_ :mission)
(assert-eq "a defeat at once, as loud as it is, the hush gone" 9 (blocks score second_ :defeat))
(assert-eq "the once" 0 (blocks score (* 5 second_) :defeat))
(assert-eq "back to the mission" 1 (blocks score second_ :mission))
(assert-eq "a victory" 7 (blocks score second_ :victory))
(assert-eq "runs on into the title" 5 (blocks score (* 14 second_) :victory))
(assert-eq "which goes on as the title" 5 (blocks score 1 :title))
(assert-eq "the credits" 11 (blocks score second_ :credits))

;paused
(setq score (fresh))
(blocks score (* 2 second_) :title)
(assert-eq "quieter, what there is goes on" 2 (blocks score (* 2 second_) :paused))

;how loud it is set, a warning, and the water
(setq score (fresh))
(assert-eq "the music off" 0 (blocks score second_ :mission :music +double_0))
(setq *files* '(("mission_exploration" 1000) ("bed_0" 0) ("bed_1" 500) ("bed_6" 300) ("under" 100) ("title" 0) ("defeat" 0)))
(setq score (fresh))
(blocks score second_ :mission)
(assert-eq "under a warning" 560 (blocks score second_ :mission :warning :t))
(assert-eq "and after it" 1000 (blocks score (* 5 second_) :mission))
(setq score (fresh))
(assert-eq "with the head under, less of it and the heart" 620 (blocks score (* 2 second_) :mission :under :t))
(assert-eq "the harder as the runner drowns" 680 (blocks score second_ :mission :under :t :drowning +double_10))
(assert-eq "out of it" 1000 (blocks score (* 5 second_) :mission))

;the beds
(setq score (fresh))
(assert-eq "the place's bed" 500 (blocks score (* 14 second_) :mission :theme 1 :music +double_0))
(assert-eq "another's place, half over" :t (< 330 (blocks score (- second_ 1) :mission :theme 6 :music +double_0) 470))
(assert-eq "and over" 300 (blocks score (* 2 second_) :mission :theme 6 :music +double_0))
(assert-eq "as loud as the effects are set" 150 (blocks score 1 :mission :theme 6 :music +double_0 :effects +double_1/2))
(setq reads (list))
(blocks score second_ :mission :theme 6)
(assert-eq "the first let go of" :nil (find "bed_1" (heard)))
(assert-eq "quieter under a stinger" 105 (blocks score (* 14 second_) :defeat :theme 6))

;muffled is smooth from block to block: a level stays that level
(setq score (fresh))
(blocks score (* 2 second_) :paused)
(blocks score (* 2 second_) :mission)
(assert-eq "nothing heard of the joins" 400 (blocks score (* 2 second_) :paused))
(assert-eq "the first sample as the last" 400 (n2i (+ (first (first (score-block score))) +double_1/2)))
