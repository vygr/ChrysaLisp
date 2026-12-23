;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "tests/apps/games/low_water/rooms.inc")
(import "apps/games/low_water/room.inc")

(report-header "Low Water: what is solid, wet and in the way in a sector")

;stairs east to a walkway, and a gate to the room behind
(defq stairs (room-of '(
	"#######"
	"#  X  #"
	"#     #"
	"###G###"
	"# P   #"
	"#S1233#"
	"#######"))
	g (game-in stairs) shut (length (solids g)))
(test-cases
	(get :label (game-sector g)) "TEST"
	(get :name (game-mission g)) "TEST"
	(last-sector? g) :t)
(def g :gate_open :t)
(assert-eq "an open gate is not in the way" (dec shut) (length (solids g)))
(def g :gate_open :nil)

(assert-true "walking stops at a wall" (= (first (move-by g +double_3 (dbl -15) (dbl -1.4) +double_0 +double_1/4)) +double_3))
(assert-list-eq "and slides along it" (list +double_3 (dbl -14.5))
	(move-by g +double_3 (dbl -15) (dbl -1.4) +double_1/2 +double_1/4))
(assert-true "a step up is walked onto" (> (first (move-by g (dbl 4.2) (dbl -15) +double_1/2 +double_0 +double_1/4)) (dbl 4.6)))
(assert-true "two are not" (= (first (move-by g (dbl 7.2) (dbl -15) (dbl 0.2) +double_0 +double_1/4)) (dbl 7.2)))
(assert-true "but from the first one they are"
	(> (first (move-by g (dbl 7.2) (dbl -15) (dbl 0.2) +double_0 +double_1/4 (dbl 0.4))) (dbl 7.2)))
(assert-true "one wedged on a ledge it dropped from steps clear"
	(> (second (move-by g (dbl 12.3) (dbl -15) +double_0 (dbl 0.2) +double_1/4)) (dbl -15)))

(assert-true "the ground is the stair's top" (close? (ground-at g (dbl 6) (dbl -15)) (dbl 0.4)))
(assert-true "of any height with no feet given" (close? (ground-at g (dbl 12) (dbl -15)) (dbl 1.2)))
(assert-eq "but the floor for feet too low to step up" +double_0 (ground-at g (dbl 12) (dbl -15) +double_0))

;the surge, and how it drags
(def g :flood +double_1/2)
(assert-eq "the surge stands all over" +double_1/2 (water-at g +double_3 (dbl -15)))
(assert-eq "as deep as the feet are low" +double_1/2 (water-depth g))
(def g :feet +double_1)
(assert-eq "none of it up over it" +double_0 (water-depth g))
(def g :feet +double_0 :flood (dbl 1.5))
(assert-true "over the eye it drowns" (head-under? g))
(def g :feet (dbl 1.2))
(assert-eq "not up on a walkway" :nil (head-under? g))
(assert-eq "a full pace in a puddle" +double_1 (wade (dbl 0.1)))
(assert-eq "half at the chest" +double_1/2 (wade +double_2))

;reach, across and up
(def g :x (dbl 12) :z (dbl -13) :feet +double_0 :flood +double_0)
(assert-true "near is near" (near? g (dbl 12) (dbl -14) (dbl 1.5)))
(assert-eq "far is not" :nil (near? g (dbl 12) (dbl -15) (dbl 1.5)))
(assert-eq "what is up on a walkway is out of reach from the floor" :nil (in-reach? g (list (dbl 12) (dbl -14))))
(def g :feet (dbl 1.2))
(assert-true "but not from the walkway" (in-reach? g (list (dbl 12) (dbl -14))))
(assert-eq "nothing is in reach of no control" :nil (in-reach? g :nil))

;lines of sight, through the gate's wall and not
(def g :x +double_3 :z (dbl -13) :feet +double_0)
(assert-true "seen across the room" (clear-line? g (dbl 9) +double_1 (dbl -12)))
(assert-eq "not through a wall" :nil (clear-line? g +double_3 +double_1 (dbl -4)))

;the way round: up the stairs for one that climbs, straight at it if there
;is no way at all
(defq step (path-step g +double_3 (dbl -15) (dbl 15) (dbl -15) (dbl 0.3) :t))
(assert-true "one that climbs goes up the stairs" (> (first step) +double_3))
(assert-list-eq "through a shut gate there is no way" (list (dbl 9) (dbl -3))
	(path-step g (dbl 9) (dbl -12) (dbl 9) (dbl -3) (dbl 0.3)))
(def g :gate_open :t)
(defq x +double_3 z (dbl -12) steps 0)
(while (and (> (flat-dist x z +double_3 (dbl -3)) +double_1) (< steps 60))
	(bind '(x z) (path-step g x z +double_3 (dbl -3) (dbl 0.3)))
	(++ steps))
(assert-true "through an open one the way comes there" (< steps 60))

;a lock: its door shut while it holds water, what is in it afloat
(defq g (game-in (room-of '(
	"#######"
	"#  X  #"
	"###G###"
	"#SPLLD#"
	"# VLL #"
	"#######"))) dry (length (solids g)))
(assert-true "in the chamber" (in-lock? g (dbl 9) (dbl -9)))
(assert-eq "out of it" :nil (in-lock? g (dbl 3) (dbl -9)))
(assert-eq "dry it is open" :nil (lock-shut? g))
(def g :lock_filling :t)
(assert-true "filling it is shut" (lock-shut? g))
(assert-eq "and its gate in the way" (inc dry) (length (solids g)))
(def g :lock_level (dbl 1.22))
(assert-true "a swimmer floats" (close? (ground-at g (dbl 9) (dbl -9) +double_0) (dbl 0.77)))
(assert-true "the water is the lock's in it" (close? (water-at g (dbl 9) (dbl -9)) (dbl 1.22)))
(assert-eq "and the surge's out of it" +double_0 (water-at g (dbl 3) (dbl -9)))
