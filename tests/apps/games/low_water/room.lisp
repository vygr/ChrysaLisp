;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "./rooms.inc")
(import "apps/games/low_water/room.inc")

(report-header "Low Water: what is wet, stood on and near in a sector")

;stairs east to a walkway, and a gate to the room behind
(defq stairs (room-of '(
	"#######"
	"#  X  #"
	"#     #"
	"###G###"
	"# P   #"
	"#S1233#"
	"#######"))
	g (game-in stairs))
(test-cases
	(last-sector? g) :t)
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

;a lock, what is in it afloat
(defq g (game-in (room-of '(
	"#######"
	"#  X  #"
	"###G###"
	"#SPLLD#"
	"# VLL #"
	"#######"))))
(assert-true "in the chamber" (in-lock? g (dbl 9) (dbl -9)))
(assert-eq "out of it" :nil (in-lock? g (dbl 3) (dbl -9)))
(def g :lock_level (dbl 1.22))
(assert-true "a swimmer floats" (close? (ground-at g (dbl 9) (dbl -9) +double_0) (dbl 0.77)))
(assert-true "the water is the lock's in it" (close? (water-at g (dbl 9) (dbl -9)) (dbl 1.22)))
(assert-eq "and the surge's out of it" +double_0 (water-at g (dbl 3) (dbl -9)))
