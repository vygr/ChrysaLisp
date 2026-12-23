;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "tests/apps/games/low_water/rooms.inc")
(import "apps/games/low_water/machine.inc")

(report-header "Low Water: machines hit, and the runner")

(defq room (room-of '(
	"#######"
	"#  X  #"
	"###G###"
	"#SPLL #"
	"# VLL #"
	"#######")))
(defun game-of (&rest machines)
	; (game-of machine ...) -> game
	(game-in room :machines machines))

(assert-true "a sentinel is the taller" (> (machine-height (machine-make :sentinel +double_0 +double_0))
	(machine-height (machine-make :crawler +double_0 +double_0))))
(assert-eq "a crawler stands on the floor" +double_0 (second (first (machine-box (machine-make :crawler +double_0 +double_0)))))
(assert-true "a drone is where it flies"
	(> (second (first (machine-box (machine-make :drone +double_0 +double_0 :lift +double_2)))) (dbl 1.5)))

;when it is there to be hit
(defq waiting (machine-make :skitter +double_3 (dbl -3) :delay +double_2) g (game-of waiting))
(assert-eq "one lying in wait is not there" :nil (machine-active? g waiting))
(def g :gate_open :t :gate_time +double_3)
(assert-true "it is once its time has come" (machine-active? g waiting))
(defq eel (machine-make :eel (dbl 9) (dbl -9)) g (game-of eel (machine-make :crawler +double_3 (dbl -3))))
(assert-eq "a dry eel is not there" :nil (machine-active? g eel))
(def g :lock_level +double_1)
(assert-true "one in deep water is" (machine-active? g eel))
(assert-eq "but it does not hold the hatch" 1 (threats g))

;a warden's front, facing minus z
(defq warden (machine-make :warden +double_0 +double_0 :health 8))
(assert-true "before it is its front" (front? warden +double_0 +double_-1))
(assert-eq "behind it is not" :nil (front? warden +double_0 +double_1))
(assert-true "its shield turns a round" (turned? warden +double_0 +double_1 +double_-1))
(assert-eq "not from behind" :nil (turned? warden +double_0 +double_1 +double_1))
(assert-true "where its core is" (weak-point? warden +double_0 +double_1 +double_1))
(def warden :mode :vent)
(assert-eq "nor while it vents" :nil (turned? warden +double_0 +double_1 +double_-1))
(assert-true "a sentinel's head" (weak-point? (machine-make :sentinel +double_0 +double_0) +double_0 (dbl 1.6) +double_0))
(assert-eq "not its stand" :nil (weak-point? (machine-make :sentinel +double_0 +double_0) +double_0 +double_1 +double_0))
(assert-true "a crawler's sensor, before it"
	(weak-point? (machine-make :crawler +double_0 +double_0) +double_0 (dbl 0.86) (dbl -0.5)))
(assert-eq "not its back" :nil (weak-point? (machine-make :crawler +double_0 +double_0) +double_0 (dbl 0.86) (dbl 0.5)))

;the rig: all armour but its cores
(defq rig (machine-make :rig +double_0 +double_0 :health 18 :cores '(6 6 6)) g (game-of rig))
(bind '(x y z) (rig-core-place rig 0))
(assert-true "a round off its core is turned" (turned? rig +double_0 +double_1 +double_-1))
(machine-damage g rig 5)
(assert-eq "and does nothing" 18 (get :health rig))
(assert-eq "one into a core is not" :nil (turned? rig x y z))
(machine-damage g rig 9)
(assert-list-eq "that core is gone, no more" '(0 6 6) (get :cores rig))
(assert-eq "the rest left" 12 (get :health rig))
(assert-true "it burst" (event? g :core_burst))
(assert-true "a dead core is armour" (turned? rig x y z))
(each (lambda (core)
		(bind '(x y z) (rig-core-place rig core))
		(turned? rig x y z)
		(machine-damage g rig 6))
	'(1 2))
(assert-true "the last takes the rig" (and (event? g :rig_down) (not (machine-alive? rig))))

;what a hit does
(defq crawler (machine-make :crawler +double_3 (dbl -3) :health 4 :mode :pounce) g (game-of crawler))
(machine-damage g crawler 1)
(assert-true "a hit wakes it, and pounces on" (and (get :alert crawler) (eql (get :mode crawler) :pounce)))
(machine-damage g crawler 1 :t)
(assert-eq "one through its sensor breaks the pounce" :recover (get :mode crawler))
(assert-eq "and is counted" 1 (get :crits g))
(machine-damage g crawler 9)
(assert-eq "it goes to 0 and no less" 0 (get :health crawler))
(assert-true "it is said to die" (event? g :machine_death))
(assert-eq "it sheds something" 1 (length (get :pickups g)))
(machine-damage g crawler 1 :t)
(assert-eq "the dead are not hit" 1 (get :crits g))
(def warden :mode :windup)
(machine-damage g warden 1 :t)
(assert-eq "a warden reared up is staggered into a vent" :vent (get :mode warden))
(test-cases
	(salvage-of :crawler (dbl 0.1)) :repair
	(salvage-of :crawler (dbl 0.9)) :ammo
	(salvage-of :skitter (dbl 0.9)) :nil
	(salvage-of :rig (dbl 0.1)) :nil)

;the runner hit, by how hard the game is and by the plating
(defun left-of (&rest vals)
	; (left-of [key val] ...) -> health
	(runner-damage (defq g (apply (const game-in) (cat (list room) vals))) 20 +double_0 +double_0)
	(get :health g))
(test-cases
	(left-of) 80
	(left-of :difficulty :relaxed) 88
	(left-of :difficulty :hard) 73
	(left-of :upgrades '(:plating)) 83)
(runner-damage (defq g (game-in room :health 10)) 20 +double_1 +double_2)
(assert-eq "none left is lost" :lost (get :status g))
(assert-true "and said so" (event? g :defeat))
(assert-eq "it knows where from" +double_2 (get :damage_z g))
