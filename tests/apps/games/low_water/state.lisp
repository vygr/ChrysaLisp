;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/state.inc")

(report-header "Low Water: a game's state and a machine's")

(defq drone (machine-make :drone +double_1 +double_2 :health 2) g (game-make :machines (list drone) :flood +double_1))

(test-cases
	(get :health drone) 2
	(get :health (machine-make :crawler +double_0 +double_0)) 3
	(get :mode drone) :nil
	(machine-alive? drone) :t
	(machine-alive? (machine-make :eel +double_0 +double_0 :health 0)) :nil
	(get :flood g) +double_1
	(get :weapon g) :sidearm
	(upgraded? g :plating) :nil
	(upgraded? (game-make :upgrades '(:plating)) :plating) :t)
(assert-eq "the eye is over the feet" (+ +double_1 (get :stance g)) (eye-height (game-make :feet +double_1)))

;a copy is a game of its own
(defq c (game-copy g))
(def c :flood +double_0)
(def (first (get :machines c)) :health 0)
(emit c :shot)
(assert-eq "the copy's water is its own" +double_1 (get :flood g))
(assert-eq "and its machines" 2 (get :health drone))
(assert-eq "and its events" 0 (length (get :events g)))
(assert-eq "a machine's copy too" :drone (get :kind (machine-copy drone)))

;the same luck from the same seed
(defq a (game-make) b (game-make) rolls (map! (lambda () (roll a)) '() 0 200))
(assert-list-eq "a seed's luck is the one luck" rolls (map! (lambda () (roll b)) '() 0 200))
(assert-true "each 0 to 1" (every (# (and (<= +double_0 %0) (< %0 +double_1))) rolls))
(assert-true "and all over" (and (some (# (< %0 (dbl 0.1))) rolls) (some (# (> %0 (dbl 0.9))) rolls)))

(emit g :shield +double_1 +double_2)
(effect g :muzzle :carbine)
(assert-true "what was said is known" (event? g :shield))
(assert-eq "what was not is not" :nil (event? g :shot))
(assert-list-eq "an event's place" (list :shield +double_1 +double_2) (first (get :events g)))
(assert-list-eq "an effect whole" '(:muzzle :carbine) (first (get :effects g)))

(def g :shot_time +double_1 :hit_time (dbl 0.25))
(count-down g +double_1/2 :shot_time :hit_time)
(assert-eq "a clock runs down" +double_1/2 (get :shot_time g))
(assert-eq "to 0 and no less" +double_0 (get :hit_time g))
(at-least g :shake +double_1/2)
(at-least g :shake +double_1/4)
(assert-eq "at least the most asked" +double_1/2 (get :shake g))

;how hard it is
(test-cases
	(difficulty-of (game-make) +difficulty_label) "STANDARD"
	(difficulty-of (game-make :difficulty :hard) +difficulty_label) "HARD")
