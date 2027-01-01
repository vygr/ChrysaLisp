;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/fx.inc")
(import "apps/games/low_water/dressing.inc")
(import "apps/games/low_water/levels.inc")
(import "apps/games/low_water/game.inc")

(report-header "Low Water: what flies about in it")

(defun thrown (fx key) (/ (length (get key fx)) 16))
(defun sector-of (mission sector)
	(defq g (mission-begin mission))
	(while (< (get :sector g) sector) (sector-skip g (inc (get :sector g))))
	(def g :machines (list))
	g)
(defun shown (g &rest effects)
	; (shown g effect ...) -> fx
	;what one step's effects make, before any time
	(def g :effects effects)
	(fx-effects (defq fx (fx-make)) g)
	fx)

;what is thrown is light or solid by what it is
(defq fx (fx-make) o +double_0)
(spray fx :spark 5 o o o +double_1 +double_1 +double_1 (dbl 0.02))
(assert-list-eq "sparks give light" '(0 5) (list (thrown fx :solid) (thrown fx :light)))
(spray fx :debris 3 o o o +double_1 +double_1 +double_1 (dbl 0.02) +mat_wreck)
(assert-list-eq "bits do not" '(3 5) (list (thrown fx :solid) (thrown fx :light)))
(assert-list-eq "the same by luck each time" (get :light fx)
	(progn (spray (defq again (fx-make)) :spark 5 o o o +double_1 +double_1 +double_1 (dbl 0.02)) (get :light again)))

;a light that fades
(defq fx (fx-make) g (sector-of 0 1) dress (dressing-make 0 1))
(flash fx o o o +double_1 +double_1 +double_1 +double_1 (dbl 0.1))
(defq *lamps* (list))
(lamps-flash fx)
(assert-eq "is a lamp" 1 (length *lamps*))
(fx-step fx g (dbl 0.2) dress)
(assert-eq "gone after its time" 0 (length (get :flashes fx)))

;what is seen of what happened
(defq x (get :x g) z (get :z g))
(test-cases
	(> (thrown (shown g (list :shot_splash x o z)) :light) 5) :t
	(length (get :flashes (shown g (list :pickup x z :repair)))) 1
	(length (get :bolts (shown g (list :bolt x o z x o z)))) 1
	(length (get :beams (shown g (list :beam x z x z)))) 1
	(length (get :flashes (shown g '(:breaker)))) 1
	(> (get :flash (shown g '(:surge))) +double_1) :t
	(> (length (get :light (shown g (list :explode x z :crawler)))) 0) :t
	(length (get :light (shown g '(:no_such)))) 0)

;the storm
(defq fx (fx-make) heard 0 dark +double_0)
(times 600 (if (storm-step fx (dbl 0.05)) (++ heard)) (setq dark (max dark (get :flash fx))))
(assert-true "lightning in half a minute" (> dark +double_1/2))
(assert-true "thunder a few times" (<= 1 heard 5))

;the weather of a place, by how much is in the air after a while
(defun after (g dress n)
	(defq fx (fx-make))
	(times n (fx-step fx g (dbl 0.05) dress))
	fx)
(defq deck (sector-of 2 1) wet (after deck (dressing-make 2 1) 30))
(assert-true "rain on the deck" (> (thrown wet :light) 50))
(assert-true "and none is kept once it has fallen" (< (thrown wet :light) 400))
(assert-true "a drip or two within" (< (thrown (after g dress 30) :light) 60))
(def deck :wave_front (get :x deck))
(assert-true "a wave throws more" (> (thrown (after deck (dressing-make 2 1) 30) :light) (thrown wet :light)))
(assert-true "a main lands the further out the harder" (< (main-fall o +double_1) (main-fall o o)))

;a machine badly hurt smokes, a whole one does not
(def g :machines (list (defq m (machine-make :warden (+ x +double_2) z :health 8))) :gate_open :t :gate_time +double_5)
(assert-eq "whole" 0 (thrown (after g dress 30) :solid))
(def m :health 2)
(assert-true "hurt" (> (thrown (after g dress 30) :solid) 0))
