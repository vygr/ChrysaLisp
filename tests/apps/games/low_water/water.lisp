;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "tests/apps/games/low_water/rooms.inc")
(import "apps/games/low_water/water.inc")

(report-header "Low Water: the surge, the pumps, a lock and the waves")

(defq tick (dbl 0.05) dry (room-of '("#####" "# X #" "##G##" "# P #" "# S #" "#####"))
	lock (room-of '("######" "# X  #" "##G###" "#SPLL#" "# VLL#" "######")))
(defun run-for (g seconds step)
	; (run-for g seconds step) -> g
	(times (n2i (/ (n2d seconds) tick)) (step g tick))
	g)

;the surge
(assert-true "it rises faster the harder the game" (< (flood-rate (game-in dry :difficulty :relaxed))
	(flood-rate (game-in dry)) (flood-rate (game-in dry :difficulty :hard))))
(defq g (run-for (game-in dry) 20 flood-step))
(assert-true "it rises by itself" (close? (get :flood g) (dbl 0.2)))
(run-for g 6 flood-step)
(assert-true "and in a rush" (> (get :flood g) (dbl 0.31)))
(pumps-start g +double_4)
(assert-true "the pumps are heard" (event? g :drain))
(run-for g 3 flood-step)
(assert-eq "they drain it" +double_0 (get :flood g))
(assert-true "and are not ready again for a while" (> (get :pump_cooldown g) (dbl 30)))
(def (game-mission g) :pumps :nil)
(def g :pumping +double_0)
(pumps-start g +double_2)
(assert-eq "in the core they are dead" +double_0 (get :pumping g))
(def (defq g (game-in dry :flood (dbl 0.3))) :finale :purge)
(assert-true "the purge floods the deck to the waist" (close? (get :flood (run-for g 5 flood-step)) (dbl 0.75) (dbl 0.05)))

;drowning
(defq g (run-for (game-in dry :flood (dbl 1.6)) 1 flood-step))
(assert-eq "a breath is held" 100 (get :health g))
(assert-true "the alarm is heard" (event? g :flood_alarm))
(run-for g 9 flood-step)
(assert-list-eq "then the runner drowns" '(:lost :drowned) (list (get :status g) (get :loss_cause g)))
(defq g (run-for (game-in dry :flood (dbl 1.6) :feet (dbl 1.2)) 3 flood-step))
(assert-eq "but not up over it" +double_0 (get :drowning g))
(assert-eq "it climbs no higher than its most" (dbl 1.7) (get :flood (run-for (game-in dry :flood (dbl 1.69)) 5 flood-step)))

;a burst main
(test-cases
	(burst-flow (game-in dry)) +double_1
	(burst-flow (game-in dry :breakers 2)) +double_1/4
	(burst-flow (game-in dry :gate_open :t)) +double_0)

;a lock
(defun crewed (&rest kinds)
	; (crewed kind ...) -> game
	;one of each in the chamber, awake
	(game-in lock :lock_filling :t :gate_open :t
		:machines (map (# (machine-make %0 (dbl 10) (dbl -10) :lift +double_1)) kinds)))
(defq g (run-for (crewed) 3 lock-step))
(assert-true "it fills" (close? (get :lock_level g) (dbl 0.66) (dbl 0.02)))
(run-for g 5 lock-step)
(assert-true "till it is full" (close? (get :lock_level g) +lock_full))
(def g :lock_filling :nil)
(assert-eq "and empties" +double_0 (get :lock_level (run-for g 5 lock-step)))
(defq g (run-for (crewed :crawler :eel :drone :sentinel) 6 lock-step))
(assert-list-eq "a crawler in it is shorted out, not what swims or flies" '(0 3 3)
	(map! (# (get :health %0)) (list (get :machines g)) 0 3))
(assert-true "nor yet a sentinel, taller" (> (get :health (last (get :machines g))) 1))
(assert-eq "a sector with no lock has none" +double_0 (get :lock_level (run-for (game-in dry :lock_filling :t) 1 lock-step)))

;the waves
(defq crest (room-of '(
	"###########"
	"%    X    %"
	"%         %"
	"%   B     %"
	"%      33 %"
	"#####G#####"
	"% P  S    %"
	"###########") :theme +theme_storm))
(defun waved (x z &rest vals)
	; (waved x z [key val] ...) -> g
	;one wave from the west over the runner at a place
	(run-for (apply (const game-in) (cat (list crest :x x :z z :gate_open :t :wave_time (dbl 0.01)) vals)) 5 waves-step))
(assert-eq "in the open it hurts" 86 (get :health (waved (dbl 20) (dbl -6))))
(assert-true "and carries the runner off" (> (get :push_x (waved (dbl 20) (dbl -6))) +double_5))
(assert-eq "in the lee of a crate it does not" 100 (get :health (waved (dbl 13.6) (dbl -9))))
(assert-true "the side it comes from is no shelter" (< (get :health (waved (dbl 10.4) (dbl -9))) 100))
(assert-eq "up on a walkway it goes under" 100 (get :health (waved (dbl 22) (dbl -12) :feet (dbl 1.2))))
(assert-eq "once over it is gone, and another to come" :nil (get :wave_front (waved (dbl 20) (dbl -6))))
(assert-true "sheltered from the west" (sheltered? (game-in crest) (dbl 13.6) (dbl -9) +double_1))
(assert-eq "is not from the east" :nil (sheltered? (game-in crest) (dbl 13.6) (dbl -9) +double_-1))
(defq g (game-in crest :wave_time (dbl 3.02)))
(assert-eq "no horn yet" :nil (wave-coming? g))
(waves-step g tick)
(assert-true "then the horn" (and (wave-coming? g) (event? g :wave_warning)))
(assert-eq "indoors there are none" (dbl 3.02) (get :wave_time (run-for (game-in dry :wave_time (dbl 3.02)) 1 waves-step)))
