;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "tests/apps/games/low_water/rooms.inc")
(import "apps/games/low_water/arms.inc")

(report-header "Low Water: the runner's arms and what feeds them")

(defq hall (room-of '(
	"#####"
	"# X #"
	"##G##"
	"#   #"
	"# P #"
	"#   #"
	"# S$#"
	"#####"))
	tick (dbl 0.0166667))
(defun hall-game (machines &rest vals)
	; (hall-game (machine ...) [key val] ...) -> game
	;the runner at the hall's near end looking up it at them
	(apply (const game-in) (cat (list hall :yaw +double_pi :machines machines) vals)))
(defun pull (g n &optional weapon reload)
	; (pull g n [weapon reload]) -> g
	;the trigger held for n steps
	(times n (arms-step g tick :t weapon reload))
	g)
(defun wait (g n)
	; (wait g n) -> g
	(times n (arms-step g tick :nil :nil :nil))
	g)
(defun mark (z &rest vals)
	; (mark z [key val] ...) -> machine
	;a sentinel up the hall, wide of the runner's eye height nowhere
	(apply (const machine-make) (cat (list :sentinel (dbl 6) z :health 9) vals)))
(defun aimed-at (g y z)
	; (aimed-at g y z) -> g
	;the runner's eye turned up or down to a height at a z of the hall
	(def g :pitch (atan2 (- y (eye-height g)) (- z (get :z g))))
	g)

;what each holds, and what an upgrade makes of it
(defq plain (hall-game '()) better (hall-game '() :upgrades '(:extended_magazine :quick_reload)))
(test-cases
	(arm-holds plain :carbine) 18
	(arm-holds better :carbine) 24
	(arm-holds better :scatter) 5
	(arm-had? plain :sidearm) :t
	(arm-had? plain :scatter) :nil
	(reserve plain :sidearm) :nil
	(reserve plain :carbine) 36
	(elem-get (arm-of :harpoon) +arm_holds) 1)
(assert-true "a quick reload is quicker" (< (arm-reload better :carbine) (arm-reload plain :carbine)))

;a pull of each
(defq m (mark (dbl -12)) g (pull (aimed-at (hall-game (list m)) +double_1 (dbl -12)) 1))
(assert-eq "a sidearm's round takes one" 8 (get :health m))
(assert-eq "and is gone" 7 (loaded g))
(assert-true "heard as its own" (event? g :shot))
(defq m (mark (dbl -12)) g (pull (aimed-at (hall-game (list m)) (dbl 1.6) (dbl -12)) 1))
(assert-eq "one through its optics two" 7 (get :health m))
(defq g (wait (pull (hall-game '() :weapon :carbine) 1) 12))
(assert-eq "a carbine's pull is three" 15 (loaded g))
(assert-eq "and no more" 0 (get :burst g))
(defq m (mark (dbl -15)) g (pull (aimed-at (hall-game (list m) :weapon :scatter :has_scatter :t) +double_1 (dbl -15)) 1))
(assert-true "a scattergun's pellets are the one hit"
	(and (< (get :health m) 8) (= (length (filter (# (eql (first %0) :hit)) (get :events g))) 1)))
(defq a (mark (dbl -12)) b (mark (dbl -10)) eel_g (hall-game '())
	g (pull (aimed-at (hall-game (list a b) :weapon :harpoon :has_harpoon :t :harpoon_reserve 2) +double_1 (dbl -12)) 1))
(assert-list-eq "a harpoon goes on through its first mark" '(4 6) (list (get :health a) (get :health b)))
(assert-eq "nothing met, nothing hit" :nil (trace-shot eel_g +double_pi +double_0))
(assert-true "but a wall" (event? eel_g :impact))
(assert-true "a round met by a shield is turned" (progn
	(defq w (machine-make :warden (dbl 6) (dbl -12) ) g (hall-game (list w)))
	(and (not (trace-shot g +double_pi (dbl -0.1))) (event? g :shield))))
(def eel_g :flood +double_1/2 :effects (list))
(trace-shot eel_g +double_pi (dbl -0.4))
(assert-list-eq "into the surge a splash and bubbles" '(:shot_splash :bubbles :impact) (map (const first) (get :effects eel_g)))

;loading
(defq g (hall-game '() :weapon :carbine :carbine 4 :carbine_reserve 9))
(arms-step g tick :nil :nil :t)
(assert-true "a reload is heard" (event? g :reload))
(pull g 30)
(assert-eq "there is no shot in the middle of it" 4 (loaded g))
(wait g 40)
(assert-list-eq "it takes all there is" '(13 0) (list (loaded g) (reserve g :carbine)))
(arms-step g tick :nil :nil :t)
(assert-eq "with none left there is none" +double_0 (get :reload_time g))
(defq g (pull (hall-game '() :sidearm 0) 1))
(assert-true "an empty one clicks and reloads" (and (event? g :dry_fire) (event? g :reload)))
(defq g (pull (hall-game '() :weapon :carbine :carbine 0 :carbine_reserve 0) 1))
(assert-eq "with nothing to load, the sidearm" :sidearm (get :weapon g))
(defq g (hall-game '()))
(arms-step g tick :nil :scatter :nil)
(assert-eq "a gun not had is not taken up" :sidearm (get :weapon g))
(arms-step g tick :nil :carbine :nil)
(assert-eq "one that is had is" :carbine (get :weapon g))

;salvage
(defq g (hall-game '() :health 50 :carbine_reserve 85 :pickups
	(list (list :ammo (dbl 6) (dbl -18)) (list :repair (dbl 6) (dbl -18)) (list :ammo (dbl 6) (dbl -9)))))
(pickups-take g)
(assert-list-eq "what is walked over is taken, no more than can be carried"
	'(80 90 1) (list (get :health g) (get :carbine_reserve g) (length (get :pickups g))))
(defq g (hall-game '() :pickups (list (list :repair (dbl 6) (dbl -18)))))
(pickups-take g)
(assert-eq "one who is whole leaves a repair" 1 (length (get :pickups g)))
(defq g (hall-game '() :health 50 :x (dbl 9)))
(times 2 (caches-take g))
(assert-list-eq "a cache is found the once" '(80 54 1) (list (get :health g) (get :carbine_reserve g) (length (get :caches g))))
(assert-true "and known" (cache-found? g 0))
(assert-eq "and said" "SALVAGE CACHE  1/1" (get :notice g))
