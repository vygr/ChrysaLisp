;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "./rooms.inc")
(import "apps/games/low_water/solid.inc")

(report-header "Low Water: a sector as a world, what is slid along, seen through and shot")

;stairs east to a walkway, and a gate to the room behind
(defq tick (dbl 0.0166667) stairs (room-of '(
	"#######"
	"#  X  #"
	"#     #"
	"###G###"
	"# P   #"
	"#S1233#"
	"#######"))
	g (game-in stairs))
(assert-list-eq "the mission and the sector a game is in" '("TEST" "TEST")
	(list (get :name (game-mission g)) (get :label (game-sector g))))

(defun walked (x z vx vz n &rest vals)
	; (walked x z vx vz n [key val] ...) -> (x z)
	;where the runner is after n steps of going so fast
	(defq g (apply (const game-in) (cat (list stairs :x x :z z) vals)))
	(times n (walk-go g vx vz) (walkers-step g tick))
	(list (get :x g) (get :z g)))
(defun off-by (at x z)
	; (off-by at x z) -> metres
	(flat-dist (first at) (second at) x z))

;walking
(assert-true "nothing in the way, it goes as fast as it would"
	(< (off-by (walked +double_3 (dbl -12) +double_3 +double_0 60) (dbl 6) (dbl -12)) (dbl 0.001)))
(assert-true "a wall stops it, its own width off"
	(< (off-by (walked +double_3 (dbl -12) (dbl -3.6) +double_0 60) (dbl 1.75) (dbl -12)) (dbl 0.01)))
(assert-true "and it slides along it" (< (off-by (walked (dbl 2) (dbl -12) +double_-3 +double_-3 30) (dbl 1.75) (dbl -13.5)) (dbl 0.06)))
(assert-true "past where two boxes of the one wall join as if they did not"
	(< (off-by (walked (dbl 1.76) (dbl -15) +double_-3 +double_3 60) (dbl 1.75) (dbl -12)) (dbl 0.06)))
(assert-true "into a corner it stays in the room"
	(< (off-by (walked +double_3 (dbl -15) (dbl -6) (dbl -6) 60) (dbl 1.75) (dbl -16.25)) (dbl 0.02)))
(assert-true "however fast, not through a wall"
	(< (off-by (walked +double_3 (dbl -12) (dbl -200) +double_0 3) (dbl 1.75) (dbl -12)) (dbl 0.01)))
(assert-true "a step up is walked onto" (> (first (walked (dbl 4) (dbl -15) +double_3 +double_0 20)) (dbl 4.9)))
(assert-true "two are not" (< (first (walked (dbl 7) (dbl -15) +double_3 +double_0 30)) (dbl 7.26)))
(assert-true "but from the first one they are" (> (first (walked (dbl 7) (dbl -15) +double_3 +double_0 30 :feet (dbl 0.4))) (dbl 8.4)))
(assert-true "one beside a ledge it dropped from is put clear of it"
	(>= (second (walked (dbl 12) (dbl -13.4) +double_0 (dbl 0.01) 1)) (dbl -13.26)))
(assert-true "one come down into something may walk out" (> (second (walked (dbl 12) (dbl -13.9) +double_0 +double_3 30)) (dbl -13.3)))
(defq g (game-in stairs :x +double_3 :z (dbl -12)))
(walk-go g +double_3 +double_0)
(times 2 (walkers-step g tick))
(assert-true "it goes only when it is said to" (close? (get :x g) (+ +double_3 (* +double_3 tick))))
(def g :x (dbl 9))
(walk-go g +double_0 +double_3)
(walkers-step g tick)
(assert-true "from wherever the game has put it" (close? (get :x g) (dbl 9)))
(assert-true "and how far it came is known" (close? (get :went g) (* +double_3 tick)))

;machines in the same world
(defq low (machine-make :crawler (dbl 9) (dbl -12)) high (machine-make :drone (dbl 9) (dbl -12)) g (game-in stairs :machines (list low high)))
(times 60 (walk-go low +double_3 +double_-3) (walk-go high +double_3 +double_-3) (walkers-step g tick))
(assert-true "a crawler is kept off the walkway" (> (get :z low) (dbl -13.2)))
(assert-true "a drone goes over it" (< (get :z high) (dbl -14.9)))
(assert-true "and they do not meet each other" (progn
	(def low :x (dbl 6) :z (dbl -12))
	(def high :x (dbl 6.1) :z (dbl -12))
	(walk-go low +double_0 +double_0)
	(walkers-step g tick)
	(close? (get :x low) (dbl 6))))

;the gate, and a line
(defun through? (g)
	; (through? g) -> :nil | :t
	;is the gate's way open to walk and to see along
	(def g :x (dbl 9) :z (dbl -11))
	(times 60 (walk-go g +double_0 +double_5) (walkers-step g tick))
	(list (> (get :z g) (dbl -7)) (progn (def g :z (dbl -12)) (clear-line? g (dbl 9) +double_1 (dbl -6)))))
(defq g (game-in stairs) shut (length (solids g)))
(assert-list-eq "a shut gate is in the way" '(:nil :nil) (through? g))
(def g :gate_open :t)
(assert-list-eq "an open one is not" '(:t :t) (through? g))
(assert-eq "nor one of what is solid" (dec shut) (length (solids g)))
(def g :gate_open :nil)
(assert-list-eq "shut again it is again" '(:nil :nil) (through? g))
(def g :x +double_3 :z (dbl -13))
(assert-true "seen across the room" (clear-line? g (dbl 9) +double_1 (dbl -12)))
(assert-eq "not through a wall" :nil (clear-line? g +double_3 +double_1 (dbl -4)))
(bind '(box along) (line-meets g (dvec 3 1.0 -12) (dvec 1.0 0.0 0.0) (dbl 100)))
(assert-true "what a line meets, and how far along" (and (= +double_3 (box-top (cat (list (first box)) (list (doubles +double_0 +double_3 +double_0)))))
	(close? along (dbl 13.5))))
(assert-eq "nothing no further than it goes" :nil (line-meets g (dvec 3 1.0 -12) (dvec 1.0 0.0 0.0) (dbl 13)))
(assert-list-eq "a way of length 1, and how far" (list (dvec 0.0 0.0 1.0) +double_4) (line-to (dvec 1 1 1) (dvec 1 1 5)))

(assert-true "a way wide enough is gone straight" (clear-walk? g (dvec 3 0.0 -12) (dvec 15 0.0 -12) (dbl 0.4)))
(assert-eq "not one a stair is in the way of, two steps up" :nil (clear-walk? g (dvec 9 0.0 -12) (dvec 9 0.0 -16) (dbl 0.4)))
(assert-true "but along the top of it" (clear-walk? g (dvec 11 1.2 -15) (dvec 15 1.2 -15) (dbl 0.4)))
(assert-list-eq "up a step, not two, and down off a ledge" '(:t :nil :t) (list (clear-walk? g (dvec 3 0.0 -15) (dvec 6 0.4 -15) (dbl 0.4))
	(clear-walk? g (dvec 3 0.0 -15) (dvec 9 0.8 -15) (dbl 0.4)) (clear-walk? g (dvec 12 1.2 -15) (dvec 12 0.0 -12) (dbl 0.4))))

;a round
(defq here (dvec 3 1.0 -12) east (dvec 1.0 0.0 0.0) near (box-make (dbl 6) +double_1 (dbl -12) +double_1 +double_2 +double_1 0)
	far (box-make (dbl 9) +double_1 (dbl -12) +double_1 +double_2 +double_1 0) behind (box-make (dbl 30) +double_1 (dbl -12) +double_1 +double_2 +double_1 0))
(assert-list-eq "it hits the nearest" (list (dbl 2.5) :near) (shot-meets g (list (list :far far) (list :near near)) here east (dbl 40)))
(assert-list-eq "nothing of the last round's is left" (list (dbl 5.5) :far) (shot-meets g (list (list :far far)) here east (dbl 40)))
(assert-list-eq "a wall before what is behind it" (list (dbl 13.5) :nil) (shot-meets g (list (list :behind behind)) here east (dbl 40)))
(assert-eq "or nothing" :nil (shot-meets g '() here east (dbl 5)))

;a lock
(defq g (game-in (room-of '("#######" "#  X  #" "###G###" "#SPLLD#" "# VLL #" "#######"))) dry (length (solids g)))
(assert-eq "dry it is open" :nil (lock-shut? g))
(def g :lock_filling :t)
(assert-true "filling it is shut" (lock-shut? g))
(assert-eq "and its door in the way" (inc dry) (length (solids g)))
(def g :x (dbl 12) :z (dbl -9))
(times 40 (walk-go g +double_4 +double_0) (walkers-step g tick))
(assert-true "so none walks through it" (< (get :x g) (dbl 13.3)))
(def g :lock_filling :nil :lock_level +double_1/2)
(assert-true "nor till it is empty" (lock-shut? g))

;a copy of a game
(defq g (game-in stairs :x +double_3 :z (dbl -12)))
(walk-go g +double_1 +double_0)
(walkers-step g tick)
(defq c (game-copy g))
(assert-eq "has no world of the other's" :nil (get :solid c))
(times 60 (walk-go c +double_3 +double_0) (walkers-step c tick))
(assert-true "and walks alone" (and (> (get :x c) +double_5) (< (get :x g) (dbl 3.1))))

;hatches
(defq hatched (room-of '("#####" "# X #" "#   #" "##G##" "# S #" "# P #" "#####")))
(assert-true "the way out is on the wall nearest it, facing in"
	(every (const close?) (sector-hatch hatched :exit) (list (dbl 6) (dbl -1.5) +double_0 +double_-1)))
(assert-true "found the once" (eql (weak-ref (sector-hatch hatched :exit)) (weak-ref (sector-hatch hatched :exit))))
