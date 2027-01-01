;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "./rooms.inc")
(import "apps/games/low_water/route.inc")

(report-header "Low Water: the way round a sector")

(defq stairs (room-of '(
	"#######"
	"#  X  #"
	"#     #"
	"###G###"
	"# P B #"
	"#S1233#"
	"#######"))
	g (game-in stairs))
(bind '(ways marks) (ways-of g))
(defun node-at (x z)
	; (node-at x z) -> :nil | node
	;the node just there
	(some (lambda ((nx & nz)) (if (< (flat-dist x z nx nz) (dbl 0.1)) (!))) (first ways)))
(defun linked? (a b)
	; (linked? a b) -> :nil | :t
	(if (find b (graph-links ways a)) :t))

;the graph
(assert-true "made the once" (eql (weak-ref ways) (weak-ref (first (ways-of (game-in stairs))))))
(assert-eq "no one stands in a wall" :nil (node-at +double_0 +double_0))
(assert-eq "a node on a stair is as high as it" (dbl 0.4) (second (graph-place ways (node-at (dbl 6) (dbl -15)))))
(assert-true "side by side they are linked, and across a corner"
	(and (linked? (node-at +double_3 (dbl -12)) (node-at (dbl 4) (dbl -12))) (linked? (node-at +double_3 (dbl -12)) (node-at (dbl 4) (dbl -13)))))
(defq up (node-at (dbl 14) (dbl -14)) down (node-at (dbl 14) (dbl -13)))
(assert-list-eq "a ledge is dropped off, not climbed" '(:t :nil) (list (linked? up down) (linked? down up)))
(assert-list-eq "a step is both" '(:t :t) (list (linked? (node-at (dbl 4) (dbl -15)) (node-at (dbl 5) (dbl -15)))
	(linked? (node-at (dbl 5) (dbl -15)) (node-at (dbl 4) (dbl -15)))))
(assert-eq "no node where there is no room, a crate by a wall" :nil (node-at (dbl 12) (dbl -13)))
(assert-true "what is beside the gate says so" (bits? (elem-get marks (node-at (dbl 9) (dbl -9))) +way_gate))

(defun arrives? (g x z tx tz climbs)
	; (arrives? g x z tx tz climbs) -> :nil | :t
	;walked by the world along its route, does one come there
	(def g :x x :z z :feet (ground-at g x z) :go_x :nil)
	(defq nav (route-make (if climbs :runner :crawler) climbs) left 900)
	(route-ask nav g (doubles x (get :feet g) z) (doubles tx (ground-at g tx tz) tz))
	(while (and (> (flat-dist (get :x g) (get :z g) tx tz) (dbl 0.4)) (> (-- left) 0))
		(bind '(ax & az) (route-next nav (doubles (get :x g) (get :feet g) (get :z g))))
		(defq dx (- ax (get :x g)) dz (- az (get :z g)) w (max (dbl 0.01) (flat-dist +double_0 +double_0 dx dz)))
		(walk-go g (/ (* +double_3 dx) w) (/ (* +double_3 dz) w))
		(walkers-step g (dbl 0.0166667))
		(def g :feet (ground-at g (get :x g) (get :z g) (get :feet g))))
	(> left 0))

(assert-true "round the crate" (arrives? g (dbl 9) (dbl -12) (dbl 15) (dbl -12) :t))
(assert-true "up the stairs" (arrives? g +double_3 (dbl -12) (dbl 15) (dbl -15) :t))
(assert-eq "not for one that does not climb" :nil (arrives? g +double_3 (dbl -12) (dbl 15) (dbl -15) :nil))
(defq nav (route-make :runner :t))
(route-ask nav g (dvec 14 1.2 -13.45) (dvec 14 0.0 -11))
(assert-true "on the lip of a ledge it is on, not back" (> (third (route-next nav (dvec 14 1.2 -13.45))) (dbl -13.45)))
(route-ask nav g (dvec 9 0.0 -12) (dvec 9 0.0 -3))
(assert-eq "through a shut gate there is no way, only straight there" 2 (length (get :path nav)))
(def g :gate_open :t)
(assert-true "from hard against a corner of its way too" (arrives? g (dbl 10.74) (dbl -10.76) (dbl 9) (dbl -6) :t))
(assert-true "through an open one there is" (arrives? g +double_3 (dbl -12) +double_3 (dbl -3) :nil))
(assert-eq "no game is kept by a route" :nil (get :game nav))

;a stair by the wall to a walkway along it: up it, not straight across
(defq g (game-in (room-of '("#########" "#33333X3#" "#2      #" "#1      #" "###G#####" "#S P    #" "#########"))))
(assert-true "from the side of a stair on up it" (progn
	(def g :gate_open :t)
	(and (arrives? g (dbl 9) (dbl -9) (dbl 15) +double_-3 :t) (arrives? g (dbl 4.2) (dbl -6) (dbl 15) +double_-3 :t))))

;a lock, a walkway at its side: up out of it only when it is full
(defq g (game-in (room-of '("#######" "#  X  #" "###G###" "#PLLL3#" "#SLLL3#" "#######")) :gate_open :nil))
(defq nav (route-make :runner :t))
(defun out-of-lock (level)
	; (out-of-lock level) -> places
	;of the route from the chamber onto the walkway, 2 if there is none
	(def g :lock_level level)
	(route-ask nav g (dvec 9 0.0 -12) (dvec 15 1.2 -12))
	(length (get :path nav)))
(assert-eq "dry one can not climb out" 2 (out-of-lock +double_0))
(assert-true "full one is floated out" (> (out-of-lock (dbl 1.22)) 2))
(assert-true "one afloat by the side heads for it" (> (first (route-next nav (dvec 13.2 0.77 -12))) (dbl 13.4)))

;a lock's door
(defq g (game-in (room-of '("#######" "#  X  #" "###G###" "#PLLD #" "#SLL# #" "#######"))))
(defun past-door (filling)
	; (past-door filling) -> places
	(def g :lock_filling filling)
	(route-ask (defq nav (route-make :crawler)) g (dvec 9 0.0 -12) (dvec 15 0.0 -12))
	(length (get :path nav)))
(assert-true "open, through it" (> (past-door :nil) 2))
(assert-eq "shut, no way" 2 (past-door :t))
