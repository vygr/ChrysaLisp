;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the way round a sector: its floor, stairs and walkways as a
; graph of lib/nav, a node each metre where there is room to stand, what a
; look round it in the world of solid.inc finds, each linked to those next
; to it. A drop off a ledge is a link one way, and so is the climb out of a
; lock, for who floats high enough. The gate and a lock's doors are no part
; of the graph: a node beside one says so, and what a link costs, asked as
; a route is found, shuts those of a door that is shut.
;
; What goes there has a Nav of lib/nav: told where it is it follows its
; route, and says what to head for. How it goes is its own.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nav/nav.inc")
(import "./room.inc")

;what a node is beside, the gate or a lock's doors, or in, a lock's chamber
(bits +way 0 (bit gate lock chamber))

;module
(env-push)

;the room a node has round it, and the level it is looked round at, that
;of the balls that walk
(defq +room (dbl 0.4) +look (dbl 0.2) +doors (logior +way_gate +way_lock))

(defun beside (at boxes bit)
	; (beside at boxes bit) -> bit | 0
	(if (some (# (box-over? (first at) (third at) +room %0)) boxes) bit 0))

(defun stand-at (w x z)
	; (stand-at solid x z) -> :nil | y
	;how high one stands at a place, :nil if something round it is too high
	;to be stepped onto from there
	(defq stand +double_0 top +double_0)
	(each (lambda ((id depth way))
			(defq high (box-top (. (get :walls w) :find id)))
			(setq top (max top high))
			;over the middle of it, not beside it
			(if (>= depth +room) (setq stand (max stand high))))
		(. (get :world w) :near (doubles x +look z) +room +solid_walls))
	(and (< stand +stand_most) (<= top (+ stand +room_step)) stand))

(defun ways-link (ways a b)
	; (ways-link ways a b)
	;two places side by side: a step both ways, a drop the one, and up out
	;of a lock's chamber as well, if ever it is full enough
	(bind '(g marks) ways)
	(defq rise (- (second (graph-place g b)) (second (graph-place g a))))
	(if (or (<= rise +room_step) (bits? (elem-get marks a) +way_chamber)) (graph-link g a b :t))
	(if (or (<= (neg rise) +room_step) (bits? (elem-get marks b) +way_chamber)) (graph-link g b a :t)))

(defun ways-make (s)
	; (ways-make sector) -> (graph marks)
	;the graph of a sector, and of each node what it is beside or in
	(bind '((x0 & z0) (x1 & z1) &ignore) (get :floor s))
	(defq w (solid-make s) g (graph) marks (nums) ways (list g marks) nodes (nums) cols (n2i (- x1 x0)) rows (n2i (- z1 z0))
		same (lambda (a b) (and (>= b 0) (= (second (graph-place g a)) (second (graph-place g b)))
			(not (bits? (logior (elem-get marks a) (elem-get marks b)) +way_gate +way_lock)))))
	(times rows
		(defq z (+ z0 (n2d (!)) +double_1/2))
		(times cols
			(defq x (+ x0 (n2d (!)) +double_1/2) stand (stand-at w x z))
			(cond
				(stand (push nodes (graph-node g (defq at (doubles x stand z))))
					(push marks (logior (beside at (list (get :gate s)) +way_gate) (beside at (get :lock_doors s) +way_lock)
						(if (some (# (box-over? x z +double_0 %0)) (get :locks s)) +way_chamber 0))))
				((push nodes -1)))))
	(each! (lambda (a)
			(defq i (!) col (% i cols) row (/ i cols) at (lambda (c r) (if (and (< -1 c cols) (< r rows)) (elem-get nodes (+ c (* r cols))) -1)))
			(when (>= a 0)
				(defq right (at (inc col) row) down (at col (inc row)) left (at (dec col) row))
				(if (>= right 0) (ways-link ways a right))
				(if (>= down 0) (ways-link ways a down))
				;and across a corner, all four of the one height with no door by
				(each (lambda ((side corner))
						(and (>= corner 0) (>= down 0) (same a side) (same a down) (same a corner) (graph-link g a corner)))
					(list (list right (at (inc col) (inc row))) (list left (at (dec col) (inc row)))))))
		(list nodes))
	ways)

(defun ways-of (g)
	; (ways-of g) -> (graph marks)
	;of the sector a game is in, made the first time a way is wanted
	(defq s (game-sector g))
	(unless (get :ways s) (def s :ways (ways-make s)))
	(get :ways s))

(defun route-cost (g a b)
	; (route-cost graph a b) -> :nil | double
	;what the link from a to b costs who asks, (route-find): :nil beside a
	;door that is shut, up or down off the floor for one that does not
	;climb, and up out of a lock not full enough to be floated up
	(defq from (graph-place g a) to (graph-place g b) ya (second from) yb (second to))
	(cond
		((/= 0 (logand (logior (elem-get way_marks a) (elem-get way_marks b)) way_shut)) :nil)
		((and (not way_climbs) (or (> ya +double_0) (> yb +double_0))) :nil)
		((> (- yb (if (bits? (elem-get way_marks a) +way_chamber) (max ya way_floats) ya)) +room_step) :nil)
		((vec-dist from to))))

(defun flat (at)
	; (flat at) -> place
	;a place as one on a map, as a route once found is followed: how high
	;one swims, jumps or stands along it is no part of how far along one is
	(doubles (first at) +double_0 (third at)))

(defun route-find (nav from to via)
	; (route-find nav from to via) -> path
	;a Nav's :route_fn: the route of least cost of its game's sector as it
	;is now; straight there if there is none, as what is in the way is slid
	;along, so nothing stands still for want of a way
	(defq game (get :game nav) way_climbs (get :climbs nav) way_floats (- (get :lock_level game) +room_float)
		way_shut (logior (if (get :gate_open game) 0 +way_gate) (if (lock-shut? game) +way_lock 0)))
	(bind '(g way_marks) (ways-of game))
	;one that does not climb goes to the floor nearest who is up off it
	(defq ok (if way_climbs :nil (lambda (g node) (= (second (graph-place g node)) +double_0)))
		a (graph-nearest g from ok) b (graph-nearest g to ok)
		nodes (and a b (graph-route g a b (const route-cost))))
	(cond
		(nodes (defq places (graph-places g nodes))
			;not back to the nearest if the next can be gone straight to; no
			;further on than that, there may be a fall between
			(and (> (length places) 1) (clear-walk? game from (second places) (get :wide nav))
				(setq places (rest places)))
			(nav-path-smooth (nav-path-resample (map (const flat) (cat (list from) places (list to))) (get :step nav)) (get :smooth nav)))
		((list (flat from) (flat to)))))

(defun route-make (kind &optional climbs)
	; (route-make kind [climbs]) -> nav
	;what follows a route, a :runner or a machine of a kind, climbing stairs
	;and dropping off ledges, or not. The widest goes as what a route has
	;room for, and slides by
	(defq nav (Nav (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_-1)))
	(def nav :route_fn (const route-find) :climbs climbs :wide (min +room (. *widths* :find kind)) :step +double_1/2 :smooth 1 :predict +double_0
		:lead_least (dbl 0.7))
	nav)

(defun route-ask (nav g from to)
	; (route-ask nav g from to)
	;a route from a place to another asked for, in a game as it is now
	(def nav :game g :at from)
	(. nav :go to)
	(def nav :game :nil))

(defun route-next (nav at)
	; (route-next nav at) -> :nil | place
	;what to head for along its route from where it is now, on the map
	(def nav :at (flat at))
	(nav-aim-follow nav +double_0))

;module
(export-symbols '(ways-make ways-of route-make route-ask route-next))
(env-pop)
