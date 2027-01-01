;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the sector a game is in as a world of lib/physics: its walls,
; its gate and a lock's doors fixed in it, the runner and the machines that
; walk balls of it, and what is seen, shot at or cut by a beam what a line
; cast through it meets.
;
; The balls all go on the one level, low enough to be beside every box that
; stands on the floor, and how high each thing's feet are, the app's to
; know, is said by its mask: a wall's type is the bit of how high its top
; is, and a ball meets the types of those too high for it to step onto, no
; others. So a stair is a wall to who stands at the foot of it but one, and
; none to who is a step below.
;
; A world is made of what a game is, and holds nothing a game does not, so
; a copy of a game, a checkpoint, has none, and is given its own as it is
; first wanted.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/world.inc")
(import "./levels.inc")
(import "./state.inc")

;how high a step up is taken
(defq +room_step (dbl 0.45))

;what a body is: one that walks, a machine as a round has to meet it, and
;from the next bit on a wall, by how high it is
(bits +solid 0 (bit walker target wall))
(defq +solid_walls (neg +solid_wall))

;module
(env-push)

;the grid's cell, a tile; the level the balls go on; how far one goes at
;most in a step of the world, short of the least of them's reach, so none
;is ever past the middle of what it meets
(defq +cell +double_3 +level (dbl 0.2) +stride (dbl 0.12)
	;how wide each that walks is, half of it
	*widths* (scatter (Fmap 7) :runner +double_1/4 :crawler (dbl 0.4) :skitter +double_1/4 :warden (dbl 0.55)
		:eel (dbl 0.3) :drone (dbl 0.35)))

(defun game-mission (g)
	; (game-mission g) -> mission
	(elem-get *missions* (get :mission g)))

(defun game-sector (g)
	; (game-sector g) -> sector
	(elem-get (get :sectors (game-mission g)) (get :sector g)))

(defun lock-shut? (g)
	; (lock-shut? g) -> :nil | :t
	;a lock's gate is shut while the chamber fills or holds water
	(or (get :lock_filling g) (> (get :lock_level g) (dbl 0.02))))

(defun lock-doors (g)
	; (lock-doors g) -> (box ...)
	;those of the sector's lock in the way now
	(if (lock-shut? g) (get :lock_doors (game-sector g)) '()))

(defun solids (g)
	; (solids g) -> (box ...)
	;all that is in the way now: the walls, the gate till it is open, and a
	;lock's doors while they are shut
	(defq s (game-sector g))
	(cat (if (get :gate_open g) '() (list (get :gate s))) (lock-doors g) (get :walls s)))

;;;;;;;;;;;
; the world
;;;;;;;;;;;

(defun box-shape (box)
	; (box-shape box) -> (centre bound)
	(bind '(lo hi &ignore) box)
	(bind '(x y z) (nums-scale (nums-sub hi lo) +double_1/2))
	(list (nums-scale (nums-add lo hi) +double_1/2) (list :box x y z)))

(defun tops-over (tops high)
	; (tops-over tops high) -> mask
	;the walls whose tops are higher than that
	(reduce (# (if (> %1 high) (logior %0 (<< +solid_wall (!))) %0)) tops 0))

(defun walls-fix (w group boxes)
	; (walls-fix w group boxes)
	;boxes in the way, each of the type of how high it is, let go of together
	(bind '(world tops walls) (list (get :world w) (get :tops w) (get :walls w)))
	(each (lambda (box)
			(bind '(centre bound) (box-shape box))
			(. walls :insert (. world :fix group :wall centre bound :type (<< +solid_wall (find (box-top box) tops))
				:mask +solid_walker) box))
		boxes))

(defun walker-met (ball wall way depth stands)
	;a ball in a wall is put out of it, along the ground: as far as it is
	;still in it, once put out of those it met before, so the two boxes of
	;one long wall are no more than one. One come down into the middle of
	;something is let walk out
	(bind '(wx wy wz) way)
	(when (< (abs wy) +double_1/2)
		(bind '(at out) (elem-get (get :balls w) ball))
		(defq by (- depth (nums-dot out (nums-scale way +double_-1))))
		(when (> by +double_0)
			(defq off (doubles (* (neg wx) by) +double_0 (* (neg wz) by)))
			(nums-add out off out)
			(nums-add at off at))))

(defun solid-make (s)
	; (solid-make sector) -> solid
	;the walls of a sector as a world: :world it, :tops how high its boxes
	;are, each the once, :walls of the number of each its box, :balls of
	;the number of each that walks where it is and how far it has been put
	;out of what it met, :who (it thing feet) of each
	(defq all (cat (list (get :gate s)) (get :lock_doors s) (get :walls s)) tops (list)
		world (Physics :nil +cell))
	(each (# (unless (find (box-top %0) tops) (push tops (box-top %0)))) all)
	(def (defq w (env 11)) :world world :sector s :tops tops :walls (Fmap 101) :balls (list) :who (list)
		:gate :nil :lock :nil)
	(. world :on :walker :wall (const walker-met))
	(walls-fix w :walls (get :walls s))
	w)

(defun solid-door (w group shut boxes)
	; (solid-door w group shut boxes)
	;a gate or a lock's doors in the world while they are shut
	(unless (eql shut (get group w))
		(def w group shut)
		(if shut (walls-fix w group boxes) (. (get :world w) :unfix group))))

(defun solid-of (g)
	; (solid-of g) -> solid
	;the world of the sector a game is in, as it is now
	(defq s (game-sector g) w (get :solid g))
	(unless (and w (eql (weak-ref s) (weak-ref (get :sector w))))
		(def g :solid (setq w (solid-make s))))
	(solid-door w :gate (not (get :gate_open g)) (list (get :gate s)))
	(solid-door w :lock (and (lock-shut? g) :t) (get :lock_doors s))
	w)

;;;;;;;
; lines
;;;;;;;

(defun line-to (from to)
	; (line-to from to) -> (way far)
	(defq way (nums-sub to from) far (max (dbl 0.01) (vec-length way)))
	(list (nums-scale way (recip far)) far))

(defun line-meets (g from way far)
	; (line-meets g from way far) -> :nil | (box along)
	;the first wall along a way of length 1, no further than far
	(defq w (solid-of g))
	(if (defq hit (. (get :world w) :cast from way far +double_0 +solid_walls))
		(list (. (get :walls w) :find (first hit)) (second hit))))

(defun clear-line? (g x y z)
	; (clear-line? g x y z) -> :nil | :t
	;is there nothing solid from a place to the runner's eye
	(defq from (doubles x y z))
	(bind '(way far) (line-to from (doubles (get :x g) (eye-height g) (get :z g))))
	(not (line-meets g from way far)))

(defun clear-walk? (g from to wide)
	; (clear-walk? g from to wide) -> :nil | :t
	;can one so wide, half of it, go straight from a place to another, no
	;more than a step up or anything down. A little less than so wide, as it may be up against a wall
	(bind '(x feet z) from)
	(when (<= (second to) (+ feet +room_step))
		(defq w (solid-of g) at (doubles x +level z))
		(bind '(way far) (line-to at (doubles (first to) +level (third to))))
		(not (. (get :world w) :cast at way far (* wide (dbl 0.95)) (tops-over (get :tops w) (+ feet +room_step))))))

(defun shot-meets (g targets from way far)
	; (shot-meets g ((it box) ...) from way far) -> :nil | (along it)
	;what a round meets first, no further than far: a wall, :nil for it, or
	;one of what it may hit, stood in the world where each is just now
	(defq w (solid-of g) world (get :world w) hits (Fmap 11))
	(each (lambda ((it box))
			(bind '(centre bound) (box-shape box))
			(. hits :insert (. world :fix :targets :target centre bound :type +solid_target :mask +solid_target) it))
		targets)
	(defq hit (. world :cast from way far +double_0 (logior +solid_walls +solid_target)))
	(. world :unfix :targets)
	(if hit (list (second hit) (. hits :find (first hit)))))

(defun sector-hatch (s kind)
	; (sector-hatch s :exit | :start) -> (x z nx nz)
	;where a hatch is on the wall nearest the sector's exit or its start,
	;and the way out of that wall into the room
	(defq key (if (eql kind :exit) :exit_hatch :start_hatch))
	(unless (get key s)
		(bind '(x z) (get kind s))
		;nothing lower than a wall
		(defq w (solid-make s) high (tops-over (get :tops w) (dbl 1.99)) from (doubles x +double_1 z) best :nil)
		(each (lambda ((dx dz))
				(defq hit (. (get :world w) :cast from (doubles dx +double_0 dz) +double_4 +double_0 high))
				(and hit (or (not best) (< (second hit) (first best))) (setq best (list (second hit) dx dz))))
			(const (list quote (list (list +double_0 +double_1) (list +double_0 +double_-1)
				(list +double_1 +double_0) (list +double_-1 +double_0)))))
		(bind '(d dx dz) best)
		(def s key (list (+ x (* dx d)) (+ z (* dz d)) (neg dx) (neg dz))))
	(get key s))

;;;;;;;;;
; walking
;;;;;;;;;

(defun walk-go (it vx vz)
	; (walk-go it vx vz)
	;a runner, a game, or a machine would go so fast along the ground in
	;the step of the world to come, (walkers-step)
	(def it :go_x vx :go_z vz))

(defun walker-of (w it kind)
	; (walker-of w it kind) -> (it thing feet)
	;its ball in the world, put there the first time it walks
	(defq who (some (# (if (eql (weak-ref (first %0)) (weak-ref it)) %0)) (get :who w)))
	(unless who
		(defq at (doubles (get :x it) +level (get :z it)) balls (get :balls w)
			thing (. (get :world w) :add :walker at (list :sphere (. *widths* :find kind))
				:type +solid_walker :mask +solid_target))
		(while (<= (length balls) thing) (push balls :nil))
		(elem-set balls thing (list at (doubles +double_0 +double_0 +double_0)))
		(push (get :who w) (setq who (list it thing :nil))))
	who)

(defun walker-ready (w who feet)
	; (walker-ready w who feet)
	;a ball where the game has it, to go as fast as it would, and to meet
	;what is too high to step onto from its feet
	(bind '(it thing was) who)
	(defq mover (. (get :world w) :mover) at (. mover :place thing) v (. mover :velocity thing))
	(elem-set at 0 (get :x it))
	(elem-set at 2 (get :z it))
	(elem-set v 0 (get :go_x it))
	(elem-set v 2 (get :go_z it))
	(unless (eql was feet)
		(elem-set who 2 feet)
		;never none, a machine to be shot is no wall to it
		(. (get :world w) :mask thing (logior +solid_target (tops-over (get :tops w) (+ feet +room_step))))))

(defun walkers-step (g dt)
	; (walkers-step g dt)
	;the runner and every machine that would go, (walk-go), moved on so
	;long all together, each sliding along what is in its way; :went how
	;far each came, and none would go on
	(defq w (solid-of g) world (get :world w)
		going (filter (# (get :go_x (first %0)))
			(cat (list (list g :runner (get :feet g)))
				(map (# (list %0 (get :kind %0) (if (eql (get :kind %0) :drone) +double_2 +double_0))) (get :machines g)))))
	(when (nempty? going)
		(defq most +double_0 whos (map (lambda ((it kind feet))
				(defq who (walker-of w it kind))
				(walker-ready w who feet)
				(setq most (max most (flat-dist +double_0 +double_0 (get :go_x it) (get :go_z it))))
				who)
			going)
			;none so far in one go that it could be through what it meets
			parts (max 1 (n2i (ceil (/ (* most dt) +stride)))))
		(times parts
			(. world :step (/ dt (n2d parts)))
			(each (# (if %0 (nums-sub (second %0) (second %0) (second %0)))) (get :balls w)))
		(each (lambda ((it thing &ignore))
				(bind '(x & z) (. (. world :mover) :place thing))
				(defq v (. (. world :mover) :velocity thing))
				(nums-sub v v v)
				(def it :went (flat-dist (get :x it) (get :z it) x z) :x x :z z :go_x :nil :go_z :nil))
			whos)))

;module
(export-symbols '(*widths* game-mission game-sector lock-shut? solids solid-make solid-of line-to line-meets clear-line? clear-walk?
	shot-meets sector-hatch walk-go walkers-step))
(env-pop)
