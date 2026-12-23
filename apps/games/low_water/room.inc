;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the sector a game is in as it is now, from Anthony Green's
; game.lisp: what is solid, its gate shut or open and its lock; how deep
; the water stands at a place; what a thing that moves slides along and
; steps up; what is in the way of a line; and the way round the walls to a
; place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./levels.inc")
(import "./state.inc")

;how high a step up is taken, how deep a swimmer floats, and how far under
;the water's face an eye is drowning
(defq +room_step (dbl 0.45) +room_float (dbl 0.45) +room_drown (dbl 0.05))

;module
(env-push)

;the highest a thing is stood on, the reach of a foot, a path's grid, a
;mover's place in it, and how far on along a path its next step is
(defq +stand_most +double_2 +foot (dbl 0.12) +cell +double_1/2 +cell_in (dbl 0.05) +path_ahead 3
	;the height of a path's grid's rim
	+rim (dbl 1000)
	;the depth that starts to drag at the legs
	+wade_from (dbl 0.15) +hands (dbl 1.6))

(defun game-mission (g)
	; (game-mission g) -> mission
	(elem-get *missions* (get :mission g)))

(defun game-sector (g)
	; (game-sector g) -> sector
	(elem-get (get :sectors (game-mission g)) (get :sector g)))

(defun last-sector? (g)
	; (last-sector? g) -> :nil | :t
	(= (inc (get :sector g)) (length (get :sectors (game-mission g)))))

(defun lock-shut? (g)
	; (lock-shut? g) -> :nil | :t
	;a lock's gate is shut while the chamber fills or holds water
	(or (get :lock_filling g) (> (get :lock_level g) (dbl 0.02))))

(defun solids (g)
	; (solids g) -> (box ...)
	;all that is in the way now: the walls, the gate till it is open, and a
	;lock's while it is shut. Kept in the game till one of the two changes
	(defq s (game-sector g) open (get :gate_open g) shut (and (nempty? (get :lock_doors s)) (lock-shut? g))
		key (+ (if open 1 0) (if shut 2 0)))
	(bind '(kept_s kept_key kept) (ifn (get :solids g) '(:nil -1 :nil)))
	(cond
		((and (eql kept_s (get :label s)) (= kept_key key)) kept)
		(:t (defq out (cat (if open '() (list (get :gate s))) (if shut (get :lock_doors s) '()) (get :walls s)))
			(def g :solids (list (get :label s) key out))
			out)))

(defun in-lock? (g x z)
	; (in-lock? g x z) -> :nil | :t
	(some (# (box-over? x z +double_0 %0)) (get :locks (game-sector g))))

(defun water-at (g x z)
	; (water-at g x z) -> y
	;how high water stands at a place: the surge, or the lock if higher
	(if (and (> (get :lock_level g) +double_0) (in-lock? g x z))
		(max (get :flood g) (get :lock_level g))
		(get :flood g)))

(defun head-under? (g)
	; (head-under? g) -> :nil | :t
	(> (water-at g (get :x g) (get :z g)) (- (eye-height g) +room_drown)))

(defun water-depth (g)
	; (water-depth g) -> metres
	;of the water the runner stands in
	(max +double_0 (- (water-at g (get :x g) (get :z g)) (get :feet g))))

(defun wade (depth)
	; (wade depth) -> factor
	;how much of a full pace water leaves: all of it below the shins, half
	;at the chest
	(- +double_1 (* +double_1/2 (min +double_1 (max +double_0 (- depth +wade_from))))))

(defun lock-ground (g x z)
	; (lock-ground g x z) -> y
	;what a swimmer in a lock floats at, else the floor
	(if (in-lock? g x z) (max +double_0 (- (get :lock_level g) +room_float)) +double_0))

(defun ground-at (g x z &optional feet)
	; (ground-at g x z [feet]) -> y
	;what the runner would stand on at a place: the floor, a box no higher
	;than a step over the feet, any with none given, or a flooded lock
	(defq most (if feet (+ feet +room_step) +stand_most))
	(reduce (lambda (ground box)
			(defq top (box-top box))
			(if (and (< top +stand_most) (<= top most) (> top ground) (box-over? x z +foot box)) top ground))
		(solids g) (lock-ground g x z)))

(defun move-by (g x z dx dz radius &optional feet)
	; (move-by g x z dx dz radius [feet]) -> (x z)
	;a thing moved along the ground, sliding along what is in its way. What
	;is no more than a step over its feet it walks onto, and what it is
	;already in, a ledge it dropped from, it may step clear of
	(defq most (+ (ifn feet +double_0) +room_step)
		walls (filter (# (nor (<= (box-top %0) most) (box-over? x z radius %0))) (solids g))
		x1 (+ x dx) z1 (+ z dz))
	(if (notany (# (box-over? x1 z radius %0)) walls) (setq x x1))
	(if (notany (# (box-over? x z1 radius %0)) walls) (setq z z1))
	(list x z))

(defun clear-line? (g x y z)
	; (clear-line? g x y z) -> :nil | :t
	;is there nothing solid from a place to the runner's eye
	(defq from (doubles x y z) way (nums-sub (doubles (get :x g) (eye-height g) (get :z g)) from)
		far (max (dbl 0.01) (vec-length way)))
	(setq way (nums-scale way (recip far)))
	(notany (# (box-ray from way %0 far)) (solids g)))

(defun near? (g x z radius)
	; (near? g x z radius) -> :nil | :t
	(< (flat-dist2 (get :x g) (get :z g) x z) (* radius radius)))

(defun in-reach? (g point)
	; (in-reach? g point) -> :nil | :t
	;can the runner's hands get to a control, across the floor and up
	(and point (near? g (first point) (second point) +hands)
		(< (abs (- (get :feet g) (ground-at g (first point) (second point)))) (dbl 0.6))))

(defun path-grid (g radius)
	; (path-grid g radius) -> (cols tops stands)
	;the sector as cells, half a metre each, inside a rim of cells no thing
	;gets over: how high the highest box is that a thing so wide would touch
	;there, under 0 for none, and how high it would stand. Kept in the game
	;for each radius till what is solid changes
	(defq walls (solids g) kept (filter (# (eql (weak-ref (first %0)) (weak-ref walls))) (get :grids g))
		grid (some (# (if (= (second %0) radius) (third %0))) kept))
	(unless grid
		(bind '((x0 & z0) (x1 & z1) &ignore) (get :floor (game-sector g)))
		(defq cols (+ 2 (n2i (/ (- x1 x0) +cell))) rows (+ 2 (n2i (/ (- z1 z0) +cell))) count (* cols rows)
			tops (fill (cap count (list)) count +double_-1) stands (fill (cap count (list)) count +double_0))
		(times cols (elem-set tops (!) +rim) (elem-set tops (- count (inc (!))) +rim))
		(times rows (elem-set tops (* cols (!)) +rim) (elem-set tops (dec (* cols (inc (!)))) +rim))
		(each (lambda (box)
				(bind '((bx0 & bz0) (bx1 & bz1) &ignore) box)
				(defq top (box-top box) stand? (< top +stand_most)
					col0 (max 1 (n2i (/ (- bx0 radius x0) +cell))) col1 (min (dec cols) (+ 3 (n2i (/ (- (+ bx1 radius) x0) +cell))))
					row0 (max 1 (n2i (/ (- bz0 radius z0) +cell))) row1 (min (dec rows) (+ 3 (n2i (/ (- (+ bz1 radius) z0) +cell)))))
				(for row0 row1
					(defq row (!) cz (+ z0 (* +cell (- (n2d row) +double_1/2))) at (* cols row))
					(for col0 col1
						(defq cx (+ x0 (* +cell (- (n2d (!)) +double_1/2))) c (+ at (!)))
						(and (> top (elem-get tops c)) (box-over? cx cz radius box) (elem-set tops c top))
						(and stand? (> top (elem-get stands c)) (box-over? cx cz +cell_in box) (elem-set stands c top)))))
			walls)
		(def g :grids (cat kept (list (list walls radius (setq grid (list cols tops stands)))))))
	grid)

(defun path-step (g x z tx tz &optional radius climb)
	; (path-step g x z tx tz [radius climb]) -> (x z)
	;where to head for next on the shortest way from a place to another
	;round what is solid, over a grid half a metre to a cell; straight for
	;it if there is none. A thing that can climb goes up steps and drops off
	;them, one that can not goes round anything
	(bind '((x0 & z0) (x1 & z1) &ignore) (get :floor (game-sector g)))
	(bind '(cols tops stands) (path-grid g (setd radius (dbl 0.3))))
	(defq count (length tops) from (fill (nums) count -1) rows (/ count cols)
		floats (> (get :lock_level g) +room_float)
		cell (lambda (x z) (+ (max 1 (min (- cols 2) (inc (n2i (/ (- x x0) +cell)))))
			(* cols (max 1 (min (- rows 2) (inc (n2i (/ (- z z0) +cell))))))))
		centre (lambda (c) (list (+ x0 (* +cell (- (n2d (% c cols)) +double_1/2)))
			(+ z0 (* +cell (- (n2d (/ c cols)) +double_1/2)))))
		;how high a cell stands, floated up in a lock
		height (lambda (c)
			(if floats (max (elem-get stands c) (apply (const lock-ground) (cat (list g) (centre c)))) (elem-get stands c)))
		start (cell x z) goal (cell tx tz) queue (nums start) at 0 around (list 1 -1 cols (neg cols)))
	(elem-set from start start)
	(while (and (< at (length queue)) (= (elem-get from goal) -1))
		(defq c (elem-get queue at) here (if climb (height c)))
		(++ at)
		(each (lambda (step)
				(when (and (= (elem-get from (defq n (+ c step))) -1)
						(or (= n goal) (if climb
							(and (<= (- (defq there (height n)) here) +room_step)
								(<= (elem-get tops n) (+ (min here there) +room_step)))
							(< (elem-get tops n) +double_0))))
					(elem-set from n c)
					(push queue n)))
			around))
	(cond
		((= (elem-get from goal) -1) (list tx tz))
		(:t ;back from the goal, the last few cells kept
			(defq c goal back (nums goal))
			(until (= c start) (push back (setq c (elem-get from c))))
			(centre (elem-get back (max 0 (- (length back) +path_ahead)))))))

;module
(export-symbols '(game-mission game-sector last-sector? lock-shut? solids in-lock? water-at head-under? water-depth
	wade ground-at move-by clear-line? near? in-reach? path-step))
(env-pop)
