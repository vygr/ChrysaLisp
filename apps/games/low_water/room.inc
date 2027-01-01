;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the sector a game is in as it is now, from Anthony Green's
; game.lisp: how deep
; the water stands at a place, what is stood on there, and what is near.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./solid.inc")

;the highest a thing is stood on, how deep a swimmer floats, and how far
;under the water's face an eye is drowning
(defq +stand_most +double_2 +room_float (dbl 0.45) +room_drown (dbl 0.05))

;module
(env-push)

;the reach of a foot, the depth that starts to drag at the legs, and how
;far hands reach
(defq +foot (dbl 0.12) +wade_from (dbl 0.15) +hands (dbl 1.6))

(defun last-sector? (g)
	; (last-sector? g) -> :nil | :t
	(= (inc (get :sector g)) (length (get :sectors (game-mission g)))))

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

(defun near? (g x z radius)
	; (near? g x z radius) -> :nil | :t
	(< (flat-dist2 (get :x g) (get :z g) x z) (* radius radius)))

(defun in-reach? (g point)
	; (in-reach? g point) -> :nil | :t
	;can the runner's hands get to a control, across the floor and up
	(and point (near? g (first point) (second point) +hands)
		(< (abs (- (get :feet g) (ground-at g (first point) (second point)))) (dbl 0.6))))

;module
(export-symbols '(last-sector? in-lock? water-at head-under? water-depth wade ground-at near? in-reach?))
(env-pop)
