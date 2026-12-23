;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the solid things of its world and the sums on them, from
; Anthony Green's game.lisp. A box of the world is a record, +box: its
; least and its most corner, each a doubles x y z, and what it is made
; of, +mat. The ground is x and z, the way a map goes down is minus z, and
; y is up, in metres. All of it is doubles.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/class/struct.inc")
(import "lib/math/vector.inc")

(enums +box 0
	(enum lo hi mat))

;what a thing is made of, a row of the shader's tables of colour and kind
(enums +mat 0
	(enum floor wall olive hazard red_paint green_light water amber_light)
	(enum gunmetal wall_filter wall_surge wall_control orange_light red_light white_light pipe)
	(enum yellow_paint grate cyan_glow red_glow spark_glow rain_glow rubber ceiling)
	(enum enamel blue_paint wreck steel black_steel flood lightning dark_red)
	(enum tidal_concrete verdigris algae warden_armour eel_skin sea_green walkway core_panel)
	(enum violet_paint))

;collided with but drawn by code of its own, a machine as big as a room;
;and the chest high walls of the storm deck
(defq +mat_hidden +mat_lightning +mat_parapet +mat_ceiling)

(defmacro dbl (val)
	; (dbl val) -> double
	;a number written in the source as a double, made one as it is read
	(n2d val))

(defmacro dbls (&rest body)
	; (dbls form ...) -> val
	;the forms, each number written in them with a point a double, made one
	;as they are read, those of the lists quoted in them too
	(defq todo (list body))
	(while (defq form (pop todo))
		(each (lambda (part)
				(cond
					((fixed? part) (elem-set form (!) (n2d part)))
					((list? part) (push todo part))))
			form))
	(cat '(progn) body))

(defmacro dvec (&rest vals)
	; (dvec val ...) -> doubles
	;a vector, each number written in it a double, made one as it is read
	(cat '(doubles) (map (# (if (or (fixed? %0) (num? %0)) (n2d %0) %0)) vals)))

;module
(env-push)

(defun box-make (x y z width height depth mat)
	; (box-make x y z width height depth mat) -> box
	;a box by its middle and its size
	(defq w (* width +double_1/2) h (* height +double_1/2) d (* depth +double_1/2))
	(list (doubles (- x w) (- y h) (- z d)) (doubles (+ x w) (+ y h) (+ z d)) mat))

(defun box-top (box)
	; (box-top box) -> y
	(second (second box)))

(defun box-over? (x z radius box)
	; (box-over? x z radius box) -> :nil | :t
	;is a round thing on the ground at x z over any of a box
	(bind '((x0 & z0) (x1 & z1) &ignore) box)
	(and (< (- x0 radius) x (+ x1 radius)) (< (- z0 radius) z (+ z1 radius))))

(defun box-ray (from way box most)
	; (box-ray from way box most) -> :nil | along
	(ray-box from way (first box) (second box) most))

(defun approach (val target change)
	; (approach val target change) -> val
	;moved toward a target by no more than change
	(if (< val target) (min target (+ val change)) (max target (- val change))))

(defun turn-wrap (angle)
	; (turn-wrap angle) -> angle
	;an angle as one from minus pi to pi
	(- angle (* +double_2pi (floor (/ (+ angle +double_pi) +double_2pi)))))

(defun heading (dx dz)
	; (heading dx dz) -> yaw
	;the turn that faces a way along the ground, 0 along minus z
	(atan2 dx (neg dz)))

(defun flat-dist2 (x z x1 z1)
	; (flat-dist2 x z x1 z1) -> double
	;how far apart two places of the ground are, squared
	(+ (* (- x x1) (- x x1)) (* (- z z1) (- z z1))))

(defun flat-dist (x z x1 z1)
	; (flat-dist x z x1 z1) -> double
	(sqrt (flat-dist2 x z x1 z1)))

;module
(export-symbols '(box-make box-top box-over? box-ray approach turn-wrap heading flat-dist2 flat-dist))
(env-pop)
