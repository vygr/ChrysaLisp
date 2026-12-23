;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what things look like, from Anthony Green's scene.lisp and
; platform/data.lisp: the colour and the kind of each stuff there is, the
; light of each theme, the letters stencilled on walls and shown on the
; screen, and the lists a frame is drawn from.
;
; All there is to see is boxes and balls. (box) and (ball) put one on a
; list, an instance of box_vertex.shader's, 14 numbers: on *boxes* what is
; solid, on *balls* what is round, on *wet* a box of water and on *glows*
; what is only light. (sea) puts a sheet of moving water on *seas*, and
; (lamp) a light on *lamps*. The lists are whichever are in scope, so what
; is drawn once and kept, a sector's walls, and what is drawn by itself,
; the weapon held, has lists of its own, (sheets-new).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./space.inc")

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

(defmacro sheets-new ()
	; (sheets-new)
	;new lists to draw on, in the function that asks. *threat* is 1 while
	;what is drawn is part of a machine that is one
	'(defq *boxes* (doubles) *balls* (doubles) *wet* (doubles) *glows* (doubles) *seas* (doubles)
		*lamps* (list) *threat* +double_0))

;how many numbers an instance is
(defq +instance_size 14)

;a theme's row: the fog, the light from above and from below, how thick the
;fog is, and how high the tide left its mark
(defq +themes (list quote (dbls '(
	(0.016 0.026 0.034 0.087 0.109 0.131 0.043 0.043 0.046 0.055 1.05)
	(0.012 0.030 0.036 0.072 0.123 0.138 0.038 0.049 0.049 0.060 1.25)
	(0.034 0.020 0.014 0.131 0.094 0.072 0.052 0.038 0.032 0.065 1.40)
	(0.016 0.034 0.026 0.080 0.131 0.104 0.041 0.052 0.043 0.055 0.90)
	(0.010 0.012 0.018 0.043 0.049 0.067 0.017 0.017 0.023 0.050 1.05)
	(0.010 0.032 0.030 0.060 0.128 0.120 0.030 0.048 0.042 0.062 1.60)
	(0.030 0.036 0.046 0.150 0.165 0.190 0.050 0.052 0.058 0.040 0.70)
	(0.020 0.014 0.030 0.080 0.070 0.120 0.030 0.026 0.040 0.055 1.20)))))

;each stuff, by its +mat number: its colour and the shader's kind of it
(defq +stuffs (list quote (map (# (apply (const doubles) %0)) (dbls '(
	(0.44 0.45 0.45 0.0) (0.50 0.53 0.54 1.0) (0.42 0.46 0.36 2.0) (0.92 0.66 0.10 3.0)
	(0.66 0.14 0.10 2.0) (0.30 1.0 0.72 7.0) (0.06 0.17 0.19 6.0) (1.0 0.66 0.22 7.0)
	(0.20 0.22 0.24 4.0) (0.44 0.54 0.56 1.0) (0.58 0.46 0.38 1.0) (0.42 0.52 0.47 1.0)
	(1.0 0.42 0.10 7.0) (1.0 0.10 0.06 7.0) (0.84 0.93 1.0 7.0) (0.50 0.36 0.26 8.0)
	(0.90 0.70 0.14 2.0) (0.30 0.32 0.33 5.0) (0.30 0.85 1.0 7.0) (1.0 0.16 0.08 7.0)
	(1.0 0.62 0.25 7.0) (0.45 0.55 0.65 7.0) (0.07 0.07 0.08 2.0) (0.38 0.40 0.42 1.0)
	(0.74 0.75 0.72 2.0) (0.16 0.32 0.52 2.0) (0.25 0.27 0.28 2.0) (0.30 0.30 0.30 4.0)
	(0.10 0.11 0.12 4.0) (0.10 0.25 0.27 6.0) (0.70 0.80 1.0 7.0) (0.55 0.10 0.07 2.0)
	(0.42 0.50 0.45 1.0) (0.30 0.52 0.44 8.0) (0.10 0.20 0.12 2.0) (0.12 0.30 0.34 2.0)
	(0.17 0.23 0.13 2.0) (0.40 1.0 0.85 7.0) (0.38 0.40 0.42 1.0) (0.27 0.29 0.35 2.0)
	(0.44 0.24 0.62 2.0))))))

;the letters there are, and each as seven rows of five dots, the most
;significant the left
(defq +glyph_chars (cat "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789.,:;!?-/'%+()<>*#" (char 34) "_=")
	+glyphs ''(
	(14 17 17 31 17 17 17) (30 17 17 30 17 17 30) (14 17 16 16 16 17 14) (30 17 17 17 17 17 30) (31 16 16 30 16 16 31)
	(31 16 16 30 16 16 16) (14 17 16 23 17 17 15) (17 17 17 31 17 17 17) (14 4 4 4 4 4 14) (7 2 2 2 18 18 12)
	(17 18 20 24 20 18 17) (16 16 16 16 16 16 31) (17 27 21 21 17 17 17) (17 25 21 19 17 17 17) (14 17 17 17 17 17 14)
	(30 17 17 30 16 16 16) (14 17 17 17 21 18 13) (30 17 17 30 20 18 17) (15 16 16 14 1 1 30) (31 4 4 4 4 4 4)
	(17 17 17 17 17 17 14) (17 17 17 17 17 10 4) (17 17 17 21 21 27 17) (17 17 10 4 10 17 17) (17 17 10 4 4 4 4)
	(31 1 2 4 8 16 31) (14 17 19 21 25 17 14) (4 12 4 4 4 4 14) (14 17 1 2 4 8 31) (30 1 1 14 1 1 30)
	(2 6 10 18 31 2 2) (31 16 16 30 1 1 30) (14 16 16 30 17 17 14) (31 1 2 4 8 8 8) (14 17 17 14 17 17 14)
	(14 17 17 15 1 1 14) (0 0 0 0 0 12 12) (0 0 0 0 12 4 8) (0 12 12 0 12 12 0) (0 12 12 0 12 4 8)
	(4 4 4 4 4 0 4) (14 17 1 2 4 0 4) (0 0 0 31 0 0 0) (1 1 2 4 8 16 16) (4 4 8 0 0 0 0)
	(24 25 2 4 8 19 3) (0 4 4 31 4 4 0) (2 4 8 8 8 4 2) (8 4 2 2 2 4 8) (2 4 8 16 8 4 2)
	(8 4 2 1 2 4 8) (0 21 14 31 14 21 0) (10 10 31 10 31 10 10) (10 10 0 0 0 0 0) (0 0 0 0 0 0 31)
	(0 0 31 0 31 0 0)))

;module
(env-push)

;the sums of a hash
(defq +hash_from 2166136261 +hash_mul 16777619 +hash_mix 2246822519 +hash_mask 0xffffffff
	+hash_range 100003 +hash_scale (n2d 97))

(defun box (x y z w h d mat &optional yaw glow roll)
	; (box x y z w h d mat [yaw glow roll])
	;a box by its middle and its size, turned about the upright and rolled
	;about its length, glowing if it is a light
	(bind '(r g b kind) (elem-get +stuffs mat))
	(push (cond
			((<= +mat_cyan_glow mat +mat_rain_glow) *glows*)
			((= mat +mat_water) *wet*)
			(*boxes*))
		x y z w h d (ifn yaw +double_0) (ifn roll +double_0) r g b kind (ifn glow +double_0) *threat*))

(defun ball (x y z w h d mat &optional yaw glow)
	; (ball x y z w h d mat [yaw glow])
	;a ball stretched to a size, turned about the upright
	(bind '(r g b kind) (elem-get +stuffs mat))
	(push *balls* x y z w h d (ifn yaw +double_0) +double_0 r g b kind (ifn glow +double_0) (* *threat* +double_2)))

(defun sea (x y z w swell d breaking clear)
	; (sea x y z w swell d breaking clear)
	;a sheet of moving water by its middle, how high its waves are, whether
	;a wave is breaking along it, and how much it hides what is under it
	(bind '(r g b kind) (elem-get +stuffs +mat_flood))
	(push *seas* x y z w swell d (if breaking +double_1 +double_0) +double_0 r g b kind (neg clear) +double_0))

(defun lamp (x y z radius r g b)
	; (lamp x y z radius r g b)
	;a light, how far it reaches and its colour
	(push *lamps* (doubles x y z radius r g b)))

(defun hash01 (&rest vals)
	; (hash01 num ...) -> double
	;a number from 0 to 1 that is always the same for the same numbers, so
	;a wall has the same pipes each time it is seen
	(defq h (reduce (# (logand +hash_mask (* +hash_mul (logxor %0
			(logand +hash_mask (n2i (floor (+ +double_1/2 (* (n2d %1) +hash_scale))))))))) vals +hash_from))
	(/ (n2d (% (logand +hash_mask (* (logxor h (>> h 15)) +hash_mix)) +hash_range)) (n2d +hash_range)))

(defun turned (yaw dx dz)
	; (turned yaw dx dz) -> (x z)
	;a step to the right and back of a thing, as one of the world's
	(defq c (cos yaw) s (sin yaw))
	(list (- (* c dx) (* s dz)) (+ (* s dx) (* c dz))))

(defun glyph-runs (letter)
	; (glyph-runs letter) -> ((row column width) ...)
	;the dots of a letter, each run of them along a row the one, none for
	;one there is not
	(defq runs (list))
	(if (defq index (find letter +glyph_chars)) (each (lambda (dots)
			(defq row (!) from -1)
			(times 6
				(defq on (/= 0 (logand dots (>> 16 (!)))))
				(cond
					((and on (< from 0)) (setq from (!)))
					((nor on (< from 0)) (push runs (list row from (- (!) from))) (setq from -1)))))
		(elem-get +glyphs index)))
	runs)

;module
(export-symbols '(box ball sea lamp hash01 turned glyph-runs))
(env-pop)
