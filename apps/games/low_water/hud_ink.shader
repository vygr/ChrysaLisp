;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what is written over the picture, a pixel shader, for
; hud_vertex.shader: the dots of a letter, five across and seven down, each
; a bit of a number, five bits to a row, the top row the least; a plain
; rectangle has all of them. A colour whose alpha is over 1 is a wash, all
; of 1 less at the bottom and gone at the top, one under 0 the other way.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defseen)

(defvarying :vec2 cell mark)
(defvarying :vec4 colour)

(defun main :vec4 (:vec2 frag)
	(defq row (clamp (floor (* 7.0 (:y cell))) 0.0 6.0) column (clamp (floor (* 5.0 (:x cell))) 0.0 4.0)
		all (floor (+ (:x mark) 0.5)) alpha (:w colour))
	(when (> row 3.5)
		(setq all (floor (+ (:y mark) 0.5)) row (- row 4.0)))
	(cond
		((> row 2.5) (setq all (floor (/ all 32768.0))))
		((> row 1.5) (setq all (floor (/ all 1024.0))))
		((> row 0.5) (setq all (floor (/ all 32.0)))))
	(setq all (mod all 32.0))
	(cond
		((< column 0.5) (setq all (floor (/ all 16.0))))
		((< column 1.5) (setq all (floor (/ all 8.0))))
		((< column 2.5) (setq all (floor (/ all 4.0))))
		((< column 3.5) (setq all (floor (/ all 2.0)))))
	(cond
		((> alpha 1.0) (setq alpha (* (- alpha 1.0) (:y cell))))
		((< alpha 0.0) (setq alpha (* (- alpha) (- 1.0 (:y cell))))))
	(vec4 (:xyz colour) (* alpha (mod all 2.0))))
