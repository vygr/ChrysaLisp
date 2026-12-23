;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what is written over the picture, a vertex shader, for
; hud_ink.shader: an instance is a rectangle of the screen, its left and
; its top, its width and height in pixels, its colour, and the dots of the
; letter in it, two numbers, the four rows at its top and the three under.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :vec2 frame)

(defattr :vec2 corner)

(definstance :vec4 at ink)
(definstance :vec2 dots)

(defvarying :vec2 cell mark)
(defvarying :vec4 colour)

(defun main :vec4 ()
	(defq p (/ (+ (:xy at) (* corner (:zw at))) frame))
	(setq cell corner colour ink mark dots)
	(vec4 (- (* 2.0 (:x p)) 1.0) (- 1.0 (* 2.0 (:y p))) -0.9999 1.0))
