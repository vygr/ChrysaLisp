;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what is written over the picture, a vertex shader, for
; hud_ink.shader: an instance is a rectangle of the screen, its left and
; its top, its width and height in pixels, its colour, and the dots of the
; letter in it, two numbers, the four rows at its top and the three under, and how
; many numbers there were before it: what is written later is nearer, so
; it is over what is under it whichever way the depth test takes a tie.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the width and the height of the page, and how much nearer each number is
(definput :vec3 frame)

(defattr :vec2 corner)

(definstance :vec4 at ink)
(definstance :vec3 dots)

(defvarying :vec2 cell mark)
(defvarying :vec4 colour)

(defun main :vec4 ()
	(defq p (/ (+ (:xy at) (* corner (:zw at))) (:xy frame)))
	(setq cell corner colour ink mark (:xy dots))
	(vec4 (- (* 2.0 (:x p)) 1.0) (- 1.0 (* 2.0 (:y p))) (- -0.965 (* (:z dots) (:z frame))) 1.0))
