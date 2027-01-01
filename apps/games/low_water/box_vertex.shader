;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, a box or a ball, a vertex shader, for scene_lit.shader, from
; Anthony Green's platform/data.lisp. All of the world is boxes and balls
; stretched: one unit mesh of each, and an instance for every one drawn.
; An instance is where its middle is, its size, how far it is turned about
; the upright and rolled about its own length, the colour of what it is
; made of and what kind of stuff that is, how much it glows and whether it
; is part of a machine that is a threat, 1 a box of one, 2 a ball.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;what is drawn to the world, the held weapon by where the eye is and how
;it looks, all else as it is; and the world to the frame
(definput :mat4 stand lens)

(defattr :vec3 corner facing)

(definstance :vec3 at size)
(definstance :vec2 turn)
(definstance :vec4 stuff)
(definstance :vec2 look)

(defvarying :vec3 place normal local extent)
(defvarying :vec4 made)
(defvarying :vec2 shine)
(defvarying :float foam)

(defun turned :vec3 (:vec3 v)
	;rolled about its length, then turned about the upright
	(defq cr (cos (:y turn)) sr (sin (:y turn)) c (cos (:x turn)) s (sin (:x turn))
		x (- (* cr (:x v)) (* sr (:y v))) y (+ (* sr (:x v)) (* cr (:y v))))
	(vec3 (- (* c x) (* s (:z v))) y (+ (* s x) (* c (:z v)))))

(defun main :vec4 ()
	(defq l (* corner size 0.5) p (* stand (vec4 (+ at (turned l)) 1.0)))
	(setq place (:xyz p) local l extent size made stuff shine look foam 0.0
		normal (* stand (turned (normalize (/ facing (max size (vec3 0.0001)))))))
	(* lens p))
