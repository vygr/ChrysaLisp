;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what is behind all of it, a pixel shader over all of the
; frame, for sky_vertex.shader: the fog, lit by lightning, that all fades
; into with distance.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./grade.shader")

(definput :vec3 fog)
(definput :float flash time raw)
(definput :vec2 frame)
(definput :vec4 mood)

(defvarying :vec2 screen)

(defun main :vec4 (:vec2 frag)
	(defq c (* fog (+ 1.0 (* 4.0 flash))))
	(if (> raw 0.5) (vec4 (packed c) 1.0)
		(vec4 (graded c (/ frag frame) mood time) 1.0)))
