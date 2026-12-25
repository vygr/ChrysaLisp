;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what is only light, a beam, a spark, a drop that catches it,
; a pixel shader for box_vertex.shader and speck_vertex.shader, after
; Anthony Green's: seen through, the fainter it glows the more so, and
; past a glow of 1 the brighter.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./grade.shader")

(defseen)

(definput :float time raw)
(definput :vec2 frame)
(definput :vec4 mood)

(defvarying :vec3 place normal local extent)
(defvarying :vec4 made)
(defvarying :vec2 shine)
(defvarying :float foam)

(defun main :vec4 (:vec2 frag)
	(defq c (* (:xyz made) (:xyz made) (max 1.0 (:x shine))) alpha (clamp (:x shine) 0.0 1.0))
	(if (> raw 0.5) (vec4 (packed c) alpha)
		(vec4 (graded c (/ frag frame) mood time) alpha)))
