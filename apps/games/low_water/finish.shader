;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the picture shown, a pixel shader over all of the frame, from
; Anthony Green's platform/data.lisp: the scene, its reds and blues a
; little apart to the edges, more so when the runner is hurt, its glow,
; near and wide, laid over it, and graded.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./grade.shader")

(deftexture scene)
(deftexture near_glow :mip)
(deftexture wide_glow :mip)

(definput :vec4 mood)
(definput :float time)

(defvarying :vec2 screen)

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen))))
		apart (* (- uv (vec2 0.5)) (+ 0.002 (* 0.018 (:x mood))))
		c (unpacked (vec3 (:x (texture scene (+ uv apart))) (:y (texture scene uv)) (:z (texture scene (- uv apart)))))
		glow (+ (* 0.55 (unpacked (:xyz (texture near_glow uv)))) (* 0.45 (unpacked (:xyz (texture wide_glow uv))))))
	(vec4 (graded (+ c glow) uv mood time) 1.0))
