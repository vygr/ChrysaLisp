;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what is bright enough in a frame to glow, a pixel shader over
; all of it, from Anthony Green's platform/data.lisp: a picture a part of
; the frame's size, each pixel the mean of four of the frame's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./grade.shader")

(deftexture scene)

;a pixel of the scene, of its size
(definput :vec2 texel)

(defvarying :vec2 screen)

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen))))
		c (unpacked (:xyz (texture scene (- uv texel)))))
	(setq c (+ c (unpacked (:xyz (texture scene (+ uv texel)))))
		c (+ c (unpacked (:xyz (texture scene (+ uv (vec2 (:x texel) (- (:y texel))))))))
		c (* 0.25 (+ c (unpacked (:xyz (texture scene (+ uv (vec2 (- (:x texel)) (:y texel)))))))))
	(vec4 (packed (* c (ramp 0.55 1.6 (max (:x c) (max (:y c) (:z c)))))) 1.0))
