;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, a picture of glow spread one way, across or down, a pixel
; shader over all of it, from Anthony Green's platform/data.lisp: nine
; pixels in a row, the nearer the more.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./grade.shader")

(deftexture glow)

;a pixel's step the way it is spread, of the picture's size
(definput :vec2 step)

(defvarying :vec2 screen)

(defun pair :vec3 (:vec2 uv :float far)
	(+ (unpacked (:xyz (texture glow (+ uv (* step far))))) (unpacked (:xyz (texture glow (- uv (* step far)))))))

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen)))))
	(vec4 (packed (+ (* 0.227 (unpacked (:xyz (texture glow uv)))) (* 0.1946 (pair uv 1.0)) (* 0.1216 (pair uv 2.0))
		(* 0.0541 (pair uv 3.0)) (* 0.0162 (pair uv 4.0)))) 1.0))
