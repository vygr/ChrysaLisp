;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the light a frame is worked in and the picture it is shown
; as, functions, from Anthony Green's platform/data.lisp. The scene is lit
; with no top to how bright. (graded) is what an eye makes of that: a film's
; curve, cooler in the dark and warmer in the light, darker to the corners,
; red at them when the runner is hurt, grey when lost, grained, and faded
; between sectors. (packed) is it in the four bytes of a pixel, for the
; passes that make its glow, bright.shader on, and (unpacked) back.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the brightest there is in a pixel of a pass
(defconst brightest 6.0)

(defun packed :vec3 (:vec3 light)
	(defq c (clamp (/ light brightest) 0.0 1.0))
	(vec3 (pow (:x c) 0.3333) (pow (:y c) 0.3333) (pow (:z c) 0.3333)))

(defun unpacked :vec3 (:vec3 pixel)
	(* pixel pixel pixel brightest))

(defun ramp :float (:float lo hi x)
	;0 at lo to 1 at hi, eased at both
	(defq t (clamp (/ (- x lo) (- hi lo)) 0.0 1.0))
	(* t t (- 3.0 (* 2.0 t))))

(defun grain :float (:vec2 q)
	(fract (* (sin (dot q (vec2 12.9898 78.233))) 43758.5453)))

;mood is how hurt the runner is, how grey the picture, how far it has
;gone, and how bright it is taken; uv is 0 to 1 over the frame
(defun graded :vec3 (:vec3 light :vec2 uv :vec4 mood :float time)
	(defq x (* light (:w mood)) mid (- uv (vec2 0.5)) far (dot mid mid)
		c (sqrt (clamp (/ (* x (+ (* x 2.51) 0.03)) (+ (* x (+ (* x 2.43) 0.59)) 0.14)) 0.0 1.0))
		l (dot c (vec3 0.299 0.587 0.114)))
	(setq c (mix c (* c (vec3 0.86 1.0 1.1)) (* (- 1.0 l) 0.55))
		c (mix c (* c (vec3 1.06 1.0 0.9)) (* l 0.35))
		c (* (mix c (vec3 l) (:y mood)) (- 1.0 (* far 1.05)))
		c (mix c (vec3 0.55 0.02 0.03) (* (:x mood) 0.85 (ramp 0.06 0.42 far)))
		c (+ c (vec3 (* 0.028 (- (grain (+ (* uv (vec2 1931.0 1087.0)) (vec2 (fract time)))) 0.5)))))
	(clamp (* c (- 1.0 (:z mood))) 0.0 1.0))
