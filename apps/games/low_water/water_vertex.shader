;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, moving water, a vertex shader, for scene_lit.shader, from
; Anthony Green's platform/data.lisp: a flat grid of the unit square, an
; instance for each sheet of water, as box_vertex.shader's. The swell is
; four of Gerstner's waves, their height the instance's own, its size's y.
; A sheet turned 1 has a wave breaking along it, a steep face before its
; crest and a long back behind.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 lens)
(definput :float time)
;the breaking wave: where its front is, which way it runs, and how high
(definput :vec3 breaker)

(defattr :vec2 corner)

(definstance :vec3 at size)
(definstance :vec2 turn)
(definstance :vec4 stuff)
(definstance :vec2 look)

(defvarying :vec3 place normal local extent)
(defvarying :vec4 made)
(defvarying :vec2 shine)
(defvarying :float foam)

(defun ramp :float (:float lo hi x)
	(defq t (clamp (/ (- x lo) (- hi lo)) 0.0 1.0))
	(* t t (- 3.0 (* 2.0 t))))

(defun wave :vec4 (:vec2 p way :float long amp)
	;one wave's part: how far it moves a place, along its way and up, and
	;its slope, along its way and up
	(defq k (/ 6.2831 long) a (* (:y size) amp) steep 0.0)
	(if (> a 0.0) (setq steep (min 0.9 (/ 0.45 (* k a 4.0)))))
	(defq f (* k (- (dot way p) (* (sqrt (/ 9.8 k)) time))) c (cos f) s (sin f))
	(vec4 (* steep a c) (* a s) (* k a c) (* steep k a s)))

(defun main :vec4 ()
	(defq q (+ (:xz at) (* corner 0.5 (:xz size)))
		way0 (vec2 0.958 0.287) way1 (vec2 -0.371 0.928) way2 (vec2 0.8 -0.6) way3 (vec2 -0.981 -0.196)
		w0 (wave q way0 7.0 1.0) w1 (wave q way1 4.3 0.55) w2 (wave q way2 2.9 0.35) w3 (wave q way3 1.7 0.2)
		along (+ (* way0 (:x w0)) (* way1 (:x w1)) (* way2 (:x w2)) (* way3 (:x w3)))
		slope (+ (* way0 (:z w0)) (* way1 (:z w1)) (* way2 (:z w2)) (* way3 (:z w3)))
		up (+ (:y w0) (:y w1) (:y w2) (:y w3)) lean (+ (:w w0) (:w w1) (:w w2) (:w w3))
		rise 0.0 push 0.0 fall 0.0 white 0.0)
	(if (> (:y size) 0.0) (setq white (ramp 0.55 1.0 (/ up (* (:y size) 1.9)))))
	(when (> (:x turn) 0.5)
		(defq high (* (:z breaker) (+ 1.0 (* 0.18 (sin (+ (* 0.55 (:y q)) (* 1.3 time)))) (* 0.1 (sin (- (* 1.7 (:y q)) (* 2.1 time))))))
			u (* (- (:x q) (:x breaker)) (:y breaker)) wide (if (> u 0.0) 0.55 2.6) h (* high (exp (/ (* -1.0 u u) (* wide wide)))))
		(setq rise h push (* (:y breaker) 0.45 high (exp (/ (* -1.0 (+ u 0.35) (+ u 0.35)) 0.45)))
			fall (/ (* -2.0 u h (:y breaker)) (* wide wide))
			white (max white (+ (* 0.8 (ramp 0.86 0.99 (/ h (max high 0.01)))) (* 0.9 (ramp 0.05 0.35 u) (- 1.0 (ramp 0.45 0.9 u)))))))
	(defq p (vec3 (+ (:x q) (:x along) push) (+ (:y at) up rise) (+ (:y q) (:y along))))
	(setq place p local (- p at) extent size made stuff shine look foam white
		normal (normalize (vec3 (- (* -1.0 (:x slope)) fall) (- 1.0 lean) (* -1.0 (:y slope)))))
	(* lens (vec4 p 1.0)))
