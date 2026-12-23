;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what is thrown about, a vertex shader, for scene_lit.shader
; and glow.shader, after the particles of Anthony Green's scene.lisp:
; sparks, drops, rain, bubbles, smoke and bits of machine. An instance is
; one of them as it was thrown, where, how fast, when, for how long, how
; big and how turned, what it is made of, how hard it falls and its shape.
; Where it is now is worked out here, so it is thrown the once and let go.
; The shapes: 0 a drop, gone where it lands, 1 a streak of rain, 2 a spark,
; long the way it goes, 3 a bit that lands and slides to rest, 4 a puff
; that swells and shrinks away, 5 a bubble, wobbling up to the surface.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 lens)
(definput :float time water)

(defattr :vec3 corner facing)

(definstance :vec3 from speed)
(definstance :vec4 life stuff)
(definstance :vec2 look)

(defvarying :vec3 place normal local extent)
(defvarying :vec4 made)
(defvarying :vec2 shine)
(defvarying :float foam)

(defun main :vec4 ()
	(defq age (- time (:x life)) span (:y life) big (:z life) angle (:w life) fall (:x look) shape (:y look)
		left (clamp (- 1.0 (/ age span)) 0.0 1.0) on 1.0 glow 0.0 size (vec3 big) up (:y speed)
		;when it lands, if it falls
		lands (if (> fall 0.0) (/ (+ up (sqrt (max 0.0 (+ (* up up) (* 2.0 fall (- (:y from) (* 0.5 big))))))) fall) 1000.0)
		flight (min age lands) slid (* 0.17 (- 1.0 (exp (* -3.0 (max 0.0 (- age lands)))))))
	(if (or (< age 0.0) (> age span)) (setq on 0.0))
	(defq p (+ from (vec3 (* (:x speed) (+ flight slid)) (* flight (- up (* 0.5 fall flight))) (* (:z speed) (+ flight slid)))))
	(cond
		((< shape 1.5)
			(setq glow (* 0.55 (min 1.0 (* 3.0 left))))
			(if (> age lands) (setq on 0.0))
			(if (> shape 0.5) (setq size (vec3 big 0.32 big))))
		((< shape 2.5)
			(setq size (vec3 big big (* 3.0 big)) angle (atan2 (:x speed) (- (:z speed))) glow (* 2.6 left)))
		((< shape 3.5) (setq size (vec3 big (* 0.6 big) big)))
		((< shape 4.5) (setq size (vec3 (* big (+ 0.6 (* 1.6 age)) (min 1.0 (* 3.0 left)))) angle (+ angle age)))
		(:t (setq glow (* 0.9 (min 1.0 (* 4.0 left))) p (+ p (vec3 (* 0.02 (- (cos (* 13.0 angle)) (cos (* 13.0 (+ age angle))))) 0.0 0.0)))
			(if (> (:y p) (- water 0.01)) (setq on 0.0))))
	(defq l (* corner size 0.5 on) c (cos angle) s (sin angle))
	(setq place (+ p (vec3 (- (* c (:x l)) (* s (:z l))) (:y l) (+ (* s (:x l)) (* c (:z l)))))
		normal (vec3 (- (* c (:x facing)) (* s (:z facing))) (:y facing) (+ (* s (:x facing)) (* c (:z facing))))
		local l extent size made stuff shine (vec2 glow 0.0) foam 0.0)
	(* lens (vec4 place 1.0)))
