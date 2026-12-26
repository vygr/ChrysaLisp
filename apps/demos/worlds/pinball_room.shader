;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what a pinball table is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past it, which is only ever
; in the ball. An arcade, the lit fronts of other machines all round, the
; table's own back glass with its score to the north, and the lamps of the ceiling over it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;the eye's ways and half how much it sees, in the room, up its y
(definput :vec3 forward right up)
(definput :vec2 spread)
;the way to the light, in the room, its colour, and how dark the world is
(definput :vec3 sun_room sun_light)
(definput :float dark lit_up)

(defvarying :vec2 screen)

;a figure of a score, seven bars, p in it 0 to 1 each way, is it lit there
(defun digit-at :float (:vec2 p :float what)
	(defq x (:x p) y (:y p) n (floor (* what 9.99)) far (abs (- x 0.5)) side (and (> far 0.26) (< far 0.4)) flat (< far 0.26)
		top (and flat (> y 0.84)) mid (and flat (< (abs (- y 0.5)) 0.07)) foot (and flat (< y 0.16)) high (and side (> y 0.55) (< y 0.92)) low (and side (< y 0.45) (> y 0.08)) to_right (> x 0.5))
	(if (or (and top (not (or (= n 1.0) (= n 4.0)))) (and mid (not (or (= n 0.0) (= n 1.0) (= n 7.0)))) (and foot (not (or (= n 1.0) (= n 4.0) (= n 7.0))))
			(and high (if to_right (not (or (= n 5.0) (= n 6.0))) (not (or (= n 1.0) (= n 2.0) (= n 3.0) (= n 7.0))))) (and low (if to_right (/= n 2.0) (or (= n 0.0) (= n 2.0) (= n 6.0) (= n 8.0))))) 1.0 0.0))

(defun main :vec4 (:vec2 frag)
	(defq d (normalize (+ forward (* right (* (:x screen) (:x spread))) (* up (* (:y screen) (:y spread)))))
		up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416)) over (/ (:xz d) (max (:y d) 0.05))
		colour (mix (vec3 0.16 0.12 0.2) (vec3 0.02 0.015 0.04) dark)
		;the other machines, each a front of its own colours, lit
		i (floor (* 3.0 turn)) p (vec2 (- (fract (* 3.0 turn)) 0.5) up_it) own (lattice2 (vec2 i 6.0)) glass (vec3 (+ 0.5 (* 0.5 (sin (* 6.28 own)))) (+ 0.5 (* 0.5 (sin (* 6.28 (+ own 0.33))))) (+ 0.5 (* 0.5 (sin (* 6.28 (+ own 0.66)))))))
	(when (< (abs (:x p)) 0.4)
		(if (< (:y p) 1.0) (setq colour (* 0.35 glass)))
		(if (and (< (abs (:x p)) 0.34) (> (:y p) 0.3) (< (:y p) 0.92)) (setq colour (* (mix 0.8 1.1 dark) (mix glass (vec3 1.0 0.9 0.6) (* 0.6 (noise2 (vec2 (* 9.0 (:x p)) (+ (* 7.0 (:y p)) (* 11.0 own)))))) (+ 0.5 (* 0.7 (noise2 (vec2 (* 17.0 (:x p)) (* 15.0 (:y p))))))))))
	;the table's own glass, north, taller, its score
	(defq bx (- turn 1.0) by (- up_it 0.35))
	(when (and (< (abs bx) 0.62) (> by 0.0) (< by 1.7))
		(setq colour (if (or (> (abs bx) 0.59) (< by 0.05) (> by 1.64)) (vec3 0.7 0.66 0.55) (* (mix 0.7 1.0 dark) (mix (vec3 0.9 0.2 0.12) (vec3 0.16 0.1 0.5) (ease 0.1 1.5 by)) (+ 0.75 (* 0.35 (ease -0.1 0.1 (sin (* 16.0 (atan2 (- by 0.5) bx)))))))))
		(defq s (vec2 (* 5.5 (+ bx 0.5)) (/ (- by 1.1) 0.34)) si (floor (:x s)))
		(when (and (> (:x s) -0.1) (< (:x s) 5.6) (> (:y s) -0.15) (< (:y s) 1.15))
			(setq colour (vec3 0.03 0.01 0.01))
			(if (and (> (:y s) 0.0) (< (:y s) 1.0) (>= si 0.0) (< si 5.5)) (setq colour (+ colour (* (vec3 1.0 0.35 0.08) (digit-at (vec2 (- 1.0 (- 1.0 (fract (:x s)))) (:y s)) (lattice2 (vec2 si 23.0)))))))))
	;the ceiling, tubes of light in the glass
	(when (> up_it 1.9)
		(defq q (abs (- (fract (* 1.7 over)) (vec2 0.5))) tube (min (:x q) (:y q)))
		(setq colour (+ (mix (vec3 0.2 0.18 0.24) (vec3 0.015 0.01 0.03) dark) (* (mix (vec3 1.0 0.95 0.85) (if (< (:x q) (:y q)) (vec3 1.0 0.2 0.55) (vec3 0.15 0.65 1.0)) dark) (+ (- 1.0 (ease 0.02 0.045 tube)) (* 0.25 (- 1.0 (ease 0.0 0.2 tube))))))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.2 (ease 0.97 0.99 to)) (* 0.25 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
