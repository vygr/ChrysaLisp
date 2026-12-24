;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what a maze of jelly is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the cake, which is
; only ever in the ball. A party: flags on a string, balloons, and candles
; round the cake, which are all the light there is by night.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;the eye's ways and half how much it sees, in the room, up its y
(definput :vec3 forward right up)
(definput :vec2 spread)
;the way to the light, in the room, its colour, and how dark the world is
(definput :vec3 sun_room sun_light)
(definput :float dark lit_up)

(defvarying :vec2 screen)

;a bright colour, by a number of its own
(defun party-at :vec3 (:float which)
	(cond
		((< which 0.25) (vec3 1.0 0.15 0.25))
		((< which 0.5) (vec3 0.1 0.55 1.0))
		((< which 0.75) (vec3 1.0 0.78 0.08))
		(:t (vec3 0.25 0.85 0.35))))

(defun main :vec4 (:vec2 frag)
	(defq d (normalize (+ forward (* right (* (:x screen) (:x spread))) (* up (* (:y screen) (:y spread)))))
		up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416)) day (mix 1.0 0.16 dark)
		;the wall, in broad stripes, and the ceiling
		stripe (if (> (fract (* 4.0 turn)) 0.5) 1.0 0.0)
		colour (* day (mix (mix (vec3 0.62 0.82 0.95) (vec3 0.8 0.92 1.0) stripe) (vec3 0.95 0.94 0.9) (ease 1.6 1.9 up_it))))
	;flags on a string that hangs from one place to the next
	(defq s (* 2.0 turn) sag (- (fract s) 0.5) line (+ 1.0 (* 1.2 sag sag)) fq (* 5.0 s) fx (abs (- (fract fq) 0.5)) down (- line up_it))
	(if (< (abs down) 0.02) (setq colour (* day (vec3 0.95))))
	(if (and (> down 0.0) (< (+ (/ down 0.3) (/ fx 0.42)) 1.0)) (setq colour (* (+ 0.1 day) (party-at (lattice2 (vec2 (floor fq) 3.0))))))
	;balloons, each on its string
	(defq bi (floor (* 3.0 turn)) bx (/ (- (fract (* 3.0 turn)) (+ 0.35 (* 0.3 (lattice2 (vec2 bi 8.0))))) 3.0) by (- up_it (+ 0.42 (* 0.25 (lattice2 (vec2 bi 5.0))))) ball_at (length (vec2 (/ bx 0.085) (/ by 0.17))))
	(if (and (< (abs bx) 0.004) (< by 0.0)) (setq colour (* day (vec3 0.9))))
	(when (< ball_at 1.0)
		(setq colour (* (+ 0.12 day) (- 1.15 (* 0.6 ball_at)) (party-at (lattice2 (vec2 bi 12.0)))))
		(if (< (length (vec2 (/ (+ bx 0.03) 0.02) (/ (- by 0.07) 0.035))) 1.0) (setq colour (+ colour (* day (vec3 0.7))))))
	;the candles, striped, a flame on each, and the glow of that
	(defq ci (floor (* 5.0 turn)) cx (/ (- (fract (* 5.0 turn)) 0.5) 5.0) tall (+ 0.2 (* 0.08 (lattice2 (vec2 ci 2.0)))) fy (- up_it (+ tall 0.06)) flame (length (vec2 (/ cx (* 0.016 (- 1.2 (* 6.0 (max fy 0.0))))) (/ fy 0.055))))
	(if (and (< (abs cx) 0.017) (< up_it tall)) (setq colour (* (+ 0.2 day) (if (> (fract (+ (* 14.0 up_it) (* 20.0 cx))) 0.5) (vec3 1.0 0.96 0.94) (party-at (lattice2 (vec2 ci 6.0)))))))
	(setq colour (+ colour (* (mix 0.12 0.5 dark) (vec3 1.0 0.6 0.2) (exp (* -9.0 (length (vec2 cx fy)))))))
	(if (< flame 1.0) (setq colour (mix (vec3 1.0 0.95 0.7) (vec3 1.0 0.55 0.1) flame)))
	;the light itself
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.2 (ease 0.97 0.99 to)) (* 0.25 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
