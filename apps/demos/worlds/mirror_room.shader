;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what a hall of mirrors is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past it, which is only ever
; in the ball. Tall mirrors all round, gold between them, each with the same
; hall in it, smaller and smaller, and over it, where the ball sees most, the top of the tent, in
; stripes, and a wheel of bulbs that goes round.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;the eye's ways and half how much it sees, in the room, up its y
(definput :vec3 forward right up)
(definput :vec2 spread)
;the way to the light, in the room, its colour, and how dark the world is
(definput :vec3 sun_room sun_light)
(definput :float dark lit_up)

(defvarying :vec2 screen)

(defun main :vec4 (:vec2 frag)
	(defq d (normalize (+ forward (* right (* (:x screen) (:x spread))) (* up (* (:y screen) (:y spread)))))
		up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416)) over (/ (:xz d) (max (:y d) 0.05)) r (length over)
		bright (mix 1.0 0.16 dark) gold (vec3 0.95 0.66 0.24) bulb (vec3 1.0 0.8 0.45)
		;twelve mirrors, frames in frames, each a little darker
		p (vec2 (- (fract (* 3.0 turn)) 0.5) (* 0.62 (- up_it 0.62))) box (max (abs (:x p)) (abs (:y p))) deep (* 5.0 (- 0.5 box)) inner (abs (- (fract deep) 0.5)) frame (ease 0.36 0.42 inner)
		colour (* bright (mix (mix (vec3 0.5 0.6 0.66) (vec3 0.34 0.04 0.05) (ease 0.0 1.0 (fract (* 0.5 (floor deep))))) gold frame) (/ 1.0 (+ 1.0 (* 0.45 (max (floor deep) 0.0))))))
	(if (> box 0.5) (setq colour (* bright (vec3 0.3 0.02 0.03) (+ 0.7 (* 0.3 (sin (* 60.0 turn)))))))
	;the top: stripes to its middle, and the wheel
	(when (< r 0.85)
		(defq stripe (if (> (fract (* 4.0 turn)) 0.5) 1.0 0.0) a (- (* 4.0 turn) (* 0.0 r)) n (floor a) ring (abs (- r 0.5)) dot_at (length (vec2 (* 1.5708 r (/ (- (fract a) 0.5) 4.0)) (- r 0.5))))
		(setq colour (* bright (mix (vec3 0.9 0.82 0.68) (vec3 0.62 0.05 0.06) stripe) (- 1.15 (* 0.6 r))))
		(if (< ring 0.06) (setq colour (* bright gold)))
		(setq colour (+ colour (* bulb (mix 1.4 (* 0.9 (ease 0.85 0.9 (lattice2 (vec2 n 4.0)))) dark) (- 1.0 (ease 0.03 0.07 dot_at)))))
		(if (< r 0.1) (setq colour (* bright gold))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.2 (ease 0.97 0.99 to)) (* 0.25 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
