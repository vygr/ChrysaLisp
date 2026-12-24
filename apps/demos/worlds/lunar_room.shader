;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what a maze on the moon is out under, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the dust, which is
; only ever in the ball. A black sky, the stars by day as well, the Earth
; high up, grey hills, and a lander stood before them.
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
		up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416))
		s (* d 26.0) i (floor s) colour (vec3 0.004 0.005 0.012))
	(if (> (lattice3 i) 0.9) (setq colour (+ colour (* (mix 0.7 1.4 dark) (- 1.0 (ease 0.06 0.2 (length (- (fract s) (vec3 0.5)))))))))
	;the Earth, lit from where the sun is
	(defq to_earth (normalize (vec3 0.4 0.8 -0.5)) off (/ (- d (* to_earth (dot d to_earth))) 0.4) r (length off))
	(when (and (< r 1.0) (> (dot d to_earth) 0.0))
		(defq n (normalize (- off (* to_earth (sqrt (max 0.0 (- 1.0 (* r r))))))) land (noise3 (* n 2.6)) cloud (ease 0.5 0.75 (noise3 (+ (vec3 5.0 1.0 9.0) (* n (vec3 3.0 7.0 3.0)))))
			day (mix 0.1 1.0 (ease -0.1 0.5 (dot n sun_room))) ground (if (> land 0.55) (mix (vec3 0.12 0.32 0.08) (vec3 0.5 0.4 0.2) (ease 0.6 0.75 land)) (vec3 0.03 0.14 0.5)))
		(setq colour (* 1.7 day (mix (mix ground (vec3 1.0) cloud) (vec3 0.4 0.7 1.0) (* 0.5 (pow r 5.0))))))
	;the hills, and the dust before them
	(defq hill (+ 0.05 (* 0.3 (noise2 (vec2 (* 2.2 turn) 3.0))) (* 0.05 (noise2 (vec2 (* 14.0 turn) 6.0)))) grain (noise2 (vec2 (* 24.0 turn) (* 20.0 up_it))))
	(if (< up_it hill) (setq colour (* (+ 0.5 (* 0.35 grain) (* 1.2 (max up_it 0.0))) (mix (vec3 0.62 0.61 0.59) (vec3 0.07 0.09 0.14) dark))))
	;the lander, a quarter of the way round: legs, a body in foil, a cabin
	(defq x (* 1.5708 (- turn 1.5)) ax (abs x))
	(when (< ax 0.5)
		(if (and (< up_it 0.3) (> up_it -0.02) (< (abs (- ax (- 0.42 (* 0.7 up_it)))) 0.018)) (setq colour (mix (vec3 0.7) (vec3 0.12 0.14 0.2) dark)))
		(if (and (> up_it 0.16) (< up_it 0.36) (< (+ ax (* 0.5 (abs (- up_it 0.26)))) 0.27)) (setq colour (* (+ 0.6 (* 0.7 grain)) (mix (vec3 1.0 0.68 0.22) (vec3 0.2 0.15 0.12) dark))))
		(if (and (>= up_it 0.36) (< up_it 0.62) (< (+ ax (* 0.6 (max 0.0 (- up_it 0.5)))) 0.19)) (setq colour (* (+ 0.85 (* 0.2 grain)) (mix (vec3 0.8) (vec3 0.12 0.14 0.2) dark))))
		(if (and (> up_it 0.44) (< up_it 0.53) (< (abs (- ax 0.09)) 0.04)) (setq colour (mix (vec3 0.05 0.06 0.08) (vec3 1.5 1.1 0.5) dark))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.8 (ease 0.986 0.99 to)) (* 0.12 (pow to 30.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
