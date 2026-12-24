;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what a maze in a snow globe is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the glass, which is
; only ever in the ball. A room at Christmas, all of it huge: a tree with
; its lamps, a fire with stockings over it, a window on the night, and a dog
; that looks down in from over it, its tongue out, where the ball sees most.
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
		up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416)) day (mix 0.9 0.22 dark)
		;the wall, papered in stripes, and the ceiling
		stripe (if (> (fract (* 7.0 turn)) 0.5) 1.0 0.0)
		colour (* day (mix (mix (vec3 0.5 0.12 0.12) (vec3 0.62 0.2 0.16) stripe) (vec3 0.85 0.8 0.7) (ease 1.7 1.8 up_it))))
	;the tree, in tiers, its lamps, and a star
	(defq tx (- turn 0.5) ty (+ up_it 0.1) tier (fract (* 3.2 ty)) half (* 0.4 (- 1.0 (/ ty 1.75)) (- 1.15 (* 0.45 tier))) tq (vec2 (* 14.0 tx) (* 11.0 ty)) ti (floor tq) star (length (vec2 tx (- ty 1.78))))
	(when (and (< (abs tx) half) (< ty 1.72))
		(setq colour (* (+ 0.3 day) (+ 0.6 (* 0.6 tier)) (+ 0.7 (* 0.5 (noise2 (* 5.0 tq)))) (vec3 0.05 0.32 0.13)))
		(defq bulb (length (- tq ti (vec2 0.5))) hue (lattice2 ti))
		(if (> (lattice2 (+ ti (vec2 4.0 9.0))) 0.45)
			(setq colour (+ colour (* (mix 0.8 1.3 dark) (- 1.0 (ease 0.1 0.34 bulb)) (if (< hue 0.33) (vec3 1.0 0.2 0.12) (if (< hue 0.66) (vec3 1.0 0.8 0.2) (vec3 0.2 0.6 1.0))))))))
	(setq colour (+ colour (* (vec3 1.0 0.8 0.3) (- 1.0 (ease 0.03 0.13 star)))))
	;the fire, a shelf over it, and stockings on that
	(defq fx (- turn 1.5) ax (abs fx))
	(when (and (< ax 0.4) (< up_it 1.0))
		(defq brick (* day (vec3 0.5 0.46 0.42) (if (or (< (fract (* 9.0 up_it)) 0.1) (< (fract (+ (* 7.0 fx) (* 0.5 (floor (* 9.0 up_it))))) 0.06)) 0.6 1.0))
			flame (- (* 0.55 (- 1.0 (* 3.2 ax))) up_it (* -0.35 (noise2 (vec2 (* 14.0 fx) (* 3.0 up_it))))))
		(setq colour (if (> up_it 0.9) (* day (vec3 0.5 0.28 0.14)) brick))
		(if (and (< ax 0.26) (< up_it 0.6)) (setq colour (+ (vec3 0.12 0.03 0.01) (* (ease 0.0 0.3 flame) (mix (vec3 1.0 0.3 0.04) (vec3 1.0 0.85 0.35) (ease 0.2 0.5 flame))))))
		(defq sx (- (fract (* 4.0 (+ fx 0.375))) 0.5) sy (- 0.88 up_it))
		(if (and (> sy 0.0) (< sy 0.24) (< (abs (- sx (if (> sy 0.17) 0.08 0.0))) (if (> sy 0.17) 0.24 0.15))) (setq colour (* (+ 0.25 day) (if (< sy 0.05) (vec3 0.95) (vec3 0.85 0.1 0.12))))))
	(setq colour (+ colour (* (mix 0.12 0.4 dark) (vec3 1.0 0.45 0.12) (exp (* -4.0 (length (vec2 fx (- up_it 0.2))))))))
	;the window, the sky in it
	(defq wx (- turn 3.5) wy (- up_it 0.85))
	(when (and (< (abs wx) 0.27) (< (abs wy) 0.5))
		(setq colour (if (or (> (abs wx) 0.245) (> (abs wy) 0.455) (< (abs wx) 0.012) (< (abs wy) 0.02)) (* (+ 0.2 day) (vec3 0.9)) (mix (vec3 0.62 0.8 0.98) (vec3 0.03 0.05 0.16) dark)))
		(if (< (length (vec2 (- wx 0.12) (* 0.8 (- wy 0.24)))) 0.06) (setq colour (mix (vec3 1.0 1.0 0.92) (vec3 0.95 0.95 0.8) dark))))
	;the dog over it all, its nose to the glass, its chin to the south
	(defq over (/ 0.52 (max (:y d) 0.05)) gx (if (> (:y d) 0.2) (* over (:x d)) 9.0) gy (- 0.06 (* over (:z d))) gax (abs gx) head (length (vec2 (/ gx 0.27) (/ gy 0.4))) ear (length (vec2 (/ (- gax 0.3) 0.1) (/ (+ gy 0.02) 0.34)))
		muzzle (length (vec2 (/ gx 0.17) (/ (+ gy 0.2) 0.2))) nose (length (vec2 (/ gx 0.07) (/ (+ gy 0.09) 0.06))) seen_by (length (vec2 (/ (- gax 0.12) 0.05) (/ (- gy 0.12) 0.075))))
	(defq fur (* (mix 1.0 0.45 dark) (+ 0.75 (* 0.3 (noise2 (vec2 (* 50.0 gx) (* 10.0 gy)))))))
	(if (< head 1.0) (setq colour (* fur (if (and (< (abs (- gx 0.12)) 0.1) (< (abs (- gy 0.13)) 0.17)) (vec3 0.45 0.24 0.1) (vec3 0.95 0.88 0.76)))))
	(if (and (< (abs gx) 0.065) (< gy -0.26) (> gy (+ -0.6 (* 12.0 gx gx)))) (setq colour (* (mix 1.0 0.6 dark) (if (< (abs gx) 0.006) (vec3 0.8 0.2 0.3) (vec3 1.0 0.42 0.5)))))
	(if (and (< muzzle 1.0) (> gy -0.33)) (setq colour (* fur (if (< (abs (- gy -0.27 (* 1.2 (abs (- gax 0.07))))) 0.012) (vec3 0.15 0.08 0.06) (vec3 1.0 0.96 0.88)))))
	(if (< ear 1.0) (setq colour (* fur (vec3 0.42 0.22 0.1))))
	(if (< nose 1.0) (setq colour (if (< (length (vec2 (- gx 0.02) (+ gy 0.07))) 0.016) (vec3 0.8) (vec3 0.05 0.04 0.05))))
	(if (< seen_by 1.0) (setq colour (if (< (length (vec2 (- gax 0.105) (- gy 0.15))) 0.016) (vec3 1.0) (vec3 0.06 0.03 0.02))))
	;the glass there is between: a long shine down it, and a small one
	(defq shine_x (- turn 0.95 (* 0.16 up_it up_it)))
	(setq colour (+ colour (* (mix 0.5 0.2 dark) (vec3 0.9 0.95 1.0) (+ (* (- 1.0 (ease 0.03 0.07 (abs shine_x))) (ease 0.3 0.6 up_it) (- 1.0 (ease 1.2 1.6 up_it))) (* 0.6 (- 1.0 (ease 0.01 0.025 (abs (- shine_x 0.12)))) (ease 0.5 0.8 up_it) (- 1.0 (ease 1.2 1.6 up_it)))))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.2 (ease 0.97 0.99 to)) (* 0.25 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
