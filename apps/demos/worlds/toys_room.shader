;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what a maze in a toy box is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past it, which is only ever
; in the ball. The boards of the box, balls and blocks along their foot, and
; over it, where the ball sees most, a bear that looks in.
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
		up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416)) day (mix 1.0 0.2 dark)
		;the box, its boards, and the room over it, papered with clouds
		plank (floor (* 5.0 up_it)) colour (* day (vec3 0.6 0.4 0.2) (+ 0.72 (* 0.35 (noise2 (vec2 (+ (* 2.0 turn) (* 7.0 plank)) (* 40.0 up_it))))) (if (< (fract (* 5.0 up_it)) 0.06) 0.4 1.0)))
	(if (> up_it 0.95) (setq colour (mix (* day (vec3 0.55 0.75 0.92)) (* day (vec3 0.97)) (ease 0.5 0.6 (noise2 (vec2 (* 5.0 turn) (* 3.0 up_it)))))))
	;what is along the foot of it: balls, blocks
	(defq i (floor (* 4.0 turn)) p (vec2 (- (fract (* 4.0 turn)) 0.5) (* 0.65 up_it)) own (lattice2 (vec2 i 8.0)) hue (vec3 (+ 0.5 (* 0.5 (sin (* 6.28 own)))) (+ 0.5 (* 0.5 (sin (* 6.28 (+ own 0.33))))) (+ 0.5 (* 0.5 (sin (* 6.28 (+ own 0.66)))))) r (length (- p (vec2 0.0 0.26))))
	(if (> own 0.45)
		(if (< r 0.3) (setq colour (* day (if (< (abs (- (:y p) 0.26 (* 0.15 (:x p)))) 0.07) (vec3 0.95) hue) (- 1.1 (* 2.2 r)))))
		(if (and (< (abs (:x p)) 0.34) (< (:y p) 0.5)) (setq colour (* day (if (or (> (abs (:x p)) 0.27) (> (:y p) 0.43)) hue (vec3 0.93 0.86 0.7))))))
	;the bear, its chin to the south
	(defq over (/ 0.52 (max (:y d) 0.05)) gx (if (> (:y d) 0.2) (* over (:x d)) 9.0) gy (- 0.02 (* over (:z d))) gax (abs gx) fur (* (mix 1.0 0.4 dark) (+ 0.78 (* 0.35 (noise2 (vec2 (* 60.0 gx) (* 60.0 gy)))))) brown (vec3 0.62 0.38 0.17)
		head (length (vec2 (/ gx 0.36) (/ gy 0.33))) ear (length (vec2 (- gax 0.28) (- gy 0.27))) muzzle (length (vec2 (/ gx 0.17) (/ (+ gy 0.11) 0.13))) nose (length (vec2 (/ gx 0.06) (/ (+ gy 0.05) 0.042))) looks (length (vec2 (- gax 0.14) (- gy 0.08))))
	(if (< ear 0.12) (setq colour (* fur (if (< ear 0.07) (vec3 0.85 0.62 0.45) brown))))
	(if (< head 1.0) (setq colour (* fur brown (- 1.1 (* 0.35 head head)))))
	(if (< muzzle 1.0) (setq colour (* fur (if (or (and (< gax 0.006) (< gy -0.08)) (< (abs (- gy -0.175 (* 1.6 gx gx 4.0))) 0.007)) (vec3 0.2 0.1 0.06) (vec3 0.92 0.76 0.56)))))
	(if (< nose 1.0) (setq colour (vec3 0.07 0.04 0.035)))
	(if (< looks 0.045) (setq colour (if (< (length (vec2 (- gax 0.128) (- gy 0.097))) 0.013) (vec3 1.0) (vec3 0.05 0.03 0.02))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.2 (ease 0.97 0.99 to)) (* 0.25 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
