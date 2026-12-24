;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the shore a maze of sand is on, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the sand, which is
; only ever in the ball. The sea all along the one side, with surf at its
; edge and the sun on it, dunes along the other, three striped parasols,
; and a wide sky; in the dark world the stars, and the surf blue with its
; own light.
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
		high (clamp (:y d) 0.0 1.0) to (max (dot d sun_room) 0.0) up_it (/ (:y d) (max (length (:xz d)) 0.001))
		colour (mix (mix (vec3 0.72 0.88 0.98) (vec3 0.1 0.4 0.85) (ease 0.0 0.6 high)) (mix (vec3 0.09 0.14 0.26) (vec3 0.006 0.01 0.04) (ease 0.0 0.5 high)) dark))
	(when (> (:y d) 0.05)
		(defq q (/ (:xz d) (+ 0.25 (:y d))) cloud (ease 0.6 0.8 (+ (* 0.65 (noise2 (* q 1.6))) (* 0.35 (noise2 (* q 4.7))))) s (* d 26.0) i (floor s))
		(setq colour (mix colour (mix (vec3 1.0) (vec3 0.1 0.13 0.22) dark) (* 0.75 cloud)))
		(if (> (lattice3 i) 0.92) (setq colour (+ colour (* dark (- 1.0 cloud) (vec3 1.3) (- 1.0 (ease 0.06 0.2 (length (- (fract s) (vec3 0.5))))))))))
	;how much it is the sea's side, the sea up to where it meets the sky, and
	;the dunes over it on the other
	(defq side (ease -0.25 0.05 (:x d)) turn (atan2 (:z d) (:x d)) dune (* (- 1.0 side) (+ 0.12 (* 0.22 (noise2 (vec2 (* 3.0 turn) 4.0))))))
	(when (< up_it 0.0)
		(defq q (/ (:xz d) (max (- (:y d)) 0.02)) wave (noise2 (* q (vec2 1.3 0.5))) foam (ease 0.55 0.75 (noise2 (* q (vec2 2.4 0.9)))) by_it (ease -0.5 -0.12 up_it))
		(setq colour (mix (mix (vec3 0.04 0.45 0.55) (vec3 0.01 0.06 0.14) dark) (mix (vec3 0.1 0.6 0.65) (vec3 0.03 0.12 0.24) dark) wave)
			colour (mix colour (mix (vec3 0.95 0.98 1.0) (vec3 0.1 0.55 1.0) dark) (* foam (- 1.0 by_it) 0.9))))
	(if (< up_it dune) (setq colour (mix colour (* (mix (vec3 0.9 0.76 0.52) (vec3 0.1 0.12 0.19) dark) (+ 0.75 (* 0.35 (noise2 (vec2 (* 14.0 turn) (* 20.0 up_it)))))) (- 1.0 side))))
	;three parasols, each a cap of a circle in stripes, and its pole
	(defq part (* 0.4775 (+ turn 3.1416)) which (floor part) x (- (fract part) 0.5) y (- up_it 0.62) cap (- 1.0 (+ (* 14.0 x x) (* 5.0 y y)))
		stripe (floor (mod (+ 20.0 (/ (* 9.0 x) (max (sqrt (max (- 1.0 (* 5.0 y y)) 0.0)) 0.05))) 2.0)))
	(cond
		((and (> y 0.0) (> cap 0.0))
			(setq colour (* (if (> stripe 0.5) (vec3 0.98 0.96 0.9) (if (< which 0.5) (vec3 0.9 0.12 0.1) (if (< which 1.5) (vec3 0.98 0.7 0.05) (vec3 0.05 0.45 0.8)))) (mix 1.0 0.14 dark) (+ 0.65 (* 0.4 y)))))
		((and (< (abs x) 0.006) (< y 0.0) (> up_it -0.1)) (setq colour (mix (vec3 0.85 0.83 0.78) (vec3 0.08 0.09 0.12) dark))))
	(setq colour (+ colour (* sun_light (+ (* 1.6 (ease 0.982 0.988 to)) (* 0.25 (pow to 10.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
