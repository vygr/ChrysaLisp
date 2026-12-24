;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the jungle a maze of bamboo is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past it, which is only
; ever in the ball. Trunks all round, hung with creeper, and the leaves
; closed over it but for where the sky comes through; in the dark world the
; stars do, and eyes look out from between the trees.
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
		up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416)) q (/ (:xz d) (+ 0.3 (abs (:y d))))
		mist (noise2 (vec2 (* 3.0 turn) (* 2.0 up_it))) colour (mix (mix (vec3 0.2 0.42 0.14) (vec3 0.5 0.7 0.32) mist) (mix (vec3 0.01 0.05 0.06) (vec3 0.03 0.12 0.13) mist) dark))
	;the trunks, some near and some far
	(defq far_x (* 9.0 turn) far_one (floor far_x) near_x (* 3.0 turn) near_one (floor near_x))
	(if (< (abs (- (fract far_x) 0.5)) (+ 0.1 (* 0.16 (lattice2 (vec2 far_one 3.0))))) (setq colour (mix (vec3 0.15 0.22 0.09) (vec3 0.012 0.035 0.045) dark)))
	;eyes, a pair in some of the gaps
	(defq ex (* 6.0 turn) e_one (floor ex) e_at (+ 0.12 (* 0.4 (lattice2 (vec2 e_one 14.0)))) e_off (length (vec2 (- (abs (- (fract ex) 0.5)) 0.06) (* 3.8 (- up_it e_at)))))
	(if (> (lattice2 (vec2 e_one 21.0)) 0.6) (setq colour (+ colour (* dark (vec3 1.3 1.0 0.15) (- 1.0 (ease 0.025 0.04 e_off))))))
	(defq side (- (fract near_x) 0.5) wide (+ 0.12 (* 0.12 (lattice2 (vec2 near_one 9.0)) ) (* 0.06 (max 0.0 (- 0.3 up_it)))) bark (noise2 (vec2 (* 60.0 turn) (* 4.0 up_it))) creeper (ease 0.55 0.65 (noise2 (vec2 (+ (* 14.0 turn) (* 2.0 up_it)) (* 5.0 up_it)))))
	(if (and (< (abs side) wide) (> (lattice2 (vec2 near_one 33.0)) 0.25))
		(setq colour (* (- 1.15 (/ (abs side) wide)) (+ 0.5 (* 0.7 bark)) (mix (mix (vec3 0.36 0.25 0.15) (vec3 0.2 0.42 0.08) creeper) (mix (vec3 0.03 0.035 0.05) (vec3 0.02 0.12 0.11) creeper) dark))))
	;the leaves over it, and the sky through them
	(when (> up_it (+ 0.7 (* 0.4 (noise2 (vec2 (* 7.0 turn) 5.0)))))
		(defq leaf (+ (* 0.6 (noise2 (* q 5.0))) (* 0.4 (noise2 (* q 17.0)))) through (ease 0.6 0.68 (+ (* 0.7 (noise2 (+ (vec2 3.0 8.0) (* q 2.4)))) (* 0.3 (noise2 (* q 11.0))))))
		(setq colour (mix (* (+ 0.25 (* 1.1 leaf)) (mix (vec3 0.2 0.46 0.08) (vec3 0.015 0.07 0.07) dark)) (mix (vec3 0.95 1.05 0.9) (vec3 0.1 0.16 0.3) dark) through)))
	(if (< up_it 0.03) (setq colour (* (+ 0.5 (* 0.6 bark)) (mix (vec3 0.2 0.3 0.08) (vec3 0.01 0.05 0.05) dark))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.3 (ease 0.982 0.99 to)) (* 0.25 (pow to 10.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
