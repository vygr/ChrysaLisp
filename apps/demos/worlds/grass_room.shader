;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the meadows a maze of straw is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the grass, which is
; only ever in the ball. Hills one behind another, a windmill on them, and
; white clouds in a blue sky; in the dark world the stars and the moon, and
; a lamp lit in the mill.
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
		high (clamp (:y d) 0.0 1.0) up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416))
		colour (mix (mix (vec3 0.7 0.86 0.97) (vec3 0.16 0.42 0.85) (ease 0.0 0.8 high)) (mix (vec3 0.07 0.13 0.25) (vec3 0.01 0.015 0.05) (ease 0.0 0.8 high)) dark))
	(when (> (:y d) 0.06)
		(defq q (/ (:xz d) (+ 0.15 (:y d))) cloud (ease 0.55 0.75 (+ (* 0.65 (noise2 (* q 1.1))) (* 0.35 (noise2 (+ (vec2 7.0 3.0) (* q 3.3)))))) s (* d 26.0) i (floor s))
		(setq colour (mix colour (mix (vec3 1.05) (vec3 0.12 0.15 0.25) dark) (* 0.9 cloud (ease 0.06 0.3 (:y d)))))
		(if (> (lattice3 i) 0.93) (setq colour (+ colour (* dark (- 1.0 cloud) (vec3 1.2) (- 1.0 (ease 0.06 0.2 (length (- (fract s) (vec3 0.5))))))))))
	;the hills, the far ones paler
	(defq far_hill (+ 0.12 (* 0.2 (noise2 (vec2 (* 1.5 turn) 3.0)))) near_hill (+ 0.02 (* 0.16 (noise2 (vec2 (* 2.0 turn) 8.0)))))
	(if (< up_it far_hill) (setq colour (mix (vec3 0.42 0.62 0.42) (vec3 0.03 0.07 0.12) dark)))
	;the mill, a quarter of the way round: its tower, its cap and its sails
	(defq x (* 1.5708 (- turn 2.5)) ax (abs x) sx x sy (- up_it 0.62) r (length (vec2 sx sy)) a (abs (- (fract (+ 0.13 (* 0.6366 (+ (atan2 sy sx) 3.1416)))) 0.5)))
	(when (< ax 0.6)
		(if (and (< up_it 0.62) (< ax (- 0.17 (* 0.12 up_it)))) (setq colour (mix (vec3 0.95 0.92 0.85) (vec3 0.1 0.13 0.22) dark)))
		(if (and (>= up_it 0.6) (< up_it (- 0.74 (* 0.8 ax)))) (setq colour (mix (vec3 0.5 0.16 0.1) (vec3 0.06 0.03 0.06) dark)))
		(if (< (length (vec2 (* 1.4 x) (- up_it 0.38))) 0.045) (setq colour (mix (vec3 0.15 0.2 0.25) (vec3 1.5 1.0 0.4) dark)))
		(if (and (< r 0.45) (< (* a r) (if (> r 0.1) 0.035 0.012))) (setq colour (mix (vec3 0.35 0.24 0.15) (vec3 0.03 0.03 0.06) dark))))
	(if (< up_it near_hill) (setq colour (* (+ 0.75 (* 0.4 (noise2 (vec2 (* 40.0 turn) (* 30.0 up_it))))) (mix (vec3 0.36 0.6 0.15) (vec3 0.02 0.06 0.08) dark))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.6 (ease 0.985 0.99 to)) (* 0.25 (pow to 14.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
