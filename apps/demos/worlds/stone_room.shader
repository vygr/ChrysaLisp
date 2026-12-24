;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the ring of stones a maze is in the middle of, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the turf, which is
; only ever in the ball. Twelve great stones in a ring, one laid across
; each two of them, a plain past them and a wide sky; in the dark world the
; stars, and what is left of the light low down.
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
		high (clamp (:y d) 0.0 1.0)
		colour (mix (mix (vec3 0.95 0.78 0.58) (vec3 0.25 0.42 0.7) (ease 0.0 0.55 high)) (mix (vec3 0.1 0.16 0.24) (vec3 0.008 0.012 0.04) (ease 0.0 0.5 high)) dark))
	;long thin cloud, and the stars, one in some of the cells of a lattice
	(when (> (:y d) 0.05)
		(defq q (/ (:xz d) (+ 0.2 (:y d))) cloud (ease 0.52 0.8 (+ (* 0.7 (noise2 (* q (vec2 0.9 2.8)))) (* 0.3 (noise2 (* q (vec2 2.9 7.0)))))) s (* d 26.0) i (floor s))
		(setq colour (mix colour (mix (vec3 1.05 0.92 0.8) (vec3 0.09 0.12 0.2) dark) (* 0.7 cloud)))
		(if (> (lattice3 i) 0.92) (setq colour (+ colour (* dark (- 1.0 cloud) (vec3 1.3) (- 1.0 (ease 0.06 0.2 (length (- (fract s) (vec3 0.5))))))))))
	;the stones, by which twelfth of the way round it is and how high up
	(defq turn (* 1.9099 (+ (atan2 (:z d) (:x d)) 3.1416)) which (floor turn) off (abs (- (fract turn) 0.5)) up_it (/ (:y d) (max (length (:xz d)) 0.001))
		own (lattice2 (vec2 which 3.0)) rough (noise2 (vec2 (* 9.0 turn) (* 14.0 up_it)))
		stone (mix (vec3 0.42 0.4 0.37) (vec3 0.045 0.055 0.075) dark))
	(if (< up_it 0.02) (setq colour (* (mix (vec3 0.24 0.36 0.1) (vec3 0.02 0.05 0.06) dark) (+ 0.7 (* 0.5 rough)))))
	(if (or (and (< off (+ 0.27 (* 0.04 rough))) (< up_it 0.92) (> up_it -0.1)) (and (>= up_it 0.92) (< up_it (+ 1.14 (* 0.05 own))) (> own 0.12)))
		(setq colour (* stone (+ 0.5 (* 0.5 rough) (* 0.3 own)) (if (< (abs (- up_it 0.92)) 0.012) 0.4 1.0))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.6 (ease 0.982 0.988 to)) (* 0.3 (pow to 10.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
