;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what a garden maze is out under, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the lawn, which is
; only ever in the ball. A line of trees, a blue sky with clouds in it and
; the sun; in the dark world the stars and the moon.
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
		colour (mix (mix (vec3 0.62 0.78 0.92) (vec3 0.12 0.32 0.72) (ease 0.0 0.8 high)) (mix (vec3 0.06 0.1 0.2) (vec3 0.01 0.015 0.05) (ease 0.0 0.8 high)) dark))
	(when (> (:y d) 0.06)
		(defq q (/ (:xz d) (+ 0.15 (:y d))) cloud (ease 0.5 0.78 (+ (* 0.65 (noise2 (* q 1.6))) (* 0.35 (noise2 (+ (vec2 7.0 3.0) (* q 4.1)))))))
		(setq colour (mix colour (mix (vec3 1.0) (vec3 0.1 0.13 0.22) dark) (* 0.85 cloud (ease 0.06 0.3 (:y d)))))
		;the stars, one in some of the cells of a lattice
		(defq s (* d 26.0) i (floor s) one (lattice3 i))
		(if (> one 0.93) (setq colour (+ colour (* dark (- 1.0 cloud) (vec3 1.2) (- 1.0 (ease 0.06 0.2 (length (- (fract s) (vec3 0.5))))))))))
	;the trees, as high as each is
	(defq round (atan2 (:z d) (:x d)) top (+ 0.1 (* 0.16 (noise2 (vec2 (* 5.0 (+ round 4.0)) 1.0))) (* 0.05 (noise2 (vec2 (* 31.0 (+ round 4.0)) 9.0)))))
	(setq colour (mix (mix (vec3 0.08 0.2 0.05) (vec3 0.01 0.03 0.04) dark) colour (ease (- top 0.02) (+ top 0.01) (:y d))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.6 (ease 0.985 0.99 to)) (* 0.25 (pow to 14.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
