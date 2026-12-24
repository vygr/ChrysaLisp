;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the town it rains on, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the kerb, which is
; only ever in the ball. Tall plain blocks all round under low cloud, and
; in the dark world their signs lit, pink and blue, and some windows.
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
		high (max (:y d) 0.0) q (/ (:xz d) (+ 0.3 high)) cloud (+ (* 0.6 (noise2 (* q 1.7))) (* 0.4 (noise2 (* q 4.3))))
		colour (mix (mix (vec3 0.36 0.4 0.46) (vec3 0.82 0.86 0.9) cloud) (mix (vec3 0.03 0.03 0.07) (vec3 0.13 0.1 0.2) cloud) dark)
		;which side of the street, how far along that, and up it
		wide (max (abs (:x d)) (abs (:z d))) by_x (> (abs (:x d)) (abs (:z d))) side (/ (if by_x (:z d) (:x d)) wide) which (if by_x (if (> (:x d) 0.0) 1.0 5.0) (if (> (:z d) 0.0) 9.0 13.0))
		up_it (/ (:y d) wide) block (floor (* 3.0 (+ side 1.0))) own (lattice2 (vec2 block which)))
	(when (< up_it (+ 0.45 (* 0.75 own)))
		(defq p (vec2 (* 15.0 side) (* 13.0 up_it)) f (abs (- (fract p) (vec2 0.5))) i (floor p) pane (* (- 1.0 (ease 0.3 0.36 (:x f))) (- 1.0 (ease 0.2 0.26 (:y f))))
			lit_one (if (> (lattice2 (+ i (vec2 40.0 (+ 40.0 which)))) 0.72) 1.0 0.0)
			;a sign up the middle of each block
			along (abs (- (fract (* 3.0 (+ side 1.0))) 0.5)) sign (* (- 1.0 (ease 0.1 0.14 along)) (ease 0.1 0.14 up_it) (- 1.0 (ease 0.42 0.46 up_it))) hue (lattice2 (vec2 (+ block 3.0) (+ which 21.0))))
		(setq colour (* (+ 0.6 (* 0.6 own)) (mix (vec3 0.34 0.36 0.4) (vec3 0.03 0.035 0.07) dark))
			colour (mix colour (mix (vec3 0.5 0.57 0.64) (mix (vec3 0.02 0.03 0.06) (vec3 1.0 0.75 0.4) lit_one) dark) pane)
			colour (mix colour (if (> hue 0.5) (mix (vec3 0.6 0.2 0.35) (vec3 1.4 0.2 0.8) dark) (mix (vec3 0.15 0.4 0.55) (vec3 0.1 0.9 1.4) dark)) sign)))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (* 0.35 (pow to 14.0)))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
