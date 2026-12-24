;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the street a yard of brick is by, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the pavement, which
; is only ever in the ball and what is wet. Tall houses all round, rows of
; windows in them, and the sky over; in the dark world some are lit.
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
		colour (mix (mix (vec3 0.8 0.84 0.88) (vec3 0.35 0.52 0.76) (ease 0.2 0.9 high)) (mix (vec3 0.1 0.09 0.17) (vec3 0.015 0.02 0.06) (ease 0.2 0.9 high)) dark)
		;round the street as houses, eight to each side of it, and up them
		side (if (> (abs (:x d)) (abs (:z d))) (/ (:z d) (abs (:x d))) (/ (:x d) (abs (:z d)))) which (if (> (abs (:x d)) (abs (:z d))) (if (> (:x d) 0.0) 1.0 -1.0) (if (> (:z d) 0.0) 2.0 -2.0))
		up_it (/ (:y d) (max (abs (:x d)) (abs (:z d)))) house (floor (* 4.0 side)) own (lattice2 (vec2 (+ house 20.0) (+ which 9.0))) roof (+ 0.75 (* 0.5 own)))
	(when (< up_it roof)
		(defq q (vec2 (* 12.0 side) (* 8.0 up_it)) f (abs (- (fract q) (vec2 0.5))) i (floor q)
			pane (* (- 1.0 (ease 0.2 0.24 (:x f))) (- 1.0 (ease 0.28 0.32 (:y f)))) lit_one (if (> (lattice2 (+ i (vec2 40.0 (+ 40.0 (* 7.0 which))))) 0.62) 1.0 0.0)
			wall (* (+ 0.65 (* 0.6 own)) (mix (vec3 0.42 0.24 0.18) (vec3 0.05 0.045 0.09) dark)))
		(setq colour (mix wall (mix (vec3 0.35 0.45 0.55) (mix (vec3 0.03 0.04 0.08) (vec3 1.3 0.85 0.35) lit_one) dark) pane)))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.6 (ease 0.98 0.987 to)) (* 0.2 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
