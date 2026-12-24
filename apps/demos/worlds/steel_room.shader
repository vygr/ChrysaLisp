;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the workshop a tool drawer is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the bench, which is
; only ever in the ball and what is bare. Block walls, a dark roof with two
; long tubes under it, and the lamp over the bench; in the dark world the
; tubes are down to a glow.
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
		wall (mix (vec3 0.24 0.26 0.28) (vec3 0.04 0.06 0.08) dark) roof (mix (vec3 0.10 0.11 0.13) (vec3 0.02 0.03 0.05) dark)
		;the courses of the blocks, as high up as they are seen
		course (abs (- (fract (* 7.0 (/ (:y d) (max (length (:xz d)) 0.2)))) 0.5))
		colour (mix (* wall (- 1.0 (* 0.35 (ease 0.44 0.49 course)))) roof (ease 0.55 0.7 high)))
	;the tubes, each its light and a glow about it
	(when (> (:y d) 0.05)
		(defq q (/ (:xz d) (:y d)) off (abs (- (abs (:x q)) 0.55)) end (- 1.0 (ease 1.3 1.4 (abs (:y q)))))
		(setq colour (+ colour (* (mix (vec3 0.95 1.05 1.1) (vec3 0.12 0.3 0.34) dark) end (+ (* 1.5 (- 1.0 (ease 0.04 0.06 off))) (* 0.3 (- 1.0 (ease 0.0 0.45 off))))))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.6 (ease 0.975 0.985 to)) (* 0.22 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
