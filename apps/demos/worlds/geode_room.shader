;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what a maze in a geode is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past it, which is only ever
; in the ball. A hollow in the rock, all crystals, that point in to its
; middle, and where the ball sees most a crack in its top with the day in it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./gem.shader")

;the eye's ways and half how much it sees, in the room, up its y
(definput :vec3 forward right up)
(definput :vec2 spread)
;the way to the light, in the room, its colour, and how dark the world is
(definput :vec3 sun_room sun_light)
(definput :float dark lit_up)

(defvarying :vec2 screen)

(defun main :vec4 (:vec2 frag)
	(defq d (normalize (+ forward (* right (* (:x screen) (:x spread))) (* up (* (:y screen) (:y spread)))))
		up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416)) over (/ (:xz d) (max (:y d) 0.05)) r (length over)
		violet (vec3 0.42 0.12 0.72) pale (vec3 0.86 0.66 1.0)
		;crystals of the sides, long up it, and of the roof, about its middle
		f (if (> up_it 1.0) (facet-at (* 3.2 over)) (facet-at (vec2 (* 5.0 turn) (* 2.2 up_it)))) own (:y f) edge (- 1.0 (ease 0.0 0.08 (:x f)))
		stone (* (vec3 0.42 0.37 0.31) (+ 0.5 (* 0.7 (noise2 (vec2 (* 9.0 turn) (* 9.0 up_it))))))
		gem (+ (* (mix violet pale (* own own own)) (+ 0.25 (* 0.75 (:z f)))) (* 0.4 edge pale))
		colour (mix (mix gem stone 0.6) gem dark))
	;the crack, the light that comes in by it and what that falls on
	(defq crack (abs (+ (:x over) (* 0.3 (:y over)) (* 0.35 (- (noise2 (vec2 (* 4.0 (:y over)) 3.0)) 0.5)))) open (if (> (:y d) 0.2) (- 1.0 (ease 0.05 0.09 (+ crack (* 0.12 (ease 0.4 0.9 (abs (:y over))))))) 0.0) day (mix (vec3 1.0 0.95 0.85) (vec3 0.3 0.42 0.8) dark))
	(setq colour (mix colour (* 1.4 day) open))
	(if (> (:y d) 0.0) (setq colour (+ colour (* 0.5 day (exp (* -5.0 crack)) (ease 0.1 0.6 (:y d)) (+ 0.4 own)))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.2 (ease 0.97 0.99 to)) (* 0.25 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
