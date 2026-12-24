;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what a maze on a grid is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past it, which is only ever
; in the ball. A plain of lines to a far range of towers, and over it all,
; where the ball sees most, a great arch of a ship that looks down.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;the eye's ways and half how much it sees, in the room, up its y
(definput :vec3 forward right up)
(definput :vec2 spread)
;the way to the light, in the room, its colour, and how dark the world is
(definput :vec3 sun_room sun_light)
(definput :float dark lit_up)

(defvarying :vec2 screen)

;how far outside a box a place is, below 0 in it
(defun box-far :float (:vec2 at middle half)
	(defq d (- (abs (- at middle)) half))
	(+ (length (max d (vec2 0.0))) (min (max (:x d) (:y d)) 0.0)))

(defun main :vec4 (:vec2 frag)
	(defq d (normalize (+ forward (* right (* (:x screen) (:x spread))) (* up (* (:y screen) (:y spread)))))
		up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416)) line (mix (vec3 0.05 0.6 1.0) (vec3 0.1 0.85 1.0) dark)
		colour (mix (mix (vec3 0.62 0.72 0.8) (vec3 0.9 0.94 0.97) (ease 0.0 1.4 up_it)) (mix (vec3 0.02 0.13 0.2) (vec3 0.004 0.008 0.016) (ease 0.0 0.9 up_it)) dark))
	;lines in the sky, in squares, dim
	(when (> (:y d) 0.25)
		(defq p (abs (- (fract (* 1.6 (/ (:xz d) (:y d)))) (vec2 0.5))))
		(setq colour (+ colour (* line (mix 0.12 0.22 dark) (ease 0.47 0.49 (max (:x p) (:y p))) (ease 0.25 0.6 (:y d))))))
	;the towers, a light up each and windows
	(defq ti (floor (* 11.0 turn)) tx (fract (* 11.0 turn)) tall (+ 0.12 (* 0.62 (lattice2 (vec2 ti 4.0)) (lattice2 (vec2 ti 9.0)))) wide (+ 0.25 (* 0.22 (lattice2 (vec2 ti 6.0)))))
	(when (and (< up_it tall) (< (abs (- tx 0.5)) wide))
		(setq colour (mix (vec3 0.5 0.56 0.62) (vec3 0.01 0.02 0.035) dark))
		(if (or (< (abs (- tx 0.5)) 0.025) (> up_it (- tall 0.014))) (setq colour (if (> (lattice2 (vec2 ti 2.0)) 0.75) (vec3 1.0 0.45 0.08) line))))
	;the ship: a bar, a leg at each end of it, what hangs under its middle,
	;its edges lit, and a slit it looks through
	(defq over (/ 0.52 (max (:y d) 0.05)) at (if (> (:y d) 0.2) (vec2 (abs (* over (:x d))) (- 0.04 (* over (:z d)))) (vec2 9.0))
		bar (box-far at (vec2 0.0 0.27) (vec2 0.4 0.075)) step (box-far at (vec2 0.0 0.15) (vec2 0.27 0.05)) neck (box-far at (vec2 0.0 0.05) (vec2 0.1 0.075)) leg (box-far at (vec2 0.31 -0.06) (vec2 0.085 0.28)) toe (box-far at (vec2 0.27 -0.33) (vec2 0.13 0.05))
		body (min (min (min bar step) neck) (min leg toe)) red (vec3 1.0 0.32 0.05))
	(if (< body 0.0) (setq colour (mix (vec3 0.42 0.46 0.52) (vec3 0.03 0.03 0.04) dark)))
	(defq seams (min (min (abs bar) (abs step)) (min (abs neck) (min (abs leg) (abs toe)))))
	(if (< body 0.004) (setq colour (+ colour (* red (+ (- 1.0 (ease 0.006 0.014 seams)) (* 0.25 (- 1.0 (ease 0.0 0.05 seams))))))))
	(setq colour (+ colour (* red 0.35 (exp (* -14.0 (max body 0.0))))))
	(if (< (box-far at (vec2 0.0 0.27) (vec2 0.2 0.016)) 0.0) (setq colour (vec3 1.0 0.85 0.6)))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.2 (ease 0.97 0.99 to)) (* 0.25 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
