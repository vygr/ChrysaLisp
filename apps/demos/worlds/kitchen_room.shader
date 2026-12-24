;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the kitchen a tiled floor is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the floor, which is
; only ever in the ball and what is polished. Units along the walls with
; more over them, tiles by turns as the floor's behind and on the ceiling,
; as that is most of what a ball shows from over it, a window in each wall
; and a round lamp; in the dark world the lamp is out and the sky is in the
; windows.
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
		most (max (abs (:x d)) (abs (:z d))) side (/ (if (> (abs (:x d)) (abs (:z d))) (:z d) (:x d)) most) up_it (/ (:y d) most)
		unit (mix (vec3 0.42 0.76 0.62) (vec3 0.03 0.1 0.13) dark)
		white (mix (vec3 0.88 0.85 0.78) (vec3 0.2 0.23 0.34) dark) black (mix (vec3 0.05 0.05 0.06) (vec3 0.012 0.015 0.03) dark)
		;which of the two a tile is, on a wall or overhead
		over (/ (:xz d) (max (:y d) 0.05)) tile (if (> up_it 1.05) (floor (* 3.2 over)) (floor (* 5.0 (vec2 side up_it))))
		colour (mix black white (mod (+ (:x tile) (:y tile) 200.0) 2.0)) door (abs (- (fract (* 3.0 side)) 0.5)))
	(cond
		((> up_it 1.05) (setq colour (* 0.9 colour))) ;the ceiling
		((and (< (abs side) 0.42) (> up_it 0.28) (< up_it 0.95)) ;a window, four panes
			(defq bar (min (abs side) (abs (- up_it 0.615))) rim (min (- 0.42 (abs side)) (min (- up_it 0.28) (- 0.95 up_it))))
			(setq colour (if (or (< bar 0.02) (< rim 0.04)) (mix (vec3 0.95) (vec3 0.16 0.2 0.3) dark)
				(mix (mix (vec3 0.75 0.9 1.15) (vec3 0.45 0.68 1.1) up_it) (vec3 0.14 0.2 0.42) dark))))
		((or (< up_it 0.16) (and (> (abs side) 0.5) (> up_it 0.5))) ;units, a gap between their doors
			(setq colour (* unit (+ 0.7 (* 0.3 (- 1.0 (ease 0.46 0.485 door)))))))
		((< up_it 0.2) (setq colour (mix (vec3 0.95 0.93 0.88) (vec3 0.14 0.18 0.28) dark))))
	;the lamp
	(when (> (:y d) 0.2)
		(defq off (length (- (/ (:xz d) (:y d)) (vec2 0.35 -0.25))))
		(setq colour (+ colour (* (- 1.0 dark) (vec3 1.0 0.92 0.75) (+ (* 1.4 (- 1.0 (ease 0.14 0.17 off))) (* 0.25 (- 1.0 (ease 0.0 0.6 off))))))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.6 (ease 0.98 0.987 to)) (* 0.2 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
