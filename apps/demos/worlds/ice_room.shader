;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the far north a maze of ice is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the snow, which is
; only ever in the ball. Icebergs all round, four igloos before them, and a
; pale clear sky; in the dark world the stars and the northern lights, in
; curtains, and a lamp lit in each igloo.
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
		high (max (:y d) 0.0) up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416))
		colour (mix (mix (vec3 0.93 0.95 0.97) (vec3 0.3 0.58 0.88) (ease 0.0 0.7 high)) (mix (vec3 0.04 0.12 0.18) (vec3 0.004 0.01 0.035) (ease 0.0 0.5 high)) dark))
	;the stars, and curtains of light, bright at the foot and gone upwards
	(when (> (:y d) 0.03)
		(defq s (* d 26.0) i (floor s) q (/ (:xz d) (+ 0.35 high)) fold (+ (* 1.3 (noise2 (* q 1.1))) (* 0.35 (noise2 (* q 3.7)))) hem (fract (+ (* 0.9 (:x q)) (* 1.6 fold)))
			curtain (* (ease 0.0 0.1 hem) (- 1.0 (ease 0.1 0.85 hem)) (+ 0.45 (* 0.75 (noise2 (* q (vec2 3.0 16.0)))))))
		(if (> (lattice3 i) 0.92) (setq colour (+ colour (* dark (vec3 1.3) (- 1.0 (ease 0.06 0.2 (length (- (fract s) (vec3 0.5)))))))))
		(setq colour (+ colour (* dark 0.95 curtain (mix (vec3 0.08 1.0 0.5) (vec3 0.55 0.2 0.95) (ease 0.1 0.6 hem))))))
	;icebergs, each a peak or two of flat faces
	(defq x (* 3.0 turn) which (floor x) f (- x which) own (lattice2 (vec2 which 8.0)) lean (+ 0.25 (* 0.5 own)) peak (* (+ 0.28 (* 0.6 own)) (if (< f lean) (/ f lean) (/ (- 1.0 f) (- 1.0 lean)))))
	(if (< up_it (+ 0.05 peak))
		(setq colour (* (+ 0.8 (* 0.25 (noise2 (vec2 (* 6.0 x) (* 9.0 up_it))))) (mix (if (< f lean) (vec3 0.88 0.95 1.0) (vec3 0.42 0.66 0.84)) (if (< f lean) (vec3 0.12 0.22 0.32) (vec3 0.03 0.08 0.15)) dark))))
	(if (< up_it 0.04) (setq colour (mix (vec3 0.9 0.94 1.0) (vec3 0.1 0.15 0.26) dark)))
	;an igloo each quarter of the way round: a half circle of blocks, and
	;its door
	(defq gx (* 1.5708 (- (fract turn) 0.5)) gy (- up_it 0.0) far (length (vec2 gx gy)))
	(when (and (< far 0.42) (> gy 0.0))
		(defq row (floor (* 14.0 gy)) edge (- 1.0 (ease 0.03 0.08 (- 0.5 (max (abs (- (fract (* 14.0 gy)) 0.5)) (abs (- (fract (+ (* 7.0 gx) (* 0.5 row))) 0.5)))))))
		(setq colour (* (- 1.0 (* 0.35 edge)) (- 1.15 far) (mix (vec3 0.95 0.98 1.0) (vec3 0.16 0.22 0.34) dark)))
		(if (< (length (vec2 gx gy)) 0.15) (setq colour (mix (vec3 0.12 0.2 0.3) (vec3 1.5 0.85 0.3) dark))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.6 (ease 0.982 0.988 to)) (* 0.25 (pow to 10.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
