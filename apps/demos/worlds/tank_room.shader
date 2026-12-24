;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what a maze in a fish tank is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the glass edge, which
; is only ever in the ball. Water, the top of it shaking over all, a reef
; with weed, a few big fish, air going up, and a cat that looks in.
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
	;the time is not given to a room: nothing in it moves but as the ball does
	(defq d (normalize (+ forward (* right (* (:x screen) (:x spread))) (* up (* (:y screen) (:y spread)))))
		up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416))
		colour (mix (mix (vec3 0.03 0.25 0.4) (vec3 0.25 0.75 0.85) (ease -0.2 1.2 up_it)) (mix (vec3 0.005 0.02 0.07) (vec3 0.03 0.12 0.26) (ease -0.2 1.2 up_it)) dark)
		lamp_day (mix 1.0 0.3 dark))
	;the top of the water, and the light that comes down through it
	(when (> (:y d) 0.35)
		(defq p (* 3.0 (/ (:xz d) (:y d))) a (- 1.0 (abs (- (* 2.0 (noise2 p)) 1.0))) b (- 1.0 (abs (- (* 2.0 (noise2 (+ (vec2 5.0 9.0) (* 1.7 p)))) 1.0))))
		(setq colour (+ colour (* lamp_day (ease 0.35 0.7 (:y d)) (+ 0.12 (* 1.1 (pow (* a b) 3.0))) (vec3 0.6 0.95 1.0)))))
	(setq colour (+ colour (* 0.16 lamp_day (ease 0.5 0.8 (noise2 (vec2 (* 6.0 turn) (* 0.4 up_it)))) (ease -0.1 0.6 up_it) (vec3 0.5 0.9 1.0))))
	;the cat, its nose to the glass
	(defq cx (- turn 2.5) cy (- up_it 0.62) ax (abs cx) head (length (vec2 (/ cx 0.34) (/ cy 0.42))) ear (and (> cy 0.2) (< (+ (* 2.2 (abs (- ax 0.21))) (- cy 0.2)) 0.33)))
	(when (or (< head 1.0) ear)
		(defq fur (* (+ 0.7 (* 0.3 (noise2 (vec2 (* 40.0 cx) (* 9.0 cy))))) (mix (vec3 0.85 0.5 0.2) (vec3 0.12 0.1 0.14) dark)) eye_at (length (vec2 (/ (- ax 0.14) 0.075) (/ (- cy 0.06) 0.085))))
		(setq colour (mix colour fur 0.85))
		(if (< eye_at 1.0) (setq colour (if (< (abs (- ax 0.14)) 0.016) (vec3 0.01) (vec3 0.5 1.1 0.25))))
		(if (< (+ (* 1.4 ax) (abs (+ cy 0.1))) 0.05) (setq colour (vec3 0.9 0.4 0.45))))
	;three big fish
	(defq fx (- (fract (/ (+ turn 0.4) 1.3333)) 0.5) lane (floor (/ (+ turn 0.4) 1.3333)) fy (- up_it (+ 0.3 (* 0.1 lane))) body (length (vec2 (/ fx 0.13) (/ fy 0.07))) tail (and (< fx -0.11) (> fx -0.2) (< (abs fy) (* 0.9 (- -0.09 fx)))))
	(if (or (< body 1.0) tail) (setq colour (* (mix 1.0 0.35 dark) (if (> (sin (* 55.0 fx)) 0.2) (vec3 1.0 0.5 0.08) (vec3 0.95 0.95 0.9)))))
	;the reef, and the weed that stands on it
	(defq hill (+ 0.05 (* 0.3 (noise2 (vec2 (* 3.2 turn) 3.0))) (* 0.08 (noise2 (vec2 (* 17.0 turn) 6.0)))) lump (noise2 (vec2 (* 20.0 turn) (* 16.0 up_it)))
		blade (+ (* 26.0 turn) (* 1.4 (sin (+ (* 5.0 up_it) (* 9.0 turn))))) tall (+ hill (* 0.5 (lattice2 (vec2 (floor blade) 2.0)))))
	(if (and (< up_it tall) (< (abs (- (fract blade) 0.5)) 0.22) (> (lattice2 (vec2 (floor blade) 7.0)) 0.45)) (setq colour (mix (vec3 0.12 0.5 0.16) (vec3 0.02 0.12 0.14) dark)))
	(if (< up_it hill) (setq colour (* (+ 0.4 (* 0.8 lump)) (mix (mix (vec3 0.9 0.3 0.45) (vec3 0.55 0.3 0.8) (ease 0.4 0.6 (noise2 (vec2 (* 4.0 turn) 1.0)))) (vec3 0.1 0.08 0.24) dark))))
	;the air going up
	(defq bq (vec2 (* 9.0 turn) (* 9.0 up_it)) bi (floor bq) bo (length (- bq bi (vec2 0.5))) big (* 0.35 (lattice2 bi)))
	(if (and (> (lattice2 (vec2 (:x bi) 5.0)) 0.72) (> up_it hill)) (setq colour (+ colour (* 0.5 lamp_day (- 1.0 (ease 0.02 0.08 (abs (- bo big))))))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.2 (ease 0.97 0.99 to)) (* 0.25 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
