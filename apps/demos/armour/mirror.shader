;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, what glass and bare metal mirror, (sky-in), for a pixel shader
; to import: the sky, and below the horizon the street, painted as the
; ground is, by the map of the city.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/armour/ground_paint.shader")
(import "apps/demos/armour/lamps.shader")
(import "apps/demos/armour/kinds.inc")

;where the haze begins and is whole
(defconst haze_near 1500.0 haze_far 7500.0)

;the street at p, painted as the ground is, ground_paint.shader, a pixel
;foot across: which block it is of, and in it which road, junction,
;pavement or the block's own ground, as city.inc lays them
(defun street :vec3 (:vec2 p :float foot)
	(defq bi (clamp (floor (/ (+ (:x p) 640.0) 128.0)) 0.0 9.0) bj (clamp (floor (/ (+ (:y p) 640.0) 128.0)) 0.0 9.0)
		x0 (- (* bi 128.0) 640.0) z0 (- (* bj 128.0) 640.0) u (- (:x p) x0) w (- (:y p) z0)
		lw (map-at bi 0.0) le (map-at (+ bi 1.0) 0.0) ln (map-at bj 1.0) ls (map-at (+ bj 1.0) 1.0)
		x1 (* lw 1.75) x2 (- 128.0 (* le 1.75)) z1 (* ln 1.75) z2 (- 128.0 (* ls 1.75))
		kind (map-at bi (+ bj 2.0)) m (vec3 (:x p) (:y p) 0.0) away 100.0)
	;on a road if not between its block's roads
	(defq on_x (- 1.0 (* (step-of x1 u) (step-of u x2))) on_z (- 1.0 (* (step-of z1 w) (step-of w z2))))
	(cond
		((> (* on_x on_z) 0.5) (setq kind (float +ground_junction)))
		((> on_x 0.5)
			;a road along z, its middle the block's edge
			(setq kind (float +ground_road) away (min (- w z1) (- z2 w)) m (vec3 (:y p) (- u (* 128.0 (step-of 64.0 u))) (mix lw le (step-of 64.0 u)))))
		((> on_z 0.5)
			(setq kind (float +ground_road) away (min (- u x1) (- x2 u)) m (vec3 (:x p) (- w (* 128.0 (step-of 64.0 w))) (mix ln ls (step-of 64.0 w)))))
		((< (min (min (- u x1) (- x2 u)) (min (- w z1) (- z2 w))) 4.0) (setq kind (float +ground_pave))))
	(ground-colour kind m away foot))

;what glass at n at p shows, seen along d, from so far: above the
;horizon the sky, the haze low down, a little of the day's light, the
;flatter the more; below it the street it looks down on, painted, lit by
;the day and the sky, and the street lamps by night, into the haze as far
;as the eye and it are; the light as the app has it, the phases of the
;ground's waves, city.inc's (city-height), how big a pixel is at a
;distance of 1, and how much the lamps are on
(defun sky-in :vec3 (:vec3 d n p sun daylight above haze :vec4 waves :float pixel dist lamps_on)
	(defq r (- d (* (* 2.0 (dot d n)) n)) up (clamp (* (:y r) 2.5) 0.0 1.0)
		down (clamp (* (+ (:y r) 0.02) -50.0) 0.0 1.0) shine (* (max (dot r sun) 0.0) (max (dot r sun) 0.0))
		sky (+ (mix haze above up) (* daylight (* 0.3 (* shine shine)))) seen sky)
	(when (< (:y r) -0.02)
		;where the look meets the ground, found again from its height there
		(defq t (/ (- 0.0 (:y p)) (:y r)) hit (+ (:xz p) (* (:xz r) t)))
		(setq t (/ (- (ground-y hit waves) (:y p)) (:y r)) hit (+ (:xz p) (* (:xz r) t)))
		(setq t (/ (- (ground-y hit waves) (:y p)) (:y r)) hit (+ (:xz p) (* (:xz r) t)))
		(defq grey (mix (vec3 (dot above (vec3 0.3 0.59 0.11))) above 0.4)
			lit (+ (* daylight (* 0.9 (max (:y sun) 0.0))) (* grey 0.7) (vec3 0.04)))
		(if (> lamps_on 0.0) (setq lit (+ lit (* lamps_on
			(lamps (vec3 (:x hit) (ground-y hit waves) (:y hit)) (vec3 0.0 1.0 0.0) waves)))))
		(setq seen (mix sky (mix (* (street hit (* pixel (+ dist t))) lit) haze (ease haze_near haze_far (+ dist t))) down)))
	seen)
