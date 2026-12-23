;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the beanstalk as the sky draws it, a part of a pixel shader:
; from the ground up to the station, with no counterweight past it, as
; a film has it, not as 40 m across would be seen from thousands of km:
; a line never thinner than two pixels, lit by the sun, dark in the
; planet's shadow, fading into the air as it nears the ground, a soft
; glow round it, its beacons blinking along it, and its climbers' lights
; going up and down it. Near the eye, the mesh of the stalk draws it
; over this.
;
; Lengths in the planet's radii, from the eye, as the sky's are.
; It needs lib/gpu/shaders/planet.shader imported before it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the stalk's colour, dark diamond fibre, its seams' glow, and its glow
;round it; its beacons, how far apart, radii, 100 km, their colours, and
;how big they are seen, pixels; its climbers, how big seen, pixels, and
;their light
(defconst stalk_fibre (vec3 0.2 0.21 0.24) stalk_seam (vec3 0.03 0.15 0.21)
	stalk_halo (vec3 0.25 0.45 0.6) beacon_apart "0.0166667" beacon_red (vec3 1.0 0.15 0.1)
	beacon_white (vec3 0.9 0.95 1.0) beacon_size 1.6 climber_size 2.2
	climber_light (vec3 1.0 0.85 0.6))

;where the way d passes the stalk's line nearest, held to its ends: how
;far along the line from the station, how far along d, how far from it
;seen, radians, and how far one along the line is seen across, radians
;at a distance of 1. at the station, way up from it, span how far it runs
;from there down and up
(defun stalk_near :vec4 (:vec3 d at way :vec2 span)
	(defq b (dot d way) e (* -1.0 (dot way at)) f (* -1.0 (dot d at))
		u (clamp (/ (- e (* b f)) (max (- 1.0 (* b b)) "0.000001")) (:x span) (:y span))
		p (+ at (* way u)) s (max (dot d p) "0.000001"))
	(vec4 u s (/ (length (- (* d s) p)) s) (sqrt (max (- 1.0 (* b b)) 0.0))))

;the stalk seen along the way d: its colour and how much of the pixel it
;covers, 0 to 1. at the station, way up from it, span how far it runs
;from there down and up, size its width and a pixel's width at a
;distance of 1; c the planet's middle, sun the way to the sun, and how
;far along d the planet is met, if it is, else -1, the stalk hidden past
;it; hole the stretch of it the mesh draws, from and to, left out
(defun stalk_seen :vec4 (:vec3 d at way :vec2 span size :vec3 c sun :float ground :vec2 hole :vec3 air_blue air_red)
	(defq near (stalk_near d at way span) u (:x near) s (:y near) miss (:z near))
	(if (or (<= (dot d (+ at (* way u))) 0.0) (and (> ground 0.0) (> s ground))
			(and (> u (:x hole)) (< u (:y hole))))
		(return (vec4 0.0)))
	(defq half (* 0.5 (/ (:x size) s)) pix (:y size)
		cover (clamp (+ (/ (- (max half pix) miss) pix) 0.5) 0.0 1.0))
	(if (<= cover 0.0) (return (vec4 0.0)))
	;lit by the sun as much as it is seen from it past the planet, reddened
	;through its air, on the side of it the eye sees as much as that side
	;faces the sun; its seams; then the air over it as it nears the ground
	(defq p (+ at (* way u)) from (- c p) across (- sun (* way (dot sun way))) side (- (* way (dot d way)) d)
		lit (* (sqrt (max (dot across across) 0.0))
			(+ 0.2 (* 0.8 (+ 0.5 (* 0.5 (dot (normalize (+ across (vec3 "0.00001"))) (normalize (+ side (vec3 "0.00001")))))))))
		colour (+ (* stalk_fibre (planet_sun_through sun from) (planet_sun_seen sun from) lit 1.8) stalk_seam)
		n (normalize (* from -1.0)) high (- (length from) 1.0) haze (* 0.85 (ease 0.025 0.0 high)))
	(vec4 (mix colour (planet_air_lit n d sun air_blue air_red) haze) cover))

;the light the stalk gives the way d, added over all: a soft glow round
;it, lit by the sun where it is, its beacons, and its climbers going up
;and down it, clock seconds, move how fast a climber gets faster over
;the half of its run at the ground's end and slower over the half at the
;station's, radii a second squared, lifts where along it they stop at the
;station, how long between one in and the next and how long one is there,
;seconds, and how far down it from there a car is drawn itself; the glow
;and the beacons left out of the stretch the mesh draws, hole; as
;stalk_seen
(defun stalk_lights :vec3 (:vec3 d at way :vec2 span size :vec3 c sun :float ground clock :vec2 move hole :vec4 lifts)
	(defq near (stalk_near d at way span) u (:x near) s (:y near) miss (:z near) seen (:w near))
	(if (or (<= (dot d (+ at (* way u))) 0.0) (and (> ground 0.0) (> s ground))) (return (vec3 0.0)))
	(defq pix (:y size) p (+ at (* way u)) from (- c p)
		air (- 1.0 (* 0.85 (ease 0.025 0.0 (- (length from) 1.0))))
		sunlit (* (planet_sun_seen sun from) (planet_sun_through sun from))
		m (/ miss pix) halo (* stalk_halo (+ 0.25 (* 0.75 sunlit)) 0.16 (exp (* -0.08 m m)))
		;the beacon nearest, red and white by turns, each blinking once a
		;second and a half, at its own time
		k (floor (+ (/ u beacon_apart) 0.5)) off (/ (* (- u (* k beacon_apart)) seen) (* s pix))
		r2 (+ (* m m) (* off off)) blink (ease 0.5 0.0 (fract (+ (/ clock 1.5) (* k 0.37))))
		beacon (* (mix beacon_white beacon_red (if (> (fract (* k 0.5)) 0.25) 1.0 0.0)) blink
			(exp (/ (* -1.0 r2) (* beacon_size beacon_size))) 1.4))
	;the cars, by the elevator's timetable, ./lift.inc: how long one is from
	;here to the station, up or down, ever slower to its middle, where it
	;turns over, then ever slower to still at the end, as near 1 g felt all
	;the way as can be, gentler at the ground's end, where the ground's own
	;g is felt as well; and so which is nearest here now, and how far off
	(defq gets_ground (:x move) gets_station (:y move) x (- (:x lifts) u) run_long (- (:x lifts) (:x span)) lights (vec3 0.0))
	(when (and (> x (:w lifts)) (< x (* 0.9999 run_long)))
		(defq most (sqrt (/ (* 2.0 run_long gets_ground gets_station) (+ gets_ground gets_station)))
			t1 (/ most gets_ground) t2 (/ most gets_station) d1 (* 0.5 most t1) d2 (* 0.5 most t2)
			long (+ t1 t2 (/ (- run_long d1 d2) most))
			left (if (< x d2) (sqrt (/ (* 2.0 x) gets_station))
				(if (< x (- run_long d1)) (+ t2 (/ (- x d2) most)) (- long (sqrt (/ (* 2.0 (- run_long x)) gets_ground)))))
			fast (min most (min (* gets_station left) (* gets_ground (- long left))))
			;one in, and one out, every so often: how many pixels apart they
			;are seen, and how far off the nearest of each
			apart (:y lifts) far (/ (* apart fast seen) (* s pix))
			up (/ (+ clock left) apart) down (/ (- clock (:z lifts) left) apart)
			off_up (* far (- up (floor (+ up 0.5)))) off_down (* far (- down (floor (+ down 0.5)))))
		;so many to a pixel they are one faint line
		(setq lights (* climber_light 1.5 (clamp (/ far (* 4.0 climber_size)) 0.0 1.0)
			(+ (exp (/ (* -1.0 (+ (* m m) (* off_up off_up))) (* climber_size climber_size)))
				(exp (/ (* -1.0 (+ (* m m) (* off_down off_down))) (* climber_size climber_size)))))))
	(* (+ (* (+ halo beacon) (if (and (> u (:x hole)) (< u (:y hole))) 0.0 1.0)) lights) air))
