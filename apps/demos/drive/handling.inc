;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive, how a car handles: a car seen from above as one wheel at each axle,
; how fast it goes forward, how fast sideways and how fast it turns, moved
; on a short step at a time by its steering, its throttle and its brake.
;
; Each axle's tyres grip by how far the way they roll is from the way they
; are going, their slip, more as it grows to a peak and then less, so a
; car pushed past its grip slides, and one sliding grips less still. How
; much each axle can grip is how much of the car's weight is on it, which
; goes back as it pulls away and forward as it brakes, and what it gives
; to pulling or braking it has not to turn. So a car turned in too fast
; runs wide, one given too much throttle out of a slow bend steps its back
; out, and one that lifts in a bend may spin. Its grip all told, its top
; speed, how hard it pulls away and brakes, are line.inc's, the same car
; the auto pilot drives. Every force is of a kilogram of the car.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/trig.inc")

;how far its weight's middle is behind the front axle and in front of the
;rear one, and how high; how hard it is to turn, the square of the reach
;of its weight about its middle; how much more the rear tyres grip,
;wider, so it is steady at its limit; the tyres' curve, how sharply the
;grip rises with slip and how much of it is left sliding; the least share
;of its weight an axle keeps, and of its grip across when pulling or
;braking takes the rest; how slow it goes as it is steered, not slid, if
;it is sliding no faster than so, and the least speed its tyres' slip is
;taken of, so it is never steep at a crawl; what slows it off the
;throttle as well as the air, its engine.
;Its aid, that keeps it from spinning: how much faster than its grip
;holds at its speed it may turn, and the most it slides across the way
;it points, the tan of the angle
(defq +cg_front (n2d 1.85) +cg_rear (n2d 1.75) +cg_high (n2d 0.3) +yaw_k2 (n2d 1.7)
	+rear_grip (n2d 1.1) +tyre_b (n2d 12) +tyre_c (n2d 1.6)
	+load_least (n2d 0.2) +grip_least +double_1/10 +handle_slow +double_4 +slide_least +double_1/2
	+coast_least (n2d 0.8) +yaw_aid (n2d 1.2) +slide_aid (n2d 0.36))

(defun tyre-grip (most slip)
	; (tyre-grip most slip) -> double
	;how hard an axle's tyres push across, of the most they grip, by their
	;slip: rising to the most at about 7 degrees, falling past it
	(* most (sin (* +tyre_c (atan (* +tyre_b slip))))))

(defun car-step (vx vy r steer throttle brake h)
	; (car-step vx vy r steer throttle brake h) -> (vx vy r)
	;a car going vx forward and vy to its right, turning r to its right,
	;m/s and radians a second, after a short step of h seconds: its front
	;wheels steered to the right so far, radians, its throttle and its
	;brake each 0 to 1. It never goes backwards. Slower than +handle_slow it
	;goes where it is steered, its tyres do not slip, unless it is sliding,
	;when its tyres slow it as they do any slide. Its aid holds how fast it
	;turns and how far it slides across, so it may step out but not spin
	(defq wb (+ +cg_front +cg_rear)
		drive (* throttle (min +car_traction (/ +car_power (max vx +double_1))))
		stop (* brake +car_brake)
		ax (- drive (* +car_drag vx vx) (* (- +double_1 throttle) +coast_least) stop))
	(cond
		((and (< vx +handle_slow) (< (abs vy) +slide_least))
			(setq vx (max +double_0 (+ vx (* ax h))) r (/ (* vx (sin steer)) (* wb (cos steer))) vy (* r +cg_rear)))
		(:t ;the weight on each axle, of the wheelbase, moved by how hard it
			;speeds up or slows, of all it is pressed down by, its grip, most of
			;it the air's at speed; the most each grips across, less what it gives
			;to pulling, the rear, or braking, shared as the weight is
			(defq wf (max +load_least (- +cg_rear (/ (* ax +cg_high) +car_grip)))
				wr (max +load_least (+ +cg_front (/ (* ax +cg_high) +car_grip)))
				front (/ (* +car_grip wf) wb) rear (/ (* +car_grip wr +rear_grip) wb)
				xf (/ (* stop wf) (+ wf wr)) xr (+ drive (/ (* stop wr) (+ wf wr)))
				front (sqrt (max (* front front +grip_least) (- (* front front) (* xf xf))))
				rear (sqrt (max (* rear rear +grip_least) (- (* rear rear) (* xr xr))))
				cs (cos steer) sn (sin steer)
				ux (max vx +handle_slow)
				yf (neg (tyre-grip front (- (atan2 (+ vy (* +cg_front r)) ux) steer)))
				yr (neg (tyre-grip rear (atan2 (- vy (* +cg_rear r)) ux))))
			(setq vx (max +double_0 (+ vx (* h (- (+ ax (* vy r)) (* yf sn)))))
				vy (+ vy (* h (- (+ (* yf cs) yr) (* vx r))))
				r (+ r (* h (/ (- (* +cg_front yf cs) (* +cg_rear yr)) +yaw_k2)))
				;the aid
				most (/ (* +yaw_aid +car_grip) (max +handle_slow (sqrt (+ (* vx vx) (* vy vy)))))
				r (max (neg most) (min most r))
				most (* (max vx +handle_slow) +slide_aid)
				vy (max (neg most) (min most vy)))))
	(list vx vy r))
