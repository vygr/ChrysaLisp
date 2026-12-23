;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the machines and the weapon held as they are drawn, from
; Anthony Green's scene.lisp. Each is boxes and balls placed from its
; middle and turned with it, moved by what it is doing: a crawler crouches
; before it leaps, a warden's shield drops as it vents, an eel's body goes
; where its head has been, and one destroyed sinks and is a wreck.
; (machine-draw) puts one on the lists of look.inc, and (weapon-draw) the
; weapon, placed from the eye, x right, y up and z ahead.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./look.inc")
(import "./hunt.inc")
(import "./arms.inc")

;module
(env-push)

(defun part (dx y dz w h d mat &optional light spin)
	;a box of a machine, from the middle and the turn of the one being
	;drawn, x z and yaw, glowing as it was hit, or by its own light
	(setd spin +double_0)
	(bind '(ox oz) (turned (+ yaw spin) dx dz))
	(box (+ x ox) y (+ z oz) w h d mat (+ yaw spin) (ifn light glow)))

(defun lit (mat)
	;a light's stuff, black once the machine is dead
	(if alive mat +mat_black_steel))

(defun shell (mat)
	;its paint, or a wreck's
	(if alive mat +mat_wreck))

(defun crawler-draw (m)
	(dbls (defq phase (* 7.0 (get :stride m)) sink (if alive 0.0 (min 0.42 (* 1.6 dead)))
			;down to wind up, flat in the leap, sagging as it recovers
			crouch (case mode
				(:windup (+ 0.18 (* 0.03 (sin (* time 60.0))))) (:pounce -0.12) (:recover 0.12) (:t 0.0))
			y (- (+ 0.78 (if alive (* 0.03 (sin (* 2.0 phase))) 0.0)) sink crouch))
		(part 0.0 y 0.0 0.72 0.42 0.92 (shell +mat_red_paint))
		(part 0.0 (+ y 0.26) 0.05 0.6 0.12 0.7 +mat_black_steel)
		(part 0.0 (+ y 0.36) 0.22 0.08 0.12 0.3 (shell +mat_yellow_paint))
		(part 0.0 (+ y 0.05) -0.55 0.42 0.3 0.26 +mat_gunmetal)
		(part 0.0 (+ y 0.08) -0.69 0.32 0.06 0.03 (lit +mat_red_light)
			(cond
				((not alive) 0.0)
				((eql mode :windup) (+ 9.0 (* 5.0 (sin (* time 40.0))) glow))
				((eql mode :recover) (+ 0.6 glow))
				((+ 3.0 (* 1.5 (sin (* time 9.0))) glow))))
		(each (# (part %0 (- y 0.12) -0.72 0.07 0.07 0.22 +mat_steel)) '(-0.14 0.14))
		(each (# (part %0 (+ y 0.38) 0.38 0.09 0.2 0.09 +mat_pipe)) '(-0.2 0.2))
		;six legs, a thigh out from the hull, a shin down and a foot
		(each (lambda ((side along off))
				(defq lift (if alive (* 0.14 (max 0.0 (sin (+ phase off)))) 0.0)
					swing (if alive (* 0.08 (cos (+ phase off))) 0.0) out (* side (if alive 0.62 0.8)))
				(part (* side 0.48) (+ y 0.08) (+ along swing) 0.4 0.08 0.1 +mat_gunmetal)
				(part out (+ (* 0.5 (+ y 0.1)) lift (* -0.5 sink)) (+ along (* 1.4 swing))
					0.08 (max 0.1 (+ (- y sink) 0.05)) 0.08 +mat_black_steel)
				(part out (+ 0.03 lift) (+ along (* 1.4 swing)) 0.14 0.06 0.16 +mat_rubber))
			'((-1.0 -0.32 0.0) (1.0 -0.32 3.14) (-1.0 0.02 3.14) (1.0 0.02 0.0) (-1.0 0.34 0.0) (1.0 0.34 3.14)))))

(defun skitter-draw (m)
	(dbls (defq phase (* 11.0 (get :stride m))
			y (if alive (+ 0.3 (* 0.025 (sin (* 2.0 phase)))) (max 0.08 (- 0.3 (* 2.0 dead)))))
		(part 0.0 y 0.0 0.42 0.16 0.52 (shell +mat_yellow_paint))
		(part 0.0 (+ y 0.1) 0.06 0.3 0.06 0.34 +mat_black_steel)
		(part 0.0 (+ y 0.02) -0.27 0.2 0.1 0.1 +mat_gunmetal)
		(part 0.0 (+ y 0.03) -0.325 0.1 0.05 0.02 (lit +mat_orange_light)
			(if alive (+ 4.0 (* 2.0 (sin (* time 14.0))) glow) 0.0))
		(each (lambda ((side along off))
				(defq lift (if alive (* 0.08 (max 0.0 (sin (+ phase off)))) 0.0))
				(part (* side 0.3) (+ (* 0.5 y) lift) along 0.22 0.05 0.05 +mat_black_steel)
				(part (* side 0.4) (* 0.5 (+ lift y -0.03)) along 0.04 (max 0.05 (- y 0.05)) 0.04 +mat_gunmetal))
			'((-1.0 -0.16 0.0) (1.0 -0.16 3.14) (-1.0 0.18 3.14) (1.0 0.18 0.0)))))

(defun warden-draw (m)
	(dbls (defq sink (if alive 0.0 (min 0.5 (* 1.2 dead))) y (- 0.95 sink) venting (eql mode :vent) rearing (eql mode :windup)
			;its shield up as it rears to slam, and down as it vents
			rear (if rearing (* 0.25 (min 1.0 (- 1.0 (/ (max 0.0 (get :mode_time m)) 0.75)))) 0.0)
			lower (if venting 0.62 0.0) flare (sin (* time 40.0)))
		(each (lambda (side)
				(part (* side 0.48) (- 0.2 (* 0.5 sink)) 0.0 0.26 0.4 1.2 +mat_rubber)
				(part (* side 0.48) (- 0.32 (* 0.5 sink)) 0.0 0.3 0.12 1.05 +mat_gunmetal)
				(part (* side 0.38) (+ y 0.15 rear (* -0.5 lower)) -0.4 0.08 0.08 0.5 +mat_gunmetal))
			'(-1.0 1.0))
		(part 0.0 y 0.05 0.86 0.9 0.9 (shell +mat_warden_armour))
		(part 0.0 (+ y 0.5) 0.1 0.66 0.14 0.7 +mat_black_steel)
		(part 0.0 (+ y 0.2) -0.46 0.7 0.08 0.02 (shell +mat_hazard))
		(part 0.0 (+ y 0.38) -0.46 0.4 0.06 0.02 (lit +mat_red_light)
			(cond ((not alive) 0.0) (rearing (+ 8.0 (* 4.0 flare))) (2.5)))
		;the core on its back, hotter as it vents
		(part 0.0 (+ y 0.1) 0.52 0.42 0.42 0.14 +mat_black_steel)
		(part 0.0 (+ y 0.1) 0.6 0.3 0.3 0.04 (lit +mat_orange_light)
			(if alive (+ (if venting 7.0 2.4) (* 0.6 (sin (* time 6.0))) glow) 0.0))
		;the turret over the shield, its eye flaring as it rears
		(part 0.0 (+ y 0.72) -0.05 0.4 0.24 0.36 (shell +mat_warden_armour))
		(part 0.0 (+ y 0.74) -0.24 0.3 0.06 0.02 (lit +mat_red_light)
			(cond ((not alive) 0.0) (rearing (+ 9.0 (* 4.0 flare))) (3.0)))
		;venting, a port on its chest is open, and the core can be hit
		(if venting (part 0.0 (+ y 0.05) -0.47 0.34 0.3 0.02 +mat_orange_light (+ 6.0 (* 2.0 (sin (* time 12.0))))))
		;the shield, five plates round an arc
		(when alive
			(each (lambda (turn)
					(defq ox (* 0.95 (sin turn)) oz (* -0.95 (cos turn)) up (+ 0.82 (- rear lower)))
					(part ox up (+ oz 0.25) 0.38 1.2 0.08 +mat_steel glow turn)
					(part ox (+ up 0.62) (+ oz 0.27) 0.4 0.06 0.1 +mat_hazard 0.0 turn)
					(part (+ ox (* 0.2 (cos turn))) up (+ oz 0.25 (* 0.2 (sin turn))) 0.04 1.2 0.11 +mat_gunmetal 0.0 turn))
				'(-0.64 -0.32 0.0 0.32 0.64)))))

(defun eel-draw (g m)
	;tapering balls along the way its head has been, rippling side to side,
	;a fin along its back, lights to follow it by in the murk
	(dbls (defq face_up (water-at g x z) phase (get :phase m) lift (get :lift m)
			head (if alive lift (max 0.05 (- lift (* 0.8 dead)))) along (- face_up 0.14)
			points (cat (list (list x z)) (ifn (get :trail m) '())))
		(times (min 16 (dec (length points)))
			(bind '((ax az &ignore) (bx bz &ignore)) (slice points (!) (+ (!) 2)))
			(defq i (n2d (!)) k (/ i 15.0) dx (- ax bx) dz (- az bz) turn (heading dx dz) long (max 0.08 (sqrt (+ (* dx dx) (* dz dz))))
				sway (if alive (* (+ 0.03 (* 0.12 k)) (sin (- (* 9.0 time) (* 0.8 i) phase))) 0.0)
				px (+ (* 0.5 (+ ax bx)) (* sway (cos turn))) pz (+ (* 0.5 (+ az bz)) (* sway (sin turn)))
				py (+ (* (- 1.0 (min 1.0 (* 3.0 k))) (- head along)) along (* -0.12 k)) r (* 0.16 (- 1.0 (* 0.78 k))))
			(ball px py pz (* 2.0 r) (* 1.7 r) (* 2.4 long) +mat_eel_skin turn glow)
			(if (< 1.0 i 14.0) (ball px (+ py (* 0.72 r)) pz (* 0.45 r) (* 0.9 r) (* 2.0 long) +mat_algae turn))
			(if (and alive (< 0.0 i 14.0) (= 0 (% (!) 3)))
				(each (lambda (side)
						(ball (+ px (* side 0.6 r (cos turn))) (+ py (* 0.35 r)) (+ pz (* side 0.6 r (sin turn))) 0.035 0.035 0.035
							+mat_sea_green turn (+ 2.5 (sin (- (* 3.0 time) i)))))
					'(-1.0 1.0))))
		(bind '(fx fz) (turned yaw 0.0 -0.12))
		(ball (+ x fx) head (+ z fz) 0.3 0.22 0.42 +mat_eel_skin yaw glow)
		(ball (+ x fx) (- head 0.08 (if (eql mode :strike) 0.08 0.0)) (+ z fz) 0.24 0.1 0.36 +mat_dark_red yaw)
		(each (lambda (side)
				(bind '(ex ez) (turned yaw (* side 0.1) -0.24))
				(ball (+ x ex) (+ head 0.06) (+ z ez) 0.06 0.06 0.06 +mat_sea_green yaw
					(if alive (+ 4.0 (* 1.5 (sin (* time 7.0)))) 0.0)))
			'(-1.0 1.0))
		;the wake it leaves as it swims with its back out
		(if (and alive (> head (- face_up 0.3)))
			(times 4
				(defq j (n2d (inc (!))) at (* 2 (inc (!))))
				(when (< at (length points))
					(bind '(tx tz) (elem-get points at))
					(each (lambda (side)
							(box (+ tx (* side 0.12 j (cos yaw))) (+ face_up 0.005) (+ tz (* side 0.12 j (sin yaw)))
								(+ 0.12 (* 0.05 j)) 0.012 0.1 +mat_rain_glow (+ yaw (* side 0.5)) (* 0.35 (- 1.0 (* 0.2 j)))))
						'(-1.0 1.0)))))))

(defun drone-draw (m)
	(dbls (defq lift (get :lift m) y (if alive lift (max 0.15 (- lift (* 4.5 dead dead))))
			tilt (if alive (* 0.15 (sin (+ (* 1.3 time) (get :phase m)))) 0.6))
		(ball x y z 0.5 0.22 0.55 (shell +mat_enamel) yaw glow)
		(ball x (+ y 0.08) z 0.3 0.12 0.3 +mat_gunmetal yaw)
		(bind '(ex ez) (turned yaw 0.0 -0.27))
		(ball (+ x ex) (- y 0.02) (+ z ez) 0.14 0.12 0.1 (lit +mat_red_light) yaw
			(cond ((not alive) 0.0) ((eql mode :windup) (+ 9.0 (* 5.0 (sin (* time 50.0))))) (2.2)))
		(box x (- y 0.13) z 0.12 0.04 0.12 (lit +mat_white_light) yaw (if alive 1.2 0.0))
		;four arms, a rotor turning at the end of each
		(each (lambda ((ax az))
				(bind '(ox oz) (turned yaw ax az))
				(defq up (+ y 0.04 (* tilt (if (> az 0.0) 0.12 -0.12))))
				(box (+ x (* 0.5 ox)) (+ y 0.03) (+ z (* 0.5 oz)) 0.05 0.04 0.3 +mat_black_steel (+ yaw (atan2 ax az)))
				(ball (+ x ox) up (+ z oz) 0.12 0.08 0.12 +mat_gunmetal yaw)
				(if alive (ball (+ x ox) (+ up 0.06) (+ z oz) 0.42 0.012 0.42 +mat_steel (+ (* 40.0 time) (n2d (!))))))
			'((0.38 0.38) (-0.38 0.38) (0.38 -0.38) (-0.38 -0.38)))))

(defun rig-draw (m)
	;an anchored base, a column and a head that turns, three cores of
	;coolant on pods, and the beam it sweeps the hall with
	(dbls (lamp x 4.2 z 11.0 1.7 1.6 1.8)
		(if alive (lamp x 3.0 z 4.0 2.0 0.2 0.15))
		(defq glow (* 0.66 glow))
		(box x 0.2 z 3.0 0.4 3.0 +mat_black_steel)
		(box x 0.42 z 2.8 0.06 2.8 +mat_hazard)
		(each (lambda (turn)
				(bind '(ox oz) (turned turn 0.0 1.6))
				(box (+ x ox) 0.25 (+ z oz) 0.6 0.5 0.6 +mat_gunmetal turn))
			'(0.785 2.356 3.927 5.498))
		(part 0.0 1.4 0.0 2.2 2.0 2.2 (shell +mat_core_panel))
		(part 0.0 2.55 0.0 1.6 0.5 1.6 +mat_black_steel 0.0)
		(part 0.0 2.95 0.0 1.1 0.4 1.1 (shell +mat_core_panel))
		(part 0.0 2.95 -0.56 0.7 0.12 0.04 (lit +mat_red_light) (if alive 4.0 0.0))
		(each (lambda (health)
				(defq turn (+ yaw (elem-get *core_turns* (!))))
				(bind '(ox oz) (turned turn 0.0 -1.1))
				(bind '(cx cy cz) (rig-core-place m (!)))
				(box (+ x ox) 1.45 (+ z oz) 0.7 0.9 0.7 +mat_gunmetal turn)
				(cond
					((> health 0)
						(ball cx cy cz 0.62 0.74 0.42 +mat_orange_light turn (+ 5.0 (* 1.5 (sin (* 5.0 time))) (* 0.5 (n2d (- 6 health)))))
						(lamp cx cy cz 3.5 2.2 1.0 0.25))
					((ball cx cy cz 0.58 0.7 0.38 +mat_wreck turn))))
			(get :cores m))
		(if alive (each (lambda (turn)
				(defq dx (sin turn) dz (neg (cos turn)))
				(box (+ x (* 8.5 dx)) 0.9 (+ z (* 8.5 dz)) 0.06 0.06 14.0 +mat_red_glow turn 6.0)
				(box (+ x (* 1.6 dx)) 0.9 (+ z (* 1.6 dz)) 0.3 0.3 0.3 +mat_red_light turn 6.0))
			(rig-beams m)))))

(defun beam-draw (x y z tx ty tz thick mat glow)
	; (beam-draw x y z tx ty tz thick mat glow)
	;a bar of light from a place to another, sloping as it needs to
	(defq dx (- tx x) dy (- ty y) dz (- tz z) flat (sqrt (+ (* dx dx) (* dz dz))))
	(box (* +double_1/2 (+ x tx)) (* +double_1/2 (+ y ty)) (* +double_1/2 (+ z tz))
		(sqrt (+ (* flat flat) (* dy dy))) thick thick mat (atan2 dz dx) glow (atan2 dy flat)))

(defun sentinel-draw (g m)
	(dbls (defq charging (and alive (get :charging m)) charge (if charging (- 1.0 (/ (max 0.0 (get :attack_time m)) 0.72)) 0.0)
			y (if alive (+ 1.55 (* 0.03 (sin (* time 1.7)))) (max 0.35 (- 1.55 (* 4.0 dead)))))
		(each (lambda (turn)
				(bind '(ox oz) (turned turn 0.0 0.42))
				(box (+ x ox) 0.1 (+ z oz) 0.16 0.2 0.5 +mat_black_steel turn)
				(box (+ x (* 0.5 ox)) 0.3 (+ z (* 0.5 oz)) 0.12 0.4 0.12 +mat_gunmetal turn))
			'(0.0 2.094 4.189))
		(box x 0.5 z 0.42 0.25 0.42 +mat_gunmetal 0.0 glow)
		(if alive (box x 0.95 z 0.16 0.9 0.16 +mat_steel 0.0 glow))
		;the head, that turns to the runner, its lens red as it charges
		(part 0.0 y 0.0 0.62 0.46 0.62 (shell +mat_enamel))
		(part 0.0 (+ y 0.27) 0.06 0.44 0.08 0.44 +mat_black_steel)
		(part 0.0 y 0.33 0.3 0.28 0.1 +mat_gunmetal)
		(part 0.0 (- y 0.04) -0.42 0.11 0.11 0.36 +mat_black_steel)
		(part -0.22 (+ y 0.12) -0.32 0.04 0.04 0.02 +mat_hazard)
		(part 0.0 (+ y 0.09) -0.315 0.36 0.08 0.02 (cond ((not alive) +mat_black_steel) (charging +mat_red_light) (+mat_cyan_glow))
			(if alive (+ (if charging (+ 2.0 (* 8.0 charge)) 1.6) glow) 0.0))
		(when (and alive (not charging))
			(part 0.0 (+ y 0.09) -0.322 0.08 0.06 0.01 +mat_white_light (+ 1.0 (* 2.0 (max 0.0 (sin (* time 3.0)))))))
		(when charging
			;a thin line of light to where it will fire
			(bind '(tx tz) (list (get :charge_x m) (get :charge_z m)))
			(if (> (flat-dist2 x z tx tz) 0.09)
				(beam-draw x (+ y 0.09) z tx (- (eye-height g) 0.25) tz (+ 0.012 (* 0.02 charge)) +mat_red_glow
					(+ 0.6 (* 2.5 charge) (if (> (sin (* time 40.0)) 0.0) (* 1.5 charge) 0.0)))))))

(defun machine-lamp (m kind)
	;the light each throws about it, more as it is about to strike
	(dbls (defq sentinel (eql kind :sentinel))
		(cond
			((find kind '(:skitter :eel :rig)))
			((or (get :charging m) (eql mode :windup)) (lamp x (if sentinel 1.6 0.9) z 4.0 2.6 0.2 0.1))
			(sentinel (lamp x 1.6 z 2.2 0.2 0.8 0.9))
			((lamp x 0.9 z 2.2 1.1 0.1 0.05)))))

(defun machine-draw (g m time)
	; (machine-draw g m time)
	;a machine as it is now, if it is there to be seen, time what its
	;lights and its legs go by
	(defq alive (machine-alive? m) active (machine-active? g m))
	(when (or active (not alive))
		(defq x (get :x m) z (get :z m) yaw (get :yaw m) kind (get :kind m) dead (get :dead_time m)
			mode (if alive (get :mode m)) glow (* (dbl 9) (get :hit_time m)) *threat* (if alive +double_1 +double_0))
		(case kind
			(:crawler (crawler-draw m))
			(:skitter (skitter-draw m))
			(:warden (warden-draw m))
			(:sentinel (sentinel-draw g m))
			(:eel (eel-draw g m))
			(:drone (drone-draw m))
			(:rig (rig-draw m))
			(:t :nil))
		(if active (machine-lamp m kind))))

(defun held (dx dy dz w h d mat &optional light)
	;a box of the weapon, from its middle
	(bind '(ox oz) (turned turn dx dz))
	(box (+ x ox) (+ y dy) (+ z oz) w h d mat turn light))

(defun sidearm-draw ()
	;a steel slide, serrated, over a black frame, its sights lit green
	(dbls (held 0.0 0.0 0.06 0.07 0.06 0.27 +mat_steel)
		(held 0.0 0.031 0.06 0.06 0.004 0.25 +mat_gunmetal)
		(each (lambda (side)
				(each (# (held side 0.0 %0 0.003 0.042 0.007 +mat_black_steel)) '(-0.055 -0.037 -0.019 -0.001))
				(held side 0.012 0.1 0.003 0.022 0.055 +mat_black_steel))
			'(-0.0355 0.0355))
		(held 0.0 -0.04 0.02 0.064 0.035 0.22 +mat_black_steel)
		(held 0.0 -0.058 0.12 0.05 0.014 0.07 +mat_gunmetal)
		(held 0.0 -0.1 -0.04 0.058 0.13 0.075 +mat_rubber)
		(held 0.0 -0.088 0.055 0.03 0.01 0.07 +mat_black_steel)
		(held 0.0 -0.07 0.088 0.03 0.03 0.008 +mat_black_steel)
		(held 0.0 -0.055 0.04 0.012 0.03 0.012 +mat_gunmetal)
		(held 0.0 0.0 0.2 0.03 0.03 0.01 +mat_black_steel)
		(held 0.0 0.038 0.17 0.01 0.016 0.01 +mat_green_light 2.5)
		(each (# (held %0 0.038 -0.05 0.008 0.016 0.01 +mat_green_light 2.5)) '(-0.016 0.016))))

(defun carbine-draw (aim)
	;an olive receiver on a notched rail, a curved magazine, a stock, and a
	;scope with a red dot
	(dbls (held 0.0 0.0 0.02 0.075 0.085 0.3 +mat_olive)
		(held 0.0 0.048 0.05 0.04 0.012 0.34 +mat_gunmetal)
		(times 10 (held 0.0 0.055 (- (* 0.03 (n2d (!))) 0.1) 0.042 0.004 0.008 +mat_black_steel))
		(held 0.0 -0.005 0.27 0.07 0.07 0.22 +mat_black_steel)
		(each (lambda (side) (each (# (held side -0.005 %0 0.003 0.03 0.025 +mat_olive)) '(0.2 0.25 0.3))) '(-0.0355 0.0355))
		(held 0.0 0.0 0.43 0.03 0.03 0.12 +mat_black_steel)
		(held 0.0 0.0 0.495 0.045 0.045 0.03 +mat_gunmetal)
		(held 0.0 -0.1 0.08 0.05 0.12 0.07 +mat_black_steel)
		(held 0.0 -0.17 0.1 0.05 0.06 0.066 +mat_black_steel)
		(held 0.0 -0.105 0.08 0.052 0.012 0.072 +mat_hazard)
		(held 0.0 -0.09 -0.05 0.055 0.11 0.065 +mat_rubber)
		(held 0.0 -0.03 -0.2 0.06 0.09 0.16 +mat_rubber)
		(held 0.0 -0.03 -0.285 0.064 0.1 0.012 +mat_rubber)
		(held 0.0 0.085 0.03 0.05 0.05 0.15 +mat_black_steel)
		(each (# (held 0.0 0.06 %0 0.03 0.02 0.02 +mat_gunmetal)) '(-0.01 0.08))
		(each (# (held 0.0 0.085 %0 0.052 0.052 0.01 +mat_gunmetal)) '(0.106 -0.046))
		(held 0.0 0.085 -0.05 0.042 0.042 0.004 +mat_cyan_glow 0.03)
		(if (> aim 0.6) (held 0.0 0.085 -0.053 0.006 0.006 0.003 +mat_red_light 2.5))
		(held -0.04 0.0 0.18 0.006 0.016 0.08 +mat_orange_light 1.4)))

(defun harpoon-draw (rounds)
	;a body banded in steel over a tank of air with its gauge, and the
	;barbed bolt, when it is loaded
	(dbls (held 0.0 0.0 0.05 0.08 0.085 0.32 +mat_verdigris)
		(each (# (held 0.0 0.0 %0 0.084 0.089 0.018 +mat_steel)) '(-0.06 0.08 0.19))
		(held 0.0 0.0 0.36 0.05 0.05 0.34 +mat_steel)
		(each (# (held 0.0 0.0 %0 0.056 0.056 0.016 +mat_verdigris)) '(0.3 0.42 0.52))
		(held 0.0 -0.065 0.12 0.07 0.07 0.3 +mat_blue_paint)
		(held 0.0 -0.065 0.25 0.074 0.012 0.04 +mat_hazard)
		(held -0.037 -0.065 0.04 0.004 0.04 0.04 +mat_enamel)
		(held -0.039 -0.06 0.04 0.003 0.022 0.004 +mat_red_light 1.2)
		(held 0.0 -0.1 -0.04 0.06 0.13 0.075 +mat_rubber)
		(held 0.0 0.055 0.05 0.03 0.03 0.12 +mat_black_steel)
		(when (> rounds 0)
			(held 0.0 0.0 0.58 0.018 0.018 0.22 +mat_steel)
			(held 0.0 0.0 0.7 0.04 0.04 0.05 +mat_gunmetal)
			(each (# (held %0 0.0 0.675 0.012 0.01 0.035 +mat_steel)) '(-0.022 0.022)))
		(held -0.042 0.02 0.12 0.006 0.016 0.06 +mat_sea_green 1.6)))

(defun scatter-draw (rounds wait)
	;a black receiver, a ribbed barrel over the tube, a red pump that comes
	;back after a shot, and a shell in the carrier for each loaded
	(dbls (held 0.0 0.0 0.04 0.085 0.09 0.3 +mat_black_steel)
		(each (# (held %0 0.005 0.04 0.003 0.06 0.22 +mat_steel)) '(-0.0435 0.0435))
		(held 0.0 0.012 0.04 0.088 0.02 0.25 +mat_gunmetal)
		(held 0.0 0.025 0.36 0.045 0.045 0.36 +mat_black_steel)
		(held 0.0 0.05 0.36 0.012 0.008 0.36 +mat_gunmetal)
		(held 0.0 -0.025 0.32 0.04 0.04 0.3 +mat_steel)
		(defq pump (+ 0.25 (* 0.12 (min 1.0 (* 3.0 wait)))))
		(held 0.0 -0.03 pump 0.075 0.065 0.16 +mat_dark_red)
		(each (# (held 0.0 -0.03 (+ pump %0) 0.078 0.068 0.008 +mat_black_steel)) '(-0.06 -0.02 0.02 0.06))
		(held 0.0 0.025 0.545 0.055 0.055 0.025 +mat_gunmetal)
		(held 0.0 -0.07 -0.12 0.065 0.11 0.2 +mat_rubber)
		(held 0.0 -0.07 -0.225 0.068 0.115 0.012 +mat_black_steel)
		(held 0.0 0.052 0.52 0.01 0.012 0.01 +mat_amber_light 2.0)
		(held 0.0 0.055 -0.06 0.03 0.02 0.02 +mat_black_steel)
		(times rounds
			(defq up (- 0.03 (* 0.024 (n2d (!)))))
			(held -0.047 up 0.0 0.018 0.018 0.05 +mat_red_paint)
			(held -0.047 up -0.028 0.019 0.019 0.008 +mat_yellow_paint))))

(defun weapon-draw (g sway_x sway_y)
	; (weapon-draw g sway_x sway_y)
	;the weapon held and the arm that holds it: up to the eye to aim, down
	;to reload and to run, kicked by a shot, a little behind the turn of
	;the head
	(dbls (defq weapon (get :weapon g) aim (get :aim g) flash (get :flash_time g) reload (get :reload_time g)
			hip (- 1.0 aim) kick (* flash (if (eql weapon :scatter) 1.4 0.55)) fast (get :sprinting g) bob (get :bob g)
			down (+ (if fast 0.08 0.0) (if (> reload 0.0) (* 0.22 (sin (* +double_pi (min 1.0 (/ reload (arm-reload g weapon)))))) 0.0))
			x (+ (* 0.19 hip) (* 0.012 (sin bob) hip) sway_x (if fast 0.05 0.0))
			y (- (+ -0.2 (* (if (eql weapon :sidearm) 0.115 0.10) aim) (* 0.010 (abs (cos bob)) hip)) kick sway_y down)
			z (- 0.55 (* 0.5 kick) (* 0.06 aim))
			;turned a little to the middle, so its side is seen, till it is aimed
			turn (* 0.16 hip))
		(held 0.06 -0.13 -0.2 0.12 0.12 0.34 +mat_rubber)
		(held 0.05 -0.115 -0.04 0.125 0.125 0.04 +mat_blue_paint)
		(held 0.0 -0.07 -0.02 0.085 0.09 0.11 +mat_black_steel)
		(case weapon
			(:sidearm (sidearm-draw))
			(:carbine (carbine-draw aim))
			(:harpoon (harpoon-draw (loaded g)))
			(:t (scatter-draw (loaded g) (get :shot_time g))))
		(when (> flash 0.03)
			(defq muzzle (case weapon (:sidearm 0.2) (:carbine 0.44) (:scatter 0.52) (:t 0.55))
				size (if (eql weapon :scatter) 0.22 0.13))
			(held 0.0 0.0 (+ muzzle 0.06) size (* 0.8 size) (* 1.3 size) +mat_spark_glow 9.0)
			(held 0.0 0.0 (+ muzzle 0.1) (* 0.45 size) (* 1.6 size) (* 0.4 size) +mat_amber_light 7.0))))

;module
(export-symbols '(machine-draw beam-draw weapon-draw))
(env-pop)
