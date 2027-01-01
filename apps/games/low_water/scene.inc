;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, a sector as it is now, from Anthony Green's scene.lisp: its
; gate, its controls, its hatches and its water, what salvage lies about,
; the machines, the storm out on the crest, and the lamp that hangs over
; the way forward, (scene-draw); and of all the lamps there are, the ones
; that light it, (lamps-chosen). What does not move is in dressing.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./bodies.inc")
(import "./dressing.inc")
(import "./fx.inc")
(import "./game.inc")

;the lamps scene_lit.shader has, and the breaking wave's height
(defq +scene_lamps 16 +wave_height (dbl 1.9))

;module
(env-push)

(defun way-forward (g)
	; (way-forward g) -> (x z)
	;where the runner is to go now: the next breaker, the gate's control,
	;then a metre out from the hatch
	(defq s (game-sector g) done (get :breakers g) breakers (get :breakers s))
	(cond
		((< done (length breakers)) (elem-get breakers done))
		((not (get :gate_open g)) (get :panel s))
		(:t (bind '(x z nx nz) (sector-hatch s :exit)) (list (+ x nx) (+ z nz)))))

(defun way-lamp (g top)
	;a work lamp over the way forward, its light the first of all lamps: it
	;is the only warm white there is
	(bind '(x z) (way-forward g))
	(dbls (defq s (game-sector g) ceiling (ifn (sector-ceiling s x z) top) y (min 2.95 (- (ifn (sector-ceiling s x z) 9.0) 0.3)))
		(if (sector-sky? s) (box (+ x 0.6) 1.6 z 0.1 3.2 0.1 +mat_black_steel)
			(box x (* 0.5 (+ ceiling y)) z 0.04 (- ceiling y) 0.04 +mat_black_steel))
		(box x y z 0.7 0.12 0.4 +mat_black_steel)
		(box x (- y 0.07) z 0.6 0.04 0.3 +mat_white_light 0.0 3.4)
		(lamp x (- y 0.25) z 10.0 3.4 3.0 2.2)))

(defun console (x z mat glow height base)
	;a control on a post, its face lit
	(dbls (box x (+ base (* 0.5 height)) z 0.5 height 0.42 +mat_gunmetal)
		(box x (+ base height 0.05) z 0.56 0.1 0.48 +mat_black_steel)
		(box x (+ base height 0.12) z 0.42 0.04 0.3 mat 0.0 glow)
		(box x (+ base 0.03) z 0.8 0.06 0.7 +mat_hazard)))

(defun gate-draw (g s time)
	;the gate's leaf, up into the ceiling as it opens, or out under the sky
	;down into the deck; its posts and its beacon
	(bind '(x y z w h d) (box-parts (get :gate s)))
	(dbls (defq open (get :gate_open g) since (get :gate_time g) k (min 1.0 (/ since 1.6)) sinks (sector-sky? s)
			lift (if open (* h k k (- 3.0 (* 2.0 k))) 0.0) leaf (if sinks (- y lift) (+ y lift)) post (if (< d 1.0) 0.18 0.3))
		(if sinks (box x 0.012 z (* w 0.98) 0.02 (* d 0.6) +mat_black_steel))
		(when (< lift (- h 0.05))
			(box x leaf z (* w 0.96) h (* d 0.55) +mat_hazard)
			(each (# (box x (+ leaf %0) z (* w 0.98) 0.14 (* d 0.65) +mat_black_steel)) '(-0.9 0.0 0.9)))
		(each (# (box (+ x (* %0 w)) (* 0.5 h) z post h (+ d 0.12) +mat_black_steel)) '(-0.5 0.5))
		(defq moving (and open (< since 2.5)) on (cond ((not moving) 0.6) ((> (sin (* time 14.0)) 0.0) 1.0) (0.25)))
		(box x (- h 0.25) z 0.22 0.16 (+ d 0.3) (if open +mat_green_light +mat_amber_light) 0.0 (* 3.0 on))
		(if moving (lamp x (- h 0.25) z 6.0 (* 2.2 on) (* 1.3 on) 0.3))))

(defun hatch-draw (x z nx nz open mat glow base)
	;a pressure hatch on a wall, its leaf so far slid aside, 0 to 1, and a
	;lit strip away down the dark behind it
	(dbls (defq turn (if (= nx 0.0) 0.0 (* 0.5 +double_pi)) slide (* 1.6 open)
			at (lambda (along out y w h d mat &optional light)
				(box (+ x (* nx out) (* -1.0 nz along)) (+ base y) (+ z (* nz out) (* nx along)) w h d mat turn light)))
		(at 0.0 0.025 1.15 1.5 2.3 0.03 +mat_black_steel)
		(at 0.0 0.04 0.02 0.12 0.02 0.01 +mat_green_light (* 1.5 open))
		(each (# (at %0 0.08 1.25 0.28 2.5 0.16 +mat_gunmetal)) '(0.89 -0.89))
		(at 0.0 0.08 2.42 2.06 0.24 0.16 +mat_gunmetal)
		(at 0.0 0.1 2.42 1.2 0.08 0.17 +mat_hazard)
		(at 0.0 0.06 0.03 1.7 0.06 0.12 +mat_steel)
		(at 0.0 0.18 2.66 0.3 0.12 0.08 mat glow)
		(when (< open 0.99)
			(at slide 0.05 1.15 1.5 2.3 0.1 +mat_steel)
			(at slide 0.105 1.15 1.275 0.12 0.02 +mat_hazard)
			(at slide 0.105 1.794 0.45 0.32 0.02 +mat_black_steel)
			(at (+ slide 0.48) 0.11 1.104 0.06 0.34 0.04 +mat_gunmetal))))

(defun hatches-draw (g s pulse)
	;the way out, green once it can be used, red while it is held shut, and
	;the way in, sealing behind the runner
	(dbls (bind '(x z nx nz) (sector-hatch s :exit))
		(defq locked (or (finale-locked? g) (> (threats g) 0)) ready (and (get :gate_open g) (not locked))
			mat (cond (ready +mat_green_light) (locked +mat_red_light) (+mat_amber_light)) glow (if ready pulse 1.2)
			base (ground-at g (+ x nx) (+ z nz)) transit (get :transit g))
		(hatch-draw x z nx nz (if transit (min 1.0 (* 2.0 transit)) 0.0) mat glow base)
		(console (+ x (* nx 0.35) (* nz -1.6)) (+ z (* nz 0.35) (* nx 1.6)) mat glow 1.05 base)
		(bind '(r green b) (cond (ready '(0.35 1.8 1.0)) (locked '(2.0 0.15 0.2)) ('(1.6 0.9 0.2))))
		(lamp (+ x (* nx 0.6)) 2.6 (+ z (* nz 0.6)) (if ready 5.5 3.5) r green b)
		(bind '(x z nx nz) (sector-hatch s :start))
		(hatch-draw x z nx nz (if (> (get :sector g) 0) (max 0.0 (- 1.0 (/ (get :sector_time g) 1.4))) 0.0) +mat_red_light 1.2 0.0)))

(defun breakers-draw (g s pulse)
	;each breaker, its lever up and green once it is reset
	(dbls (each (lambda ((x z))
				(defq reset (< (!) (get :breakers g)) next (= (!) (get :breakers g)))
				(box x 0.75 z 0.75 1.5 0.45 +mat_olive)
				(box x 1.55 z 0.85 0.1 0.55 +mat_black_steel)
				(box (- x 0.18) (if reset 1.2 0.72) (- z 0.26) 0.1 0.34 0.1 +mat_yellow_paint)
				(box (+ x 0.18) 1.3 (- z 0.24) 0.12 0.12 0.05 (if reset +mat_green_light +mat_red_light) 0.0 (if next pulse 1.6))
				(if next (lamp x 1.4 z 2.6 1.6 0.3 0.15)))
			(get :breakers s))))

(defun caches-draw (g s time)
	;a battered crate with a strip of teal for each salvage cache not found
	(dbls (each (lambda ((x z))
				(defq y (ground-at g x z))
				(box x (+ y 0.25) z 0.7 0.5 0.5 +mat_olive 0.4)
				(box x (+ y 0.51) z 0.72 0.04 0.52 +mat_black_steel 0.4)
				(box x (+ y 0.3) z 0.71 0.06 0.51 +mat_sea_green 0.4 (+ 1.2 (* 0.6 (sin (* 3.0 time)))))
				(lamp x (+ y 0.8) z 2.0 0.2 0.9 0.7))
			(filter (lambda (&ignore) (not (cache-found? g (!)))) (get :caches s)))))

(defun lock-draw (g s)
	;a lock's gates, up out of the floor while it holds water, and its water
	(dbls (defq shut (lock-shut? g) level (get :lock_level g))
		(each (lambda (door)
				(bind '(x & z &ignore) (box-parts door))
				(box x 0.01 z 2.9 0.02 0.4 +mat_black_steel)
				(each (# (box (+ x %0) 1.6 z 0.3 3.2 0.5 +mat_black_steel)) '(-1.45 1.45))
				(when shut
					(box x 0.7 z 2.7 1.4 0.24 +mat_steel)
					(box x 1.2 z 2.6 0.14 0.26 +mat_hazard)
					(box x 0.35 z 2.6 0.1 0.26 +mat_black_steel))
				(box x 2.9 z 0.4 0.14 0.6 (if shut +mat_red_light +mat_green_light) 0.0 1.6))
			(get :lock_doors s))
		(if (> level 0.004) (each (lambda (lock)
				(bind '(x & z w & d) (box-parts lock))
				(sea x level z w 0.03 d :nil (max 0.04 (min 1.0 (/ level 0.3)))))
			(get :locks s)))))

(defun valve-draw (g s pulse)
	;the lock's valve, a bronze wheel that turns with the water
	(when (get :valve s)
		(bind '(x z) (get :valve s))
		(dbls (defq fill (get :lock_filling g) y (ground-at g x z) turn (* (if fill 2.0 -2.0) (get :lock_level g)))
			(box x (+ y 0.5) z 0.5 1.0 0.5 +mat_blue_paint)
			(box x (+ y 1.05) z 0.9 0.08 0.9 +mat_verdigris turn)
			(box x (+ y 1.05) z 0.12 0.1 0.95 +mat_verdigris turn)
			(box x (+ y 1.05) z 0.95 0.1 0.12 +mat_verdigris turn)
			(box x (+ y 1.2) z 0.2 0.12 0.2 (if fill +mat_sea_green +mat_amber_light) 0.0 pulse)
			(if fill (lamp x (+ y 1.6) z 3.0 0.3 1.6 1.3) (lamp x (+ y 1.6) z 3.0 1.4 0.9 0.25)))))

(defun controls-draw (g s time)
	;the main control, amber till the gate is open, then the pumps', red as
	;they charge; the breakers, the log, and the rest
	(dbls (defq pulse (+ 1.6 (* 0.8 (sin (* time 4.0)))) done (get :gate_open g) charging (> (get :pump_cooldown g) 0.0))
		(bind '(x z) (get :panel s))
		(console x z (cond ((not done) +mat_amber_light) (charging +mat_red_light) (+mat_green_light))
			(if (and done (not charging)) pulse 1.5) 1.0 (ground-at g x z))
		(if done (lamp x 1.4 z 3.2 0.3 1.4 0.9) (lamp x 1.4 z 3.2 1.6 0.9 0.25))
		(breakers-draw g s pulse)
		(caches-draw g s time)
		(when (get :terminal s)
			(bind '(x z) (get :terminal s))
			(box x 0.55 z 0.36 1.1 0.3 +mat_black_steel)
			(box x 1.18 z 0.5 0.34 0.08 +mat_gunmetal)
			(box x 1.18 z 0.42 0.26 0.1 +mat_white_light 0.0 (+ 0.9 (* 0.2 (sin (* time 2.0)))))
			(lamp x 1.4 z 2.4 0.5 0.8 1.0))
		(lock-draw g s)
		(valve-draw g s pulse)
		(hatches-draw g s pulse)))

(defun wheel-draw (g s x z)
	;the lock's sluice wheel, turned by the water, its weight on a chain
	;going down as it rises
	(dbls (defq level (get :lock_level g) angle (* 5.0 level) back (- z 0.75) r +wheel_radius y +wheel_height
			step (/ +double_2pi 24.0) square (* 0.5 +double_pi)
			;a box so far out along a spoke, rolled with it
			rim (lambda (a out w h d mat roll)
				(box (+ x (* out (cos a))) (+ y (* out (sin a))) back w h d mat 0.0 0.0 roll)))
		(times 24
			(defq a (+ angle (* step (n2d (!)))) half (+ a (* 0.5 step)))
			(rim a r (* 1.06 r step) 0.3 0.36 +mat_verdigris (+ a square))
			(rim a (- r 0.3) (* 1.06 (- r 0.3) step) 0.12 0.26 +mat_verdigris (+ a square))
			(rim half (+ r 0.24) 0.2 0.22 0.3 +mat_black_steel (+ half square)))
		(times 6
			(defq a (+ angle (* (n2d (!)) (/ +double_pi 3.0))) long (- r 0.75))
			(rim a (+ 0.45 (* 0.5 long)) long 0.2 0.22 +mat_black_steel a))
		(box x y back 0.9 0.9 0.5 +mat_black_steel 0.0 0.0 angle)
		(box x y (+ back 0.28) 0.5 0.5 0.1 +mat_hazard 0.0 0.0 angle)
		(defq cx (+ x 3.3) top (- (ifn (sector-ceiling s cx back) 7.2) 0.3) wy (- 5.0 (* 2.6 level)) hook (+ wy 0.45))
		(box cx top back 0.5 0.5 0.5 +mat_black_steel)
		(box cx (* 0.5 (+ top hook)) back 0.06 (- top hook) 0.06 +mat_steel)
		(box cx wy back 0.7 0.9 0.6 +mat_olive)
		(box cx wy (+ back 0.31) 0.72 0.2 0.02 +mat_hazard)))

(defun main-draw (fx x z time)
	;the burst main pouring: a sheet of water, white in the middle, streaks
	;running down it, foam where it lands
	(dbls (defq flow (get :main_flow fx))
		(when (> flow 0.01)
			(defq w (+ 0.3 (* 1.5 flow)) thick (+ 0.08 (* 0.18 flow)) top (- +main_height 0.6) half (* 0.5 top)
				fall (main-fall z flow) flicker (+ 0.85 (* 0.15 (sin (* 23.0 time)))))
			(box x half fall w top thick +mat_water)
			(box x half fall (* 0.8 w) top (* 0.5 thick) +mat_rain_glow 0.0 (* 0.22 flow flicker))
			(box x (- top 0.15) (* 0.5 (+ fall z 0.4)) (* 0.6 w) 0.3 (+ 0.3 (* 0.4 flow)) +mat_water)
			(times 18
				(defq i (!) long (+ 0.4 (* 0.6 (hash01 i 3))) run (+ (* time (+ 6.0 (* 3.0 (hash01 i 2)))) (* top (hash01 i 4)))
					y (- top (- run (* top (floor (/ run top))))))
				(box (+ x (* w (- (hash01 i 1) 0.5))) (max (* 0.5 long) y) (+ fall (* thick (- (hash01 i 5) 0.5)))
					0.035 long 0.035 +mat_rain_glow 0.0 (* 0.8 flow)))
			(box x 0.03 fall (+ w 1.4) 0.04 (+ 0.8 (* 1.2 flow)) +mat_rain_glow 0.0 (* 0.3 flow flicker))
			(lamp x 1.8 (- fall 1.0) 6.5 (* 0.35 flow flicker) (* 0.75 flow flicker) (* 0.95 flow flicker)))))

(defun water-draw (g s)
	;the pools, down as they drain, and the surge over all of the floor,
	;clear as a film, murky at the knee
	(dbls (defq top (- (* 0.46 (get :water_level g)) 0.14) flood (get :flood g))
		(if (> top 0.004) (each (lambda (pool)
				(bind '(x & z w & d) (box-parts pool))
				(box x (* 0.5 (- top 0.2)) z w (+ top 0.2) d +mat_water))
			(get :water s)))
		(when (> flood 0.002)
			(bind '(x & z w & d) (box-parts (get :floor s)))
			(sea x flood z (- w 0.1) (min 0.06 (* 0.08 flood)) (- d 0.1) :nil (max 0.04 (min 1.0 (/ flood 0.3)))))))

(defun pickups-draw (g time)
	;ammunition and repair cells, turning and bobbing
	(dbls (each (lambda ((kind x z &ignore))
				(defq y (+ 0.32 (* 0.06 (sin (+ (* 3.0 time) x z)))) turn (* 1.4 time) pulse (+ 2.0 (* 1.2 (sin (* 5.0 time)))))
				(cond
					((eql kind :ammo)
						(box x y z 0.34 0.2 0.22 +mat_olive turn)
						(box x (+ y 0.11) z 0.3 0.03 0.18 +mat_amber_light turn pulse)
						(lamp x 0.6 z 2.2 (* 0.5 pulse) (* 0.3 pulse) (* 0.06 pulse)))
					(:t (box x y z 0.26 0.3 0.26 +mat_enamel turn)
						(box x y z 0.28 0.07 0.1 +mat_green_light turn pulse)
						(box x y z 0.1 0.07 0.28 +mat_green_light turn pulse)
						(lamp x 0.6 z 2.2 (* 0.1 pulse) (* 0.55 pulse) (* 0.25 pulse)))))
			(get :pickups g))))

(defun storm-draw (g fx s time)
	;out on the crest: the sea far below, cloud overhead lit by lightning,
	;pylons away in the murk, and a bolt when it strikes
	(bind '(cx & cz w & d) (box-parts (get :floor s)))
	(dbls (defq bright (get :flash fx))
		(sea cx -3.2 cz 320.0 0.55 320.0 :nil 1.0)
		(times 22
			(defq i (!) a (* 0.2856 (n2d i)) r (+ 26.0 (* 26.0 (hash01 i 3))) y (+ 24.0 (* 6.0 (hash01 i 5)))
				x (+ cx (* r (cos a)) (* 6.0 (sin (+ (* 0.05 time) (n2d i))))) z (+ cz (* r (sin a)))
				glow (+ 0.035 (* bright (+ 0.7 (* 0.8 (hash01 i 11))))))
			(times 4
				(defq j (!) size (+ 14.0 (* 12.0 (hash01 i j 7))))
				(ball (+ x (* 9.0 (- (hash01 i j 1) 0.5))) (+ y (* 2.5 (hash01 i j 2))) (+ z (* 9.0 (- (hash01 i j 3) 0.5)))
					size (* 0.32 size) (* 0.8 size) +mat_lightning (* 6.28 (hash01 i j 4)) glow)))
		(box cx 34.0 cz 600.0 2.0 600.0 +mat_lightning 0.0 (+ 0.025 (* 0.8 bright)))
		(each (lambda (i)
				(box (+ cx (* i 55.0)) 6.0 (- cz 70.0) 6.0 18.0 6.0 +mat_black_steel)
				(box (+ cx (* i 55.0)) 15.4 (- cz 70.0) 1.2 0.6 1.2 +mat_red_light 0.0 1.5))
			'(-3.0 -2.0 -1.0 1.0 2.0 3.0))
		(when (> bright 0.45)
			(defq seed (n2i (get :storm_time fx)) y 30.0
				x (+ cx (* 80.0 (- (hash01 seed 1) 0.5))) z (+ cz -60.0 (* 30.0 (hash01 seed 2))))
			(times 9
				(defq y1 (- y 3.6) x1 (+ x (* 3.0 (- (hash01 seed (!) 3) 0.5))) z1 (+ z (* 3.0 (- (hash01 seed (!) 4) 0.5))))
				(beam-draw x y z x1 y1 z1 0.25 +mat_lightning (* 12.0 bright))
				(setq x x1 y y1 z z1)))
		(if (get :wave_front g) (sea cx -0.04 cz w 0.0 d :t 1.0))))

(defun shots-draw (g fx)
	;the sentinels' beams, and the drones' bolts, a dash of short bars
	(dbls (defq time (get :time fx) y1 (- (eye-height g) 0.25))
		(each (lambda ((until x z tx tz))
				(defq k (/ (- until time) 0.18))
				(beam-draw x 1.64 z tx y1 tz (* 0.09 k) +mat_red_glow (* 14.0 k)))
			(get :beams fx))
		(each (lambda ((until x y z tx ty tz))
				(defq k (/ (- until time) 0.12) from (doubles x y z) way (nums-sub (doubles tx ty tz) from))
				(times 6
					(defq a (/ (n2d (!)) 6.0) p (nums-add from (nums-scale way a)) q (nums-add from (nums-scale way (+ a 0.1167))))
					(bind '((ax ay az) (bx by bz)) (list p q))
					(beam-draw ax ay az bx by bz (* 0.05 k) +mat_red_glow (* 10.0 k))))
			(get :bolts fx))))

(defun vents-draw (fx vents top)
	;the storm's light through the vents
	(dbls (defq bright (get :flash fx))
		(each (lambda ((x z))
				(box x (+ top 0.12) z 1.2 0.05 1.2 +mat_lightning 0.0 (+ 0.08 (* 6.0 bright)))
				(if (> bright 0.1) (lamp x (- top 0.3) z 12.0 (* 3.0 bright) (* 3.4 bright) (* 4.2 bright))))
			vents)))

(defun scene-draw (g fx time dress)
	; (scene-draw g fx time dress)
	;all of a sector that moves or changes, on the lists of look.inc, the
	;way forward's lamp the first, then the flashes, the others after them
	(bind '(& & & vents top) dress)
	(defq s (game-sector g))
	(way-lamp g top)
	(lamps-flash fx)
	(vents-draw fx vents top)
	(dbls (each (lambda (marker)
				(bind '(x & z w & d) (box-parts marker))
				(box x 0.012 z w 0.02 d +mat_amber_light 0.0 (+ 0.9 (* 0.9 (max 0.0 (sin (- (* time 3.0) (* 0.9 z))))))))
			(get :markers s))
		(gate-draw g s time)
		(controls-draw g s time)
		(each (lambda ((kind &rest place))
				(case kind
					(:burst_main (main-draw fx (first place) (second place) time))
					(:sluice_wheel (wheel-draw g s (first place) (second place)))
					(:t :nil)))
			(get :pieces s))
		(water-draw g s)
		(pickups-draw g time)
		(each (# (machine-draw g %0 time)) (get :machines g))
		;an alarm turning in red through a last stand
		(when (find (get :finale g) '(:defend :purge :reserve))
			(bind '(x z) (get :exit s))
			(defq sweep (max 0.0 (sin (* time 5.0))))
			(lamp x 2.6 (+ z 2.0) 9.0 (* 3.0 sweep) (* 0.25 sweep) (* 0.15 sweep)))
		(shots-draw g fx)
		(if (sector-sky? s) (storm-draw g fx s time))))

(defun lamps-near (lamps x z most)
	;those that reach nearest to a place, the nearest first
	(defq order (sort (map (lambda (l) (list (- (+ (abs (- (first l) x)) (abs (- (third l) z))) (elem-get l 3)) l)) lamps)
			(# (cond ((< (first %0) (first %1)) -1) ((> (first %0) (first %1)) 1) (0)))))
	(map! (const second) (list order) 0 (min most (length order))))

(defun lamps-chosen (lamps dress x z)
	; (lamps-chosen lamps dress x z) -> (lamp ...)
	;the ones that light the frame, for an eye at a place: the lamps of the
	;moment, then the three nearest of the sector's soft light, then the
	;nearest of its fixed ones
	(bind '(& fixed keys &ignore) dress)
	(defq all (cat lamps (lamps-near keys x z 3) (lamps-near fixed x z +scene_lamps)))
	(slice all 0 (min +scene_lamps (length all))))

;module
(export-symbols '(way-forward scene-draw lamps-chosen))
(env-pop)
