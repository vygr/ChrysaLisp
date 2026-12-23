;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what flies about, from Anthony Green's scene.lisp: the sparks,
; the spray and the bits thrown by what happened in a step, (fx-effects);
; the lights that flash with them; the storm, its lightning, the thunder
; after it and the rain; and what drips, pours, smokes and vents as time
; goes by, (fx-step). It is an env of its own with luck of its own, (roll),
; and nothing of the game is changed by it.
;
; A thing thrown is 16 numbers, an instance of speck_vertex.shader's, that
; works out where it is from when it was thrown, so it is thrown the once:
; those lit by the lamps on :solid, those that are light on :light.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./look.inc")
(import "./dressing.inc")
(import "./hunt.inc")

;numbers of a thing thrown, where in them when it was and how long it
;lasts are, and the most of each kind kept
(defq +speck_size 16 +speck_born 6 +speck_span 7 +speck_most 1000)

;module
(env-push)

;each kind of thing thrown: how hard it falls, its shape, what it is of,
;and is it light
(defq *throws* (dbls (scatter (Fmap 7)
		:spark (list 9.0 2.0 +mat_spark_glow :t) :droplet (list 9.0 0.0 +mat_rain_glow :t)
		:rain (list 0.0 1.0 +mat_rain_glow :t) :drip (list 7.0 1.0 +mat_rain_glow :t)
		:bubble (list -1.2 5.0 +mat_rain_glow :t) :debris (list 11.0 3.0 +mat_ceiling :nil)
		:smoke (list -0.6 4.0 +mat_black_steel :nil)))
	;a machine's health whole, the height its smoke comes from, and that it
	;bursts at, and the paint of its bits
	*wholes* (dbls (scatter (Fmap 7)
		:crawler (list 4 1.3 0.7 +mat_red_paint) :skitter (list 1 0.5 0.3 +mat_yellow_paint)
		:warden (list 8 1.3 0.7 +mat_warden_armour) :sentinel (list 6 2.1 1.5 +mat_enamel)
		:drone (list 2 2.3 2.2 +mat_enamel) :rig (list 18 2.4 0.7 +mat_red_paint)))
	+fx_seed 77 +turn (dbl 6.283))

(defun fx-make ()
	; (fx-make) -> fx
	(def (defq fx (env 23)) :time +double_0 :solid (doubles) :light (doubles) :flashes '() :beams '() :bolts '()
		:storm_time (dbl 6) :flash +double_0 :thunder +double_-1 :drip_time +double_0 :main_flow +double_1 :seed +fx_seed)
	fx)

(defun luck (fx most)
	;a number by luck, 0 to a most
	(* most (roll fx)))

(defun about (fx far)
	;a number by luck, as much under 0 as over
	(* far (- (roll fx) +double_1/2)))

(defun toss (fx kind x y z vx vy vz span size &optional mat)
	; (toss fx kind x y z vx vy vz span size [mat])
	(bind '(fall shape own light) (. *throws* :find kind))
	(bind '(r g b stuff) (elem-get +stuffs (ifn mat own)))
	(push (get (if light :light :solid) fx) x y z vx vy vz (get :time fx) span size (luck fx +turn) r g b stuff fall shape))

(defun spray (fx kind count x y z speed up span size &optional mat dx dz)
	; (spray fx kind count x y z speed up span size [mat dx dz])
	;many at once from a place, all round and up, along a way if given
	(setd dx +double_0 dz +double_0)
	(dbls (times count
			(defq a (luck fx +turn) s (+ 0.3 (roll fx)))
			(toss fx kind x y z (* speed (+ dx (* s 0.6 (cos a)))) (+ (luck fx up) (* 0.4 s)) (* speed (+ dz (* s 0.6 (sin a))))
				(+ (* span 0.5) (luck fx span)) size mat))))

(defun flash (fx x y z radius r g b span)
	; (flash fx x y z radius r g b span)
	;a light that fades out over a time
	(def fx :flashes (cat (get :flashes fx) (list (list (+ (get :time fx) span) span x y z radius r g b)))))

(defun lamps-flash (fx)
	; (lamps-flash fx)
	;the flashes as they are now, as lamps
	(each (lambda ((until span x y z radius r g b))
			(defq k (/ (- until (get :time fx)) span))
			(lamp x y z radius (* k r) (* k g) (* k b)))
		(get :flashes fx)))

(defun burst (fx x z kind)
	;a machine destroyed. An eel is flesh, a splash of it and no fire
	(dbls (cond
			((eql kind :eel)
				(spray fx :droplet 26 x 0.6 z 2.2 3.5 0.8 0.035)
				(spray fx :debris 6 x 0.6 z 1.5 2.0 1.2 0.06 +mat_eel_skin))
			(:t (bind '(& & y mat) (. *wholes* :find kind))
				(spray fx :spark 28 x y z 5.0 4.5 0.8 0.03)
				(spray fx :debris 14 x y z 4.0 4.5 2.2 0.12 mat)
				(flash fx x y z 8.0 3.2 1.7 0.6 0.4)))))

(defun muzzle (fx g weapon)
	;the light and the sparks of a shot, just ahead of the weapon
	(dbls (defq yaw (get :yaw g) pitch (get :pitch g) s (sin yaw) c (cos yaw) scatter (eql weapon :scatter)
			x (+ (get :x g) (* 0.6 s) (* 0.15 c)) z (+ (get :z g) (* -0.6 c) (* 0.15 s))
			y (+ (eye-height g) (* 0.6 (sin pitch)) -0.12))
		(flash fx x y z (if scatter 8.0 6.0) 3.4 2.2 1.0 0.06)
		(spray fx :spark (if scatter 6 2) x y z 2.5 0.6 0.12 0.02 :nil s (neg c))))

(defun bubbles (fx x y z tx ty tz)
	;a column of them along a round's way through water
	(dbls (defq way (nums-sub (doubles tx ty tz) (doubles x y z)) count (min 40 (max 2 (n2i (* 5.0 (vec-length way))))))
		(times count
			(bind '(bx by bz) (nums-add (doubles x y z) (nums-scale way (/ (+ (n2d (!)) (roll fx)) (n2d count)))))
			(toss fx :bubble bx by bz (about fx 0.2) (+ 0.15 (luck fx 0.3)) (about fx 0.2) (+ 0.8 (roll fx)) (+ 0.012 (luck fx 0.02))))))

(defun fx-hit (fx kind x y z dx dz)
	;a round's end: on a machine, on its weak point, on its armour, or on
	;what is solid
	(dbls (case kind
			(:crit (spray fx :spark 14 x y z 4.0 2.6 0.35 0.025 :nil (neg dx) (neg dz))
				(flash fx x y z 3.5 2.4 1.5 0.4 0.1))
			(:shield (spray fx :spark 9 x y z 3.5 1.8 0.25 0.02 :nil (* -0.8 dx) (* -0.8 dz))
				(flash fx x y z 2.5 0.8 1.2 1.8 0.07))
			(:hit (spray fx :spark 7 x y z 3.0 2.2 0.3 0.02 :nil (neg dx) (neg dz))
				(flash fx x y z 2.5 1.2 0.8 0.35 0.08))
			(:t (spray fx :spark 4 x y z 2.0 1.2 0.25 0.03 :nil (* -0.6 dx) (* -0.6 dz))
				(spray fx :debris 3 x y z 1.2 1.0 0.6 0.035)))))

(defun fx-ground (fx g kind x z)
	;what a thing does on the ground at a place
	(dbls (case kind
			(:beam_cut (spray fx :spark 14 x 0.9 z 3.0 1.5 0.35 0.025) (flash fx x 0.9 z 3.0 3.0 0.3 0.2 0.12))
			(:wave_hit (spray fx :droplet 40 x 1.2 z 3.0 3.0 0.9 0.04))
			(:slam (spray fx :debris 10 x 0.2 z 3.5 2.0 0.9 0.08)
				(spray fx :droplet 20 x 0.15 z 3.0 2.4 0.6 0.03)
				(flash fx x 0.6 z 5.0 2.4 1.2 0.4 0.15))
			((:windup :pounce) (spray fx :spark 4 x 0.2 z 1.2 0.8 0.25 0.02))
			((:skid :stagger) (spray fx :spark 10 x 0.15 z 2.5 1.0 0.35 0.02)
				(spray fx :droplet 6 x 0.15 z 1.2 1.6 0.4 0.025))
			(:emerge (spray fx :droplet 22 x 0.2 z 1.6 3.6 0.8 0.03) (flash fx x 0.5 z 3.0 1.6 0.8 0.2 0.25))
			(:short (spray fx :spark 10 x 0.6 z 2.0 2.5 0.4 0.025) (flash fx x 0.8 z 3.0 1.0 1.6 2.4 0.12))
			(:valve (spray fx :droplet 16 x 1.0 z 1.4 2.4 0.6 0.03))
			(:splash (spray fx :droplet 7 x (max 0.25 (+ (get :flood g) 0.05)) z 1.0 2.2 0.45 0.025))
			(:t :nil))))

(defun fx-effect (fx g kind &rest at)
	;one thing that is to be seen
	(dbls (case kind
			((:hit :crit :shield :impact) (apply (const fx-hit) (cat (list fx kind) at)))
			(:muzzle (muzzle fx g (first at)))
			(:explode (apply (const burst) (cat (list fx) at)))
			(:bubbles (apply (const bubbles) (cat (list fx) at)))
			(:shot_splash (bind '(x y z) at) (spray fx :droplet 9 x (+ y 0.02) z 0.9 2.6 0.45 0.025))
			(:pickup (bind '(x z what) at)
				(spray fx :spark 10 x 0.4 z 1.5 2.5 0.4 0.02)
				(if (eql what :repair) (flash fx x 0.8 z 4.0 0.4 2.2 1.0 0.25) (flash fx x 0.8 z 4.0 2.2 1.4 0.3 0.25)))
			(:bolt (bind '(x y z &ignore) at)
				(def fx :bolts (cat (get :bolts fx) (list (cat (list (+ (get :time fx) 0.12)) at))))
				(flash fx x y z 3.0 3.0 0.4 0.2 0.08))
			(:beam (bind '(x z tx tz &ignore) at)
				(def fx :beams (cat (get :beams fx) (list (list (+ (get :time fx) 0.18) x z tx tz))))
				(flash fx x 1.6 z 6.0 4.0 0.5 0.3 0.15))
			(:surge (at-least fx :flash 1.1) (at-least fx :storm_time 6.0) (def fx :thunder 0.35))
			(:reserve (each (# (if (and (machine-alive? %0) (eql (get :kind %0) :crawler))
					(spray fx :droplet 12 (get :x %0) 0.3 (get :z %0) 1.5 3.0 0.7 0.03))) (get :machines g)))
			(:breaker (flash fx (get :x g) 1.4 (get :z g) 5.0 1.0 2.5 1.8 0.4))
			(:t (if (= (length at) 2) (fx-ground fx g kind (first at) (second at)))))))

(defun fx-effects (fx g)
	; (fx-effects fx g)
	;all that is to be seen of the game's last step
	(each (# (apply (const fx-effect) (cat (list fx g) %0))) (get :effects g)))

(defun fx-trim (fx key)
	;the oldest that are gone let go of, and any there are too many of
	(defq all (get key fx) time (get :time fx) size (length all) at (max 0 (- size (* +speck_most +speck_size))))
	(while (and (< at size) (> time (+ (elem-get all (+ at +speck_born)) (elem-get all (+ at +speck_span)))))
		(setq at (+ at +speck_size)))
	(if (> at 0) (def fx key (slice all at size))))

(defun storm-step (fx dt)
	; (storm-step fx dt) -> :nil | :t
	;lightning now and then, a flicker in it, and :t when its thunder comes
	(dbls (def fx :flash (max 0.0 (- (get :flash fx) (* dt 3.5))) :storm_time (- (get :storm_time fx) dt))
		(if (<= (get :storm_time fx) 0.0)
			(def fx :storm_time (+ 7.0 (luck fx 12.0)) :flash (+ 0.6 (luck fx 0.5)) :thunder (+ 0.4 (luck fx 1.6))))
		(if (and (> (get :flash fx) 0.3) (< (roll fx) (* dt 9.0))) (at-least fx :flash 0.9))
		(defq thunder (get :thunder fx))
		(when (>= thunder 0.0)
			(def fx :thunder (- thunder dt))
			(< thunder dt))))

(defun rain-step (fx g dt dress)
	;rain all about on the open deck, and through the vents, and a drip
	;from the ceiling by a lamp
	(bind '(& & & vents top) dress)
	(dbls (defq s (game-sector g))
		(if (sector-sky? s)
			(times (n2i (+ (* dt 260.0) (roll fx)))
				(toss fx :rain (+ (get :x g) (about fx 16.0)) 6.0 (+ (get :z g) (about fx 16.0)) 1.5 -12.0 0.6 0.55 0.012)))
		(each (lambda ((x z)) (if (< (roll fx) (* dt 22.0))
				(toss fx :rain (+ x (about fx 1.2)) top (+ z (about fx 1.2)) 0.0 -9.0 0.0 0.4 0.012)))
			vents)
		(def fx :drip_time (- (get :drip_time fx) dt))
		(when (<= (get :drip_time fx) 0.0)
			(def fx :drip_time (+ 0.05 (luck fx 0.35)))
			(defq lamps (lamp-points s))
			(bind '(x z) (elem-get lamps (n2i (luck fx (n2d (length lamps))))))
			(setq x (+ x (about fx 3.0)) z (+ z (about fx 3.0)))
			(toss fx :drip x (- (ifn (sector-ceiling s x z) top) 0.2) z 0.0 -1.0 0.0 1.2 0.015))))

(defun main-fall (z flow)
	; (main-fall z flow) -> z
	;where the water of a burst main lands, the further out the harder
	(dbls (+ z 0.05 (* -0.4 flow))))

(defun main-step (fx g dt)
	;a burst main's flow eased to what the breakers leave of it, and the
	;spray where it lands; shut, it only drips
	(when (defq main (sector-piece (game-sector g) :burst_main))
		(bind '(& x z) main)
		(dbls (defq target (burst-flow g) flow (if (< (get :sector_time g) 0.2) target (approach (get :main_flow fx) target (* 0.6 dt)))
				wide (+ 0.3 (* 1.5 flow)) fall (main-fall z flow))
			(def fx :main_flow flow)
			(times (n2i (+ (* dt 120.0 flow) (roll fx)))
				(toss fx :droplet (+ x (about fx wide)) 0.1 fall (about fx 3.0) (+ 1.0 (luck fx (* 2.5 flow))) (about fx 3.0) 0.6 0.04))
			(if (and (< flow 0.05) (< (roll fx) (* dt 4.0)))
				(toss fx :drip x (- +main_height 0.6) (+ z 0.2) 0.0 -1.0 0.0 1.2 0.02)))))

(defun wave-spray (fx g dt)
	;flung off the crest of a wave as it comes
	(when (defq front (get :wave_front g))
		(bind '((& & z0) (& & z1) &ignore) (get :floor (game-sector g)))
		(dbls (times (n2i (* dt 220.0))
				(toss fx :droplet front 1.8 (+ z0 (luck fx (- z1 z0))) (* (get :wave_dir g) (+ 2.0 (luck fx 3.0)))
					(+ 1.5 (luck fx 2.5)) 0.0 0.6 0.04)))))

(defun machine-fumes (fx g m dt)
	;steam off a warden as it vents, smoke and sparks from one badly hurt,
	;and a wreck that goes on sparking
	(bind '(x z health kind) (list (get :x m) (get :z m) (get :health m) (get :kind m)))
	(dbls (cond
			((<= health 0)
				(if (and (< (get :dead_time m) 30.0) (< (roll fx) (* dt 2.5))) (spray fx :spark 3 x 0.5 z 1.5 2.0 0.4 0.025)))
			((eql kind :eel))
			((machine-active? g m)
				(when (and (eql (get :mode m) :vent) (< (roll fx) (* dt 30.0)))
					(bind '(ox oz) (turned (get :yaw m) 0.0 0.6))
					(toss fx :droplet (+ x ox) 1.2 (+ z oz) (about fx 0.6) (+ 1.5 (roll fx)) (about fx 0.6) 0.6 0.05))
				(bind '(whole y &ignore) (. *wholes* :find kind))
				(when (<= (* 2 health) whole)
					(if (< (roll fx) (* dt 9.0))
						(toss fx :smoke (+ x (about fx 0.3)) y (+ z (about fx 0.3)) (about fx 0.3) (+ 0.5 (luck fx 0.4)) (about fx 0.3)
							(+ 0.8 (luck fx 0.6)) (+ 0.07 (luck fx 0.06))))
					(if (< (roll fx) (* dt 3.0)) (spray fx :spark 4 x y z 1.8 2.2 0.35 0.02)))))))

(defun fx-step (fx g dt dress)
	; (fx-step fx g dt dress) -> :nil | :t
	;time on by so much, in a sector as it is dressed. :t if thunder is to
	;be heard
	(def fx :time (+ (get :time fx) dt))
	(defq time (get :time fx))
	(each (# (fx-trim fx %0)) '(:solid :light))
	(each (lambda (key) (def fx key (filter (# (> (first %0) time)) (get key fx)))) '(:flashes :beams :bolts))
	(rain-step fx g dt dress)
	(main-step fx g dt)
	(wave-spray fx g dt)
	(each (# (machine-fumes fx g %0 dt)) (get :machines g))
	(storm-step fx dt))

;module
(export-symbols '(*throws* *wholes* fx-make spray flash lamps-flash fx-effects storm-step main-fall fx-step))
(env-pop)
