;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what the machines do, from Anthony Green's game.lisp. Each
; kind has a step of its own, given how far off the runner is: a crawler
; closes in, weaving, crouches and leaps where the runner was; a skitter
; bites and scuttles off; a warden plods in behind its shield, slams, and
; then vents, open; an eel hunts whoever is in its water; a drone circles
; over the deck and fires; a sentinel stands, tracks and charges; and the
; rig in the last room sweeps a beam round it. What each is in the middle
; of is its :mode, till its :mode_time is up.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./machine.inc")
(import "./route.inc")
(import "./water.inc")

;module
(env-push)

;how high off the floor a runner is out of a bite's reach, and a pounce's;
;how fast each goes, metres a second; an eel's body, the places its head
;has been; the rig's beam, how far and over what feet
(defq +bite_most (dbl 0.7) +pounce_most +double_1/2 +crawl (dbl 1.9) +pounce (dbl 8.5) +scuttle (dbl 3.4)
	+scuttle_back (dbl -2.6) +plod (dbl 1.15) +drone_speed +double_3 +trail_gap2 (dbl 0.0196) +trail_most 18
	+beam_far (dbl 15) +beam_up (dbl 0.9) +head_turn +double_4)

(defun closing (g near level)
	; (closing g near level)
	;the fight is at least so near
	(if near (def g :intensity (max (get :intensity g) level))))

(defun warn (g m event)
	; (warn g m event)
	;a machine is about to strike: the one warning there is, from where
	(bind '(x z) (list (get :x m) (get :z m)))
	(def g :warning_x x :warning_z z :events (filter (# (nql (first %0) :warning)) (get :events g)))
	(cue g event x z))

(defun face (m dx dz)
	(def m :yaw (heading dx dz)))

(defun turn-toward (m yaw most)
	; (turn-toward m yaw most)
	;one that is slow to turn, round toward a way by no more than so much
	(def m :yaw (+ (get :yaw m) (max (neg most) (min most (turn-wrap (- yaw (get :yaw m))))))))

(defun mode-set (m mode seconds &optional attack)
	; (mode-set m mode seconds [attack])
	;what it is in the middle of, how long, and how long till it may attack
	(def m :mode mode :mode_time seconds)
	(if attack (def m :attack_time attack)))

(defun effect-at (g m kind)
	(effect g kind (get :x m) (get :z m)))

(defun cue-at (g m kind)
	(cue g kind (get :x m) (get :z m)))

(defun wave-about (g m rate)
	; (wave-about g m rate) -> -1 to 1
	;a sway of its own, so those that close in spread out and flank
	(sin (+ (* rate (get :time g)) (get :phase m))))

(defun walk (g m vx vz &optional sound each_step)
	; (walk g m vx vz [sound each_step])
	;it would go so fast, slower in the surge, its steps heard, one each so
	;many seconds, once it has, (bodies-step)
	(defq drag (wade (get :flood g)))
	(walk-go m (* drag vx) (* drag vz))
	(def m :step_sound sound :step_each each_step :step_speed (flat-dist +double_0 +double_0 vx vz)))

(defun walk-way (g m ux uz speed &optional sound each_step)
	(walk g m (* ux speed) (* uz speed) sound each_step))

(defun bodies-step (g dt)
	; (bodies-step g dt)
	;the runner and the machines moved on, each as it would go, and the
	;steps of those that came any way heard
	(defq going (filter (# (get :go_x %0)) (get :machines g)))
	(walkers-step g dt)
	(each (lambda (m)
			(bind '(went sound) (list (get :went m) (get :step_sound m)))
			(def m :stride (+ (get :stride m) went))
			(when (and sound (> went (dbl 0.001)))
				(def m :step_time (- (get :step_time m) (/ went (get :step_speed m))))
				(when (<= (get :step_time m) +double_0)
					(def m :step_time (get :step_each m))
					(cue-at g m sound))))
		going))

(defun chase (g m dx dz far)
	; (chase g m dx dz far) -> (ux uz)
	;the way to the runner: straight, if there is room between for all of it,
	;else along the way round, asked for again twice a second
	(defq at (doubles (get :x m) +double_0 (get :z m)) to (doubles (get :x g) +double_0 (get :z g)))
	(cond
		((clear-walk? g at to (. *widths* :find (get :kind m))) (list (/ dx far) (/ dz far)))
		(:t (defq nav (get :nav m))
			(unless nav (def m :nav (setq nav (route-make (get :kind m)))))
			(when (or (<= (get :repath m) +double_0) (not (get :path nav)))
				(def m :repath +double_1/2)
				(route-ask nav g at to))
			(bind '(x & z) (nums-sub (route-next nav at) at))
			(defq w (max (dbl 0.01) (flat-dist +double_0 +double_0 x z)))
			(list (/ x w) (/ z w)))))

(defun weave (ux uz side)
	; (weave ux uz side) -> (ux uz)
	;a way with some of the way across it, side of it, still of length 1
	(defq vx (- ux (* side uz)) vz (+ uz (* side ux)) far (max (dbl 0.01) (flat-dist +double_0 +double_0 vx vz)))
	(list (/ vx far) (/ vz far)))

(defun bite (g m amount most)
	; (bite g m amount most)
	;it lunges, and the runner is hurt unless up out of its reach
	(effect-at g m :lunge)
	(if (< (get :feet g) most) (runner-damage g amount (get :x m) (get :z m))))

(defun crawler-leap (g m dt)
	;in the air, along where it locked on: it lands on the runner, or skids
	;and is open for a moment
	(walk g m (* (get :charge_x m) +pounce) (* (get :charge_z m) +pounce))
	(cond
		((and (near? g (get :x m) (get :z m) (dbl 0.75)) (< (get :feet g) +pounce_most))
			(mode-set m :recover (dbl 0.8) +double_2)
			(bite g m 24 +pounce_most))
		((<= (get :mode_time m) +double_0)
			(mode-set m :recover +double_1 (dbl 2.2))
			(effect-at g m :skid))))

(defun crawler-crouch (g m dx dz)
	;tracking, till a moment before it leaps: what it leaps at is where the
	;runner was then, and on past it
	(face m dx dz)
	(if (> (get :mode_time m) +double_1/4) (def m :charge_x (get :x g) :charge_z (get :z g)))
	(when (<= (get :mode_time m) +double_0)
		(defq tx (- (get :charge_x m) (get :x m)) tz (- (get :charge_z m) (get :z m))
			far (max (dbl 0.01) (flat-dist +double_0 +double_0 tx tz)))
		(mode-set m :pounce (dbl 0.42))
		(def m :charge_x (/ tx far) :charge_z (/ tz far))
		(cue-at g m :pounce)
		(effect-at g m :pounce)))

(defun crawler-close (g m dt dx dz far)
	(face m dx dz)
	(cond
		((and (< (dbl 1.7) far (dbl 3.8)) (<= (get :attack_time m) +double_0)
				(clear-line? g (get :x m) (dbl 0.9) (get :z m)))
			(mode-set m :windup (dbl 0.6))
			(warn g m :warning)
			(effect-at g m :windup))
		((> far (dbl 0.95))
			(when (<= (get :attack_time m) (dbl 0.6))
				(bind '(ux uz) (chase g m dx dz far))
				(bind '(ux uz) (weave ux uz (if (> far +double_2) (* (dbl 0.7) (wave-about g m (dbl 1.3))) +double_0)))
				(walk-way g m ux uz +crawl :crawler_step (dbl 0.33))))
		((<= (get :attack_time m) +double_0)
			(def m :attack_time (dbl 0.85))
			(bite g m 20 +bite_most))))

(defun crawler-step (g m dt dx dz far)
	(closing g (< far (dbl 4.4)) 2)
	(when (and (< far (dbl 8)) (<= (get :warning_time m) +double_0) (not (event? g :sentinel_warning)))
		(warn g m :warning)
		(def m :warning_time (dbl 6)))
	(if (< far (dbl 9)) (def m :alert :t))
	(when (get :alert m)
		(def m :mode_time (- (get :mode_time m) dt))
		(case (get :mode m)
			(:windup (crawler-crouch g m dx dz))
			(:pounce (crawler-leap g m dt))
			(:recover (if (<= (get :mode_time m) +double_0) (def m :mode :nil)))
			(:t (crawler-close g m dt dx dz far)))))

(defun skitter-step (g m dt dx dz far)
	(closing g (< far (dbl 4.4)) 2)
	(if (< far (dbl 10)) (def m :alert :t))
	(when (get :alert m)
		(def m :mode_time (- (get :mode_time m) dt))
		(face m dx dz)
		(bind '(ux uz) (chase g m dx dz far))
		(cond
			((eql (get :mode m) :recover)
				;hit and run, back out after a bite
				(walk-way g m ux uz +scuttle_back :skitter_step (dbl 0.4))
				(if (<= (get :mode_time m) +double_0) (def m :mode :nil)))
			((> far (dbl 0.7))
				(when (<= (get :attack_time m) (dbl 0.4))
					(bind '(ux uz) (weave ux uz (if (> far (dbl 1.6)) (* (dbl 1.6) (wave-about g m +double_5)) +double_0)))
					(walk-way g m ux uz +scuttle :skitter_step (dbl 0.4))))
			((<= (get :attack_time m) +double_0)
				(mode-set m :recover (dbl 0.45) (dbl 1.1))
				(bite g m 9 +bite_most)))))

(defun warden-step (g m dt dx dz far)
	(closing g (< far (dbl 4.4)) 2)
	(if (< far (dbl 12)) (def m :alert :t))
	(when (get :alert m)
		(def m :mode_time (- (get :mode_time m) dt))
		(defq done (<= (get :mode_time m) +double_0) yaw (heading dx dz))
		(case (get :mode m)
			(:windup (turn-toward m yaw (* (dbl 0.6) dt))
				(when done
					;the slam, all that is close is struck
					(mode-set m :vent (dbl 1.4) (dbl 2.6))
					(at-least g :shake (dbl 0.3))
					(cue-at g m :slam)
					(effect-at g m :slam)
					(and (< far (dbl 2.6)) (< (get :feet g) +bite_most)
						(runner-damage g 28 (get :x m) (get :z m)))))
			;venting its heat, its shield down
			((:vent :recover) (if done (def m :mode :nil)))
			(:t (turn-toward m yaw (* (dbl 0.8) dt))
				(cond
					((and (< far (dbl 2.3)) (<= (get :attack_time m) +double_0))
						(mode-set m :windup (dbl 0.75))
						(warn g m :warning)
						(effect-at g m :windup))
					((> far (dbl 1.4))
						(bind '(ux uz) (chase g m dx dz far))
						(walk-way g m ux uz +plod :crawler_step +double_1/2)))))))

(defun eel-swim (g m ux uz speed dt)
	;on along a way, but never out of deep water, its body where its head
	;has been
	(if (> (water-at g (+ (get :x m) (* ux speed dt)) (+ (get :z m) (* uz speed dt))) +eel_depth)
		(walk-way g m ux uz speed))
	(bind '(x z trail) (list (get :x m) (get :z m) (ifn (get :trail m) '())))
	(if (or (empty? trail) (> (flat-dist2 x z (first (first trail)) (second (first trail))) +trail_gap2))
		(def m :trail (slice (cat (list (list x z)) trail) 0 (min +trail_most (inc (length trail)))))))

(defun eel-lift (m up most)
	(def m :lift (approach (get :lift m) up most)))

(defun eel-step (g m dt dx dz far)
	(defq face_up (water-at g (get :x m) (get :z m)) swimmer (> (water-depth g) +double_1/4) ux (/ dx far) uz (/ dz far))
	(and swimmer (< far (dbl 10)) (def m :alert :t))
	(def m :mode_time (- (get :mode_time m) dt))
	(closing g (< far +double_4) 2)
	(defq done (<= (get :mode_time m) +double_0) hunting (and swimmer (get :alert m)))
	(case (get :mode m)
		(:strike ;reared up out of the water to bite
			(eel-lift m (+ face_up +double_1/2) (* dt +double_4))
			(when done
				(and swimmer (< far (dbl 1.8)) (bite g m 14 (dbl 100)))
				(mode-set m :dive (dbl 1.3) (dbl 2.6))))
		(:dive ;under and away before it circles in again
			(eel-lift m (- face_up (dbl 0.35)) (* dt (dbl 2.5)))
			(face m (neg ux) (neg uz))
			(eel-swim g m (neg ux) (neg uz) (dbl 2.2) dt)
			(if done (def m :mode :nil)))
		(:t (eel-lift m (- face_up (dbl 0.12)) (* dt (dbl 1.5)))
			(cond
				((and hunting (< far (dbl 1.5)) (<= (get :attack_time m) +double_0))
					(mode-set m :strike (dbl 0.4))
					(face m dx dz)
					(cue-at g m :eel_strike)
					(effect-at g m :emerge))
				(hunting
					(bind '(cx cz) (chase g m dx dz far))
					(bind '(vx vz) (weave cx cz (* (dbl 0.6) (wave-about g m +double_4))))
					(face m vx vz)
					(eel-swim g m vx vz (dbl 2.7) dt))
				(:t ;a slow round of its water
					(defq a (+ (* (dbl 0.7) (get :time g)) (get :phase m)))
					(face m (cos a) (sin a))
					(eel-swim g m (cos a) (sin a) +double_1 dt))))))

(defun drone-circle (g m ux uz far)
	;round the runner some 6 m off, in and out, over what is low
	(defq radial (if (> far (+ (dbl 6) (wave-about g m (dbl 0.7)))) +double_1 (dbl -0.8))
		side (if (> (wave-about g m (dbl 0.4)) +double_0) +double_1 +double_-1)
		vx (- (* radial ux) (* side uz)) vz (+ (* radial uz) (* side ux))
		by (/ +drone_speed (max (dbl 0.01) (flat-dist +double_0 +double_0 vx vz))))
	(walk-go m (* vx by) (* vz by)))

(defun drone-step (g m dt dx dz far)
	(if (< far (dbl 14)) (def m :alert :t))
	(when (get :alert m)
		(closing g (< far (dbl 6)) 2)
		(def m :mode_time (- (get :mode_time m) dt))
		(bind '(x z) (list (get :x m) (get :z m)))
		;it hovers, lower where the ceiling is
		(defq hover (min (+ (dbl 2.4) (* +double_1/4 (wave-about g m (dbl 2.1))))
				(- (ifn (sector-ceiling (game-sector g) x z) (dbl 9)) +double_1/2))
			seen (clear-line? g x (get :lift m) z))
		(def m :lift (approach (get :lift m) hover (* dt (dbl 1.5))))
		(face m dx dz)
		(cond
			((eql (get :mode m) :windup)
				(when (<= (get :mode_time m) +double_0)
					(def m :mode :nil :attack_time (dbl 2.5))
					(cue-at g m :drone_fire)
					(effect g :bolt x (get :lift m) z (get :x g) (- (eye-height g) (dbl 0.2)) (get :z g))
					(if seen (runner-damage g 6 x z))))
			(:t (drone-circle g m (/ dx far) (/ dz far) far)
				(when (and seen (< far (dbl 10)) (<= (get :attack_time m) +double_0))
					(mode-set m :windup (dbl 0.65))
					(def m :charge_x (get :x g) :charge_z (get :z g))
					(warn g m :sentinel_warning))))))

(defun rig-phase (m)
	; (rig-phase m) -> 0 to 3
	;how many of its cores are gone
	(length (filter (# (= %0 0)) (get :cores m))))

(defun rig-beams (m)
	; (rig-beams m) -> (angle ...)
	;its beam, and one the other way once two cores are gone
	(if (>= (rig-phase m) 2) (list (get :angle m) (+ (get :angle m) +double_pi)) (list (get :angle m))))

(defun beam-open? (g m dx dz far)
	;is there nothing solid between, looked for from the runner's end, but
	;the rig's own body
	(bind '(x z) (list (get :x m) (get :z m)))
	(defq hit (line-meets g (doubles (get :x g) +beam_up (get :z g)) (doubles (/ dx (neg far)) +double_0 (/ dz (neg far))) far))
	(or (not hit) (box-over? x z +double_0 (first hit))))

(defun rig-cut (g m was by dx dz far)
	;a beam that came round past the runner cuts, one who has not jumped it
	;and is not up on a walkway
	(defq from (turn-wrap (- was (heading dx dz))) to (turn-wrap (+ from by)))
	(when (and (<= from +double_0 to) (< (- to from) +double_1) (< far +beam_far) (< (get :feet g) +double_1/2)
			(beam-open? g m dx dz far))
		(runner-damage g 18 (get :x m) (get :z m))
		(effect g :beam_cut (get :x g) (get :z g))
		(cue g :beam_cut (get :x g) (get :z g))))

(defun rig-launch (g m)
	;a skitter from one of its bays
	(defq a (+ (get :yaw m) (* +double_2pi (roll g))) x (+ (get :x m) (* (dbl 2.3) (sin a))) z (- (get :z m) (* (dbl 2.3) (cos a))))
	(def g :machines (cat (get :machines g) (list (machine-make :skitter x z :health 1 :alert :t :emerged :t
		:phase (* (dbl 6) (roll g))))))
	(cue g :emerge x z)
	(effect g :emerge x z))

(defun rig-step (g m dt dx dz far)
	(def g :intensity 2)
	(turn-toward m (heading dx dz) (* (dbl 0.35) dt))
	(defq phase (rig-phase m) by (* dt (+ (dbl 0.75) (* (dbl 0.2) (n2d phase)))))
	(each (# (rig-cut g m %0 by dx dz far)) (rig-beams m))
	(def m :angle (+ (get :angle m) by))
	(when (and (> phase 0) (<= (get :attack_time m) +double_0))
		(def m :attack_time (if (>= phase 2) (dbl 7) (dbl 10)))
		(rig-launch g m)))

(defun sentinel-sees? (g m far)
	;within its range, and not from behind the first sector's shut gate
	(and (< far (dbl 12.5)) (or (> (get :sector g) 0) (> (get :mission g) 0) (< (get :z g) (dbl -5)))
		(clear-line? g (get :x m) (dbl 1.45) (get :z m))))

(defun sentinel-turn (g m seen dt dx dz)
	;its head: to where it aims while it charges, to the runner while it
	;sees them, else sweeping slowly about where it saw them last
	(cond
		((get :charging m)
			(turn-toward m (heading (- (get :charge_x m) (get :x m)) (- (get :charge_z m) (get :z m))) (* +head_turn dt)))
		(seen (turn-toward m (heading dx dz) (* +head_turn dt)))
		(:t (unless (get :watch m) (def m :watch (get :yaw m)))
			(turn-toward m (+ (get :watch m) (* (dbl 0.6) (wave-about g m +double_1/2))) (* (dbl 1.2) dt)))))

(defun sentinel-fire (g m seen)
	;where it aimed, which a step aside since is out of
	(def m :charging :nil :attack_time (dbl 1.15))
	(cue-at g m :sentinel_fire)
	(effect g :beam (get :x m) (get :z m) (get :charge_x m) (get :charge_z m) seen)
	(and seen (near? g (get :charge_x m) (get :charge_z m) (dbl 0.6))
		(runner-damage g 14 (get :x m) (get :z m))))

(defun sentinel-step (g m dt dx dz far)
	(defq seen (sentinel-sees? g m far))
	(when seen
		(def m :watch (heading dx dz))
		;it tracks till just before it fires
		(if (or (not (get :charging m)) (> (get :attack_time m) (dbl 0.22)))
			(def m :charge_x (get :x g) :charge_z (get :z g))))
	(sentinel-turn g m seen dt dx dz)
	(closing g (or seen (get :charging m)) 2)
	(when (<= (get :attack_time m) +double_0)
		(cond
			((get :charging m) (sentinel-fire g m seen))
			((and seen (< (abs (turn-wrap (- (heading dx dz) (get :yaw m)))) (dbl 0.3)))
				(def m :charging :t :attack_time (dbl 0.72))
				(warn g m :sentinel_warning)))))

(defq *machine_steps* (scatter (Fmap 7) :crawler (const crawler-step) :skitter (const skitter-step)
	:warden (const warden-step) :eel (const eel-step) :drone (const drone-step) :rig (const rig-step)
	:sentinel (const sentinel-step)))

(defun machine-step (g m dt)
	; (machine-step g m dt)
	;one machine that is awake, through a step
	(unless (get :emerged m)
		(def m :emerged :t)
		(when (> (get :delay m) +double_0)
			(def m :attack_time (dbl 0.6))
			(cue-at g m :emerge)
			(effect-at g m :emerge)))
	(each (# (def m %0 (- (get %0 m) dt))) '(:attack_time :warning_time :repath))
	(defq dx (- (get :x g) (get :x m)) dz (- (get :z g) (get :z m)) far (max (dbl 0.01) (flat-dist +double_0 +double_0 dx dz)))
	(closing g (< far (dbl 8)) 1)
	((. *machine_steps* :find (get :kind m)) g m dt dx dz far))

(defun machines-step (g dt)
	; (machines-step g dt)
	;all of them. They wake when the gate opens, but the eels, who are
	;always in their water; and the last one or two come looking
	(def g :intensity 0)
	(each (lambda (m)
			(count-down m dt :hit_time)
			(unless (machine-alive? m) (def m :dead_time (+ (get :dead_time m) dt))))
		(get :machines g))
	(and (get :gate_open g) (<= (threats g) 2)
		(each (# (if (machine-active? g %0) (def %0 :alert :t))) (get :machines g)))
	(each (lambda (m)
			(and (eql (get :status g) :playing) (machine-active? g m)
					(or (get :gate_open g) (eql (get :kind m) :eel))
				(machine-step g m dt)))
		(get :machines g)))

;module
(export-symbols '(*machine_steps* turn-toward rig-phase rig-beams machine-step machines-step bodies-step))
(env-pop)
