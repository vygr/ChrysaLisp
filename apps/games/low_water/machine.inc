;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, a machine as something to hit, from Anthony Green's
; game.lisp: how big each kind is, when it is there to be hit at all,
; where its weak point is and what its armour turns; what a hit does to
; it, and what it leaves when it is destroyed. And what a hit does to the
; runner.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./room.inc")

;water an eel swims in, how far out the rig's cores are and how high
(defq +eel_depth (dbl 0.45) +rig_core_out (dbl 1.62) +rig_core_up (dbl 1.45))

;module
(env-push)

;how wide and how high each is; the rig's three cores, round from the way
;it faces; how near one a round has to be; and a crawler's sensor, how far
;in front, how high, and how near
(defq *sizes* (scatter (Fmap 7)
		:crawler (list (dbl 0.85) (dbl 1.25)) :skitter (list (dbl 0.6) (dbl 0.56))
		:warden (list (dbl 1.1) (dbl 1.9)) :sentinel (list (dbl 0.7) +double_2)
		:eel (list (dbl 0.55) (dbl 0.4)) :drone (list (dbl 0.75) +double_1/2) :rig (list (dbl 3.6) (dbl 2.9)))
	*core_turns* (doubles (dbl -1.05) (dbl 1.05) +double_pi)
	+core_near2 (dbl 0.3844) +sensor_out (dbl 0.55) +sensor_up (dbl 0.86) +sensor_near2 (dbl 0.1764)
	;the runner's plating
	+plating (dbl 0.85))

(defun machine-height (m)
	; (machine-height m) -> metres
	(second (. *sizes* :find (get :kind m))))

(defun machine-box (m)
	; (machine-box m) -> box
	;what a round has to meet: an eel and a drone where they swim and fly,
	;the rest standing on the floor
	(bind '(width height) (. *sizes* :find (get :kind m)))
	(box-make (get :x m) (if (find (get :kind m) '(:eel :drone)) (get :lift m) (* +double_1/2 height)) (get :z m)
		width height width +mat_red_paint))

(defun machine-active? (g m)
	; (machine-active? g m) -> :nil | :t
	;alive, and not lying in wait still. An eel only where the water is deep
	;enough to hide it
	(and (machine-alive? m)
		(if (eql (get :kind m) :eel)
			(> (water-at g (get :x m) (get :z m)) +eel_depth)
			(or (= (defq delay (get :delay m)) +double_0)
				(and (get :gate_open g) (>= (get :gate_time g) delay))))))

(defun threats (g)
	; (threats g) -> num
	;how many machines hold the sector's hatch. An eel never does, draining
	;its water is escape enough
	(length (filter (# (and (machine-alive? %0) (nql (get :kind %0) :eel))) (get :machines g))))

(defun front? (m x z)
	; (front? m x z) -> :nil | :t
	;is a place on the shielded side of a warden
	(defq yaw (get :yaw m))
	(> (- (* (- x (get :x m)) (sin yaw)) (* (- z (get :z m)) (cos yaw))) +double_1/4))

(defun rig-core-place (m core)
	; (rig-core-place m core) -> (x y z)
	(defq a (+ (get :yaw m) (elem-get *core_turns* core)))
	(list (+ (get :x m) (* +rig_core_out (sin a))) +rig_core_up (- (get :z m) (* +rig_core_out (cos a)))))

(defun core-at (m x y z)
	; (core-at m x y z) -> :nil | core
	;the living core of the rig a round came to
	(some (lambda (health)
			(when (> health 0)
				(bind '(cx cy cz) (rig-core-place m (!)))
				(if (< (+ (flat-dist2 x z cx cz) (* (- y cy) (- y cy))) +core_near2) (!))))
		(get :cores m)))

(defun turned? (m x y z)
	; (turned? m x y z) -> :nil | :t
	;does its armour turn a round that comes to it there: a warden's
	;shield, unless it is venting, and all of the rig but a living core,
	;which is noted as the one struck
	(case (get :kind m)
		(:warden (and (nql (get :mode m) :vent) (front? m x z)))
		(:rig (def m :struck (defq core (core-at m x y z)))
			(not core))
		(:t :nil)))

(defun weak-point? (m x y z)
	; (weak-point? m x y z) -> :nil | :t
	;does a round there count double: a sentinel's optic head, a crawler's
	;sensor, in front of it, and the core in a warden's back, open from the
	;front only while it vents
	(case (get :kind m)
		(:sentinel (> y (dbl 1.3)))
		(:warden (or (eql (get :mode m) :vent) (not (front? m x z))))
		(:crawler
			(defq yaw (get :yaw m) up (- y +sensor_up))
			(< (+ (flat-dist2 x z (+ (get :x m) (* +sensor_out (sin yaw))) (- (get :z m) (* +sensor_out (cos yaw))))
				(* up up)) +sensor_near2))
		(:t :nil)))

(defun salvage-of (kind luck)
	; (salvage-of kind luck) -> :nil | :repair | :ammo
	;what a machine sheds, by luck, 0 to 1
	(case kind
		((:sentinel :warden) (if (< luck +double_1/2) :repair :ammo))
		(:crawler (if (< luck (dbl 0.3)) :repair :ammo))
		(:skitter (cond ((< luck +double_1/4) :repair) ((< luck (dbl 0.6)) :ammo)))
		(:eel (if (< luck (dbl 0.4)) :repair))
		(:drone (if (< luck (dbl 0.4)) :ammo))
		(:t :nil)))

(defun machine-destroy (g m)
	; (machine-destroy g m)
	(bind '(kind x z) (list (get :kind m) (get :x m) (get :z m)))
	(def m :health 0 :dead_time +double_0 :charging :nil :mode :nil)
	(at-least g :shake (if (eql kind :skitter) (dbl 0.15) (dbl 0.35)))
	(def g :kill_time (dbl 0.4))
	(emit g :machine_death x z)
	(effect g :explode x z kind)
	(if (defq left (salvage-of kind (roll g)))
		(def g :pickups (cat (get :pickups g) (list (list left x z))))))

(defun rig-damage (g m amount)
	; (rig-damage g m amount)
	;a round into the core it struck. One that gives out bursts, and the
	;last takes the rig with it
	(when (and (defq core (get :struck m)) (> (defq had (elem-get (get :cores m) core)) 0))
		(defq cores (cat (get :cores m)) left (max 0 (- had amount)))
		(elem-set cores core left)
		(def m :cores cores :health (reduce (const +) cores) :hit_time (dbl 0.1))
		(def g :hit_time (dbl 0.12))
		(emit g :hit (get :x m) (get :z m))
		(when (= left 0)
			(bind '(x & z) (rig-core-place m core))
			(effect g :explode x z :sentinel)
			(emit g :core_burst x z)
			(at-least g :shake +double_1/2))
		(unless (machine-alive? m)
			(machine-destroy g m)
			(emit g :rig_down))))

(defun machine-stagger (g m mode mode_time attack_time)
	; (machine-stagger g m mode mode_time attack_time)
	;a hit on its weak point breaks what it was in the middle of
	(def m :mode mode :mode_time mode_time :attack_time attack_time)
	(effect g :stagger (get :x m) (get :z m)))

(defun machine-damage (g m amount &optional crit)
	; (machine-damage g m amount [crit])
	;so much off a machine, crit if its weak point was hit
	(cond
		((not (machine-alive? m)))
		((eql (get :kind m) :rig) (rig-damage g m amount))
		(:t (bind '(kind mode x z) (list (get :kind m) (get :mode m) (get :x m) (get :z m)))
			(def m :health (max 0 (- (get :health m) amount)) :hit_time (dbl 0.1) :alert :t)
			(def g :hit_time (dbl 0.12))
			(emit g :hit x z)
			(when crit
				(def g :crit_time (dbl 0.2) :crits (inc (get :crits g)))
				(emit g :crit x z))
			(cond
				((not (machine-alive? m)) (machine-destroy g m))
				;reared up to slam, it is staggered into a vent
				((and crit (eql kind :warden) (eql mode :windup))
					(machine-stagger g m :vent (dbl 1.4) (dbl 2.6)))
				;a pounce is broken
				((and crit (eql kind :crawler) (find mode '(:windup :pounce)))
					(machine-stagger g m :recover (dbl 0.9) (dbl 1.6)))
				((find kind '(:crawler :skitter)) (at-least m :attack_time +double_1/4))))))

(defun lost (g &optional cause)
	; (lost g [cause])
	;the runner is down
	(def g :status :lost :intensity 0 :loss_cause cause)
	(emit g :defeat))

(defun runner-damage (g amount x z)
	; (runner-damage g amount x z)
	;a hit on the runner from a place, more of one the harder the game
	(setq amount (max 1 (n2i (+ (* (n2d amount) (difficulty-of g +difficulty_damage)
		(if (upgraded? g :plating) +plating +double_1)) +double_1/2))))
	(def g :health (- (get :health g) amount) :damage_time +double_1 :calm_time +double_0 :damage_x x :damage_z z)
	(at-least g :shake (* (dbl 0.02) (n2d amount)))
	(emit g :damage)
	(if (<= (get :health g) 0) (lost g)))

;module
(export-symbols '(*sizes* *core_turns* machine-height machine-box machine-active? threats front? rig-core-place turned?
	weak-point? salvage-of machine-destroy machine-damage lost runner-damage))
(env-pop)
