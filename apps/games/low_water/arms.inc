;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the runner's arms, from Anthony Green's game.lisp: the
; sidearm, which never runs dry, the carbine, three rounds to a pull, the
; scattergun and the harpoon gun, whose bolt goes on through its first mark
; to a second. How each is loaded, where a round goes and what it meets;
; and the salvage that feeds them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./machine.inc")

;a weapon: the rounds it holds, how long a reload takes, the wait after a
;shot, how it kicks, the event of its shot, and the game's fields of the
;rounds in it and in reserve
(enums +arm 0
	(enum key holds reload wait kick shot loaded reserve))
(defq *arms* (list
	(list :sidearm 8 (dbl 0.7) (dbl 0.22) (dbl 0.06) :shot :sidearm :nil)
	(list :carbine 18 +double_1 (dbl 0.3) (dbl 0.05) :carbine_shot :carbine :carbine_reserve)
	(list :scatter 5 (dbl 1.45) (dbl 0.78) (dbl 0.22) :scatter_shot :scatter :scatter_reserve)
	(list :harpoon 1 (dbl 1.1) +double_1/2 (dbl 0.14) :harpoon_shot :harpoon :harpoon_reserve)))

;module
(env-push)

;the most of each kept in reserve, how far a round goes, and a carbine's
;rounds a pull and the wait between them, a scattergun's pellets
(defq +most_carbine 90 +most_scatter 25 +most_harpoon 16 +range (dbl 20) +level (dbl 0.001)
	+burst 3 +burst_wait (dbl 0.07) +pellets 7)

(defun arm-of (weapon)
	; (arm-of weapon) -> arm
	(some (# (if (eql (first %0) weapon) %0)) *arms*))

(defun arm-had? (g weapon)
	; (arm-had? g weapon) -> :nil | :t
	;is a weapon the runner's yet
	(case weapon
		(:scatter (get :has_scatter g))
		(:harpoon (get :has_harpoon g))
		(:t :t)))

(defun arm-holds (g weapon)
	; (arm-holds g weapon) -> num
	(if (and (eql weapon :carbine) (upgraded? g :extended_magazine)) 24
		(elem-get (arm-of weapon) +arm_holds)))

(defun arm-reload (g weapon)
	; (arm-reload g weapon) -> seconds
	(* (if (upgraded? g :quick_reload) (dbl 0.7) +double_1) (elem-get (arm-of weapon) +arm_reload)))

(defun loaded (g)
	; (loaded g) -> num
	;the rounds in the weapon held
	(get (elem-get (arm-of (get :weapon g)) +arm_loaded) g))

(defun reserve (g weapon)
	; (reserve g weapon) -> :nil | num
	;the rounds in reserve, :nil for no end of them
	(if (defq key (elem-get (arm-of weapon) +arm_reserve)) (get key g)))

(defun reserve? (g weapon)
	; (reserve? g weapon) -> :nil | :t
	(or (not (defq left (reserve g weapon))) (> left 0)))

(defun reserve-add (g carbine scatter harpoon)
	; (reserve-add g carbine scatter harpoon) -> (carbine scatter)
	;rounds found, no more than can be carried, and none for a gun not had
	;yet; what was taken of the first two
	(defq had_c (get :carbine_reserve g) had_s (get :scatter_reserve g)
		c (max had_c (min +most_carbine (+ had_c carbine)))
		s (if (get :has_scatter g) (max had_s (min +most_scatter (+ had_s scatter))) had_s))
	(def g :carbine_reserve c :scatter_reserve s)
	(if (get :has_harpoon g) (def g :harpoon_reserve (min +most_harpoon (+ (get :harpoon_reserve g) harpoon))))
	(list (- c had_c) (- s had_s)))

(defun trace-water (g from way far)
	; (trace-water g from way far)
	;what a round does to the surge it goes through: a splash where it goes
	;in, and bubbles along it under the water, till what it meets or till
	;it comes out
	(bind '(x y z) from)
	(bind '(dx dy dz) way)
	(when (> (defq flood (get :flood g)) (dbl 0.02))
		(defq under (<= y flood)
			enter (cond (under (min (dbl 0.9) (* +double_1/2 far))) ((< dy (neg +level)) (/ (- flood y) dy)))
			leave (if (and under (> dy +level)) (min far (/ (- flood y) dy)) far))
		(when (and enter (< enter far))
			(unless under (effect g :shot_splash (+ x (* dx enter)) flood (+ z (* dz enter))))
			(effect g :bubbles (+ x (* dx enter)) (+ y (* dy enter)) (+ z (* dz enter))
				(+ x (* dx leave)) (+ y (* dy leave)) (+ z (* dz leave))))))

(defun trace-shot (g yaw pitch &optional through)
	; (trace-shot g yaw pitch [through]) -> :nil | (machine crit)
	;one round from the eye: the machine it comes to and whether at its weak
	;point, :nil if it comes to none or is turned. through is a machine it
	;has gone through already
	(defq from (doubles (get :x g) (eye-height g) (get :z g)) dy (sin pitch) up (second from)
		way (doubles (* (sin yaw) (cos pitch)) dy (neg (* (cos yaw) (cos pitch))))
		far +range wall :nil target :nil)
	(each (# (if (defq hit (box-ray from way %0 far)) (setq far hit wall :t))) (solids g))
	;the floor stops a round, and the ceiling, where there is one
	(when (not wall)
		(defq hit (cond
			((< dy (neg +level)) (/ (neg up) dy))
			((and (> dy +level) (not (sector-sky? (game-sector g)))) (/ (- (dbl 3.2) up) dy))))
		(and hit (< hit far) (setq far hit wall :t)))
	(each (lambda (m)
			(and (machine-active? g m) (nand through (eql (weak-ref m) (weak-ref through)))
				(defq hit (box-ray from way (machine-box m) far)) (< hit far)
				(setq far hit target m)))
		(get :machines g))
	(bind '(hx hy hz) (nums-add-scaled from way far))
	(defq dx (first way) dz (third way) crit (and target (weak-point? target hx hy hz)))
	(trace-water g from way far)
	(cond
		((and target (turned? target hx hy hz))
			(effect g :shield hx hy hz dx dz)
			(emit g :shield hx hz)
			:nil)
		(target (effect g (if crit :crit :hit) hx hy hz dx dz)
			(list target crit))
		(:t (when wall
				(effect g :impact hx hy hz dx dz)
				(emit g :impact hx hz))
			:nil)))

(defun spread (g by)
	; (spread g by) -> angle
	;a round's way off, by luck, no more than by either way
	(* by (- (* +double_2 (roll g)) +double_1)))

(defun fire-scatter (g yaw pitch)
	;each pellet on its own, those that come to the one machine one hit
	(defq wide (* (if (upgraded? g :choke) (dbl 0.7) +double_1) (- (dbl 0.075) (* (dbl 0.025) (get :aim g)))) hits (list))
	(times +pellets
		(when (defq hit (trace-shot g (+ yaw (spread g wide)) (+ pitch (spread g (* (dbl 0.7) wide)))))
			(bind '(m crit) hit)
			(unless (defq tally (some (# (if (eql (weak-ref (first %0)) (weak-ref m)) %0)) hits))
				(push hits (setq tally (list m 0 0))))
			(elem-set tally 1 (inc (second tally)))
			(if crit (elem-set tally 2 (inc (third tally))))))
	(each (lambda ((m pellets crits)) (machine-damage g m (+ pellets crits) (> crits 0))) hits))

(defun fire-harpoon (g yaw pitch)
	;a heavy bolt, on through its first mark into a second
	(when (defq hit (trace-shot g yaw pitch))
		(defq m (first hit))
		(machine-damage g m (if (eql (get :kind m) :eel) 10 5))
		(when (setq hit (trace-shot g yaw pitch m))
			(setq m (first hit))
			(machine-damage g m (if (eql (get :kind m) :eel) 6 3)))))

(defun fire (g)
	; (fire g)
	;a round of the weapon held, it is loaded
	(bind '(yaw pitch weapon) (list (get :yaw g) (get :pitch g) (get :weapon g)))
	(defq arm (arm-of weapon))
	(emit g (elem-get arm +arm_shot))
	(effect g :muzzle weapon)
	(def g :shake (+ (get :shake g) (elem-get arm +arm_kick)))
	(case weapon
		(:harpoon (fire-harpoon g yaw pitch))
		(:scatter (fire-scatter g yaw pitch))
		(:t (defq wide (if (eql weapon :carbine) (* (dbl 0.008) (- +double_1 (get :aim g))) +double_0))
			(when (defq hit (trace-shot g (+ yaw (spread g wide)) (+ pitch (spread g wide))))
				(bind '(m crit) hit)
				(machine-damage g m (if crit 2 1) crit)))))

(defun reload-start (g)
	(def g :burst 0 :reload_time (arm-reload g (get :weapon g)))
	(emit g :reload))

(defun reload-end (g)
	;the weapon filled from the reserve, as far as it goes
	(defq weapon (get :weapon g) arm (arm-of weapon) had (loaded g) rounds (- (arm-holds g weapon) had))
	(when (defq left (reserve g weapon))
		(setq rounds (min rounds left))
		(def g (elem-get arm +arm_reserve) (- left rounds)))
	(def g (elem-get arm +arm_loaded) (+ had rounds)))

(defun arm-hold (g weapon wait)
	; (arm-hold g weapon wait)
	;another weapon in the hands, no shot from it for a moment
	(def g :weapon weapon :burst 0 :reload_time +double_0 :shot_time wait)
	(emit g :switch))

(defun fire-dry (g)
	;nothing in it: reloaded, or with no more to load the sidearm instead
	(def g :shot_time (dbl 0.3) :burst 0)
	(emit g :dry_fire)
	(cond
		((reserve? g (get :weapon g)) (reload-start g))
		(:t (arm-hold g :sidearm +double_1/4)
			(if (= (loaded g) 0) (reload-start g)))))

(defun fire-round (g)
	;one round gone, and how long till the next: a pull of the carbine is
	;three, close together
	(defq arm (arm-of (get :weapon g)) burst (get :burst g))
	(if (eql (get :weapon g) :carbine)
		(setq burst (dec (if (= burst 0) (min +burst (loaded g)) burst))))
	(def g (elem-get arm +arm_loaded) (dec (loaded g)) :burst burst
		:shot_time (if (> burst 0) +burst_wait (elem-get arm +arm_wait)) :flash_time (dbl 0.065))
	(fire g))

(defun arms-step (g dt pull weapon reload)
	; (arms-step g dt pull weapon reload)
	;the weapon held for a step: pull, is the trigger held, weapon the one
	;asked for or :nil, reload if that is asked for
	(count-down g dt :flash_time :hit_time :kill_time :crit_time :shot_time)
	(and weapon (nql weapon (get :weapon g)) (arm-had? g weapon) (arm-hold g weapon (dbl 0.16)))
	(when (> (get :reload_time g) +double_0)
		(count-down g dt :reload_time)
		(if (= (get :reload_time g) +double_0) (reload-end g)))
	(defq held (get :weapon g))
	(cond
		((> (get :reload_time g) +double_0))
		((and reload (< (loaded g) (arm-holds g held)) (reserve? g held)) (reload-start g))
		((or (> (get :shot_time g) +double_0) (nor pull (> (get :burst g) 0))))
		((= (loaded g) 0) (fire-dry g))
		(:t (fire-round g))))

(defun heal (g by)
	; (heal g by)
	(def g :health (min +hull_most (+ (get :health g) by))))

(defun pickup-take (g kind)
	; (pickup-take g kind)
	;a pack of rounds or a repair cell taken, and what it gave said
	(cond
		((eql kind :repair) (heal g 30) (def g :pickup_text "+30 HULL"))
		(:t (bind '(carbine scatter) (reserve-add g 12 4 2))
			(def g :pickup_text (cat "+" (str carbine) " CARBINE"
				(if (> scatter 0) (cat "  +" (str scatter) " SHELLS") "")))))
	(def g :pickup_time (dbl 1.6)))

(defun pickups-take (g)
	; (pickups-take g)
	;the salvage the runner walks over, a repair cell only if hurt
	(def g :pickups (filter (lambda ((kind x z))
			(cond
				((and (near? g x z +double_1) (or (eql kind :ammo) (< (get :health g) +hull_most)))
					(pickup-take g kind)
					(emit g :pickup x z)
					(effect g :pickup x z kind)
					:nil)
				(:t)))
		(get :pickups g))))

(defun cache-found? (g cache)
	; (cache-found? g cache) -> :nil | :t
	;has the cache of that number of this sector been found
	(some (lambda ((sector number)) (and (= sector (get :sector g)) (= number cache))) (get :caches g)))

(defun caches-take (g)
	; (caches-take g)
	;a hidden salvage cache come to: a full resupply, and one nearer the
	;mission's upgrade
	(each (lambda (point)
			(when (and (not (cache-found? g (!))) (in-reach? g point) (near? g (first point) (second point) (dbl 1.2)))
				(def g :caches (cat (get :caches g) (list (list (get :sector g) (!)))))
				(heal g 30)
				(reserve-add g 18 5 3)
				(def g :notice_time +double_3 :notice (cat "SALVAGE CACHE  " (str (length (get :caches g)))
					"/" (str (get :caches (game-mission g)))))
				(emit g :pickup (first point) (second point))
				(effect g :pickup (first point) (second point) :ammo)))
		(get :caches (game-sector g))))

;module
(export-symbols '(arm-of arm-had? arm-holds arm-reload loaded reserve trace-shot arms-step pickups-take cache-found? caches-take))
(env-pop)
