;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the game: a step of it, from Anthony Green's game.lisp. What
; the runner asked for is an env, (input-make); what came of it is in the
; game, with the step's events to be heard and its effects to be seen,
; state.inc. Nothing here draws, sounds or knows the time, so a game is
; run as well by a test as by a window.
;
; A sector is a control to find, that opens its gate and runs its pumps;
; machines beyond, that hold the hatch out till they are gone; and the
; hatch. The last of a mission has a last stand: its machines, a purge,
; those held back, and only then the way out.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./arms.inc")
(import "./hunt.inc")

;a step, and how long from opening a hatch to being in the next sector
(defq +game_step (/ +double_1 (dbl 60)) +transit_time (dbl 1.6))

;module
(env-push)

;the pace of each way of going; how steep the eye may look, how far a
;mouse turns it; a jump, a fall and the eye's height crouched; the least
;hull a checkpoint gives back and the most water
(defq +pace_walk (dbl 3.6) +pace_sprint (dbl 5.8) +pace_aim (dbl 2.4) +pace_crouch (dbl 1.9)
	+pitch_most (dbl 1.4) +mouse_turn (dbl 0.0025) +jump (dbl 4.4) +fall (dbl 15) +crouch_eye +double_1 +stand_eye (dbl 1.45) +retry_hull 70 +retry_flood (dbl 0.4))

(defun input-make (&rest vals)
	; (input-make [key val] ...) -> input
	;what is asked for in a step: :forward and :strafe, -1 to 1 whole;
	;:mouse_x :mouse_y, how far the mouse went; :fire :aim :sprint :crouch
	;held; :interact :jump :reload pressed; :weapon the one chosen
	(def (defq in (env 17)) :forward 0 :strafe 0 :mouse_x 0 :mouse_y 0)
	(if (nempty? vals) (apply (const def) (cat (list in) vals)))
	in)

(defun checkpoint (g)
	; (checkpoint g)
	;the game as it is now kept in itself, to go on from if it is lost
	(def (defq kept (game-copy g)) :kept :nil :saved_time +double_0)
	(def g :kept kept :saved_time +double_2)
	(cue g :checkpoint))

(defun mission-begin (index &optional difficulty upgrades)
	; (mission-begin index [difficulty upgrades]) -> game
	;a new game of a mission. One after the first begins with all there is
	;to find, but the harpoon gun only once it has been found
	(defq sector (first (get :sectors (elem-get *missions* index)))
		g (game-make :mission index :difficulty (ifn difficulty :standard) :upgrades (ifn upgrades '())
			:machines (map (const machine-copy) (get :machines sector))))
	(when (> index 0)
		(bind '(x z) (get :start sector))
		(def g :x x :z z :yaw +double_pi :has_scatter :t :scatter_reserve 10 :weapon :carbine)
		(if (>= index 2) (def g :has_harpoon :t :harpoon_reserve 6))
		(checkpoint g)
		(def g :events (list)))
	g)

(defun game-retry (g)
	; (game-retry g) -> game
	;a lost game from its checkpoint, never at the edge of death or under
	;water, else its mission begun again
	(defq kept (get :kept g))
	(cond
		((and kept (eql (get :status g) :lost))
			(defq again (game-copy kept))
			(def again :health (max (get :health again) +retry_hull) :flood (min (get :flood again) +retry_flood)
				:drowning +double_0 :flood_warned :nil :kept kept :saved_time +double_2)
			again)
		((mission-begin (get :mission g) (get :difficulty g) (get :upgrades g)))))

(defun guns-found (g notice)
	; (guns-found g notice)
	;the gun a sector has to find, or had on the way to it, the runner's
	(bind '(sector mission) (list (get :sector g) (game-mission g)))
	(each (lambda ((at has reserve rounds text))
			(when (and (defq found (get at mission)) (>= sector found) (not (get has g)))
				(def g has :t reserve rounds)
				(if notice (def g :notice text :notice_time +double_5))))
		'((:harpoon_sector :has_harpoon :harpoon_reserve 6 "HARPOON GUN RECOVERED  -  PRESS 4")
			(:scatter_sector :has_scatter :scatter_reserve 10 "SCATTERGUN RECOVERED  -  PRESS 3"))))

(defun sector-enter (g index)
	; (sector-enter g index)
	;the runner at the start of a sector, all of it new, and a checkpoint
	(def g :sector index)
	(defq s (game-sector g))
	(bind '(x z) (get :start s))
	(def g :x x :z z :yaw +double_pi :pitch +double_0 :feet +double_0 :rise +double_0 :push_x +double_0 :push_z +double_0
		:machines (map (const machine-copy) (get :machines s)) :solid :nil :gate_open :nil :breakers 0 :finale :nil
		:purge_time +double_0 :intensity 0 :aim +double_0 :stance +stand_eye :reload_time +double_0
		:shot_time +double_0 :burst 0 :flash_time +double_0 :hit_time +double_0 :water_level +double_1
		:gate_time +double_0 :damage_time +double_0 :sector_time +double_0 :pickups '()
		:flood +double_0 :pumping +double_0 :surge_rise +double_0 :surge_time (dbl 20) :flood_warned :nil
		:drowning +double_0 :pump_cooldown +double_0 :lock_level +double_0 :lock_filling :nil
		:wave_time (dbl 16) :wave_front :nil :health (max 66 (get :health g)))
	(guns-found g :t)
	(checkpoint g)
	(cue g :gate))

(defun sector-skip (g index)
	; (sector-skip g index) -> g
	;to the start of a sector of its mission, with what is found before it
	(when (> index 0)
		(sector-enter g index))
	g)

(defun sector-next (g)
	; (sector-next g)
	;on to the next sector, or the mission is won
	(cond
		((last-sector? g) (def g :status :won :intensity 0) (cue g :victory))
		((sector-enter g (inc (get :sector g))))))

(defun transit-step (g dt)
	;through the open hatch: the eye brought round to face it, then the
	;runner walked through as its leaf clears
	(bind '(hx hz nx nz) (sector-hatch (game-sector g) :exit))
	(bind '(x z yaw) (list (get :x g) (get :z g) (get :yaw g)))
	(defq time (+ (get :transit g) dt) turn (min +double_1 (* dt +double_4)))
	(def g :transit time :aim +double_0 :sprinting :nil :pitch (* (get :pitch g) (- +double_1 turn))
		:yaw (+ yaw (* turn (turn-wrap (- (heading (neg nx) (neg nz)) yaw)))))
	(when (> time (dbl 0.45))
		(defq by (min +double_1 (* dt (dbl 2.6))))
		(def g :x (+ x (* by (- hx (* nx (dbl 0.15)) x))) :z (+ z (* by (- hz (* nz (dbl 0.15)) z)))
			:bob (+ (get :bob g) (* dt +double_5))))
	(when (>= time +transit_time)
		(def g :transit :nil)
		(sector-next g)))

(defun transit-fade (g)
	; (transit-fade g) -> 0 to 1
	;how far the picture is gone: out through a hatch, and in on the other
	;side of it
	(defq out (get :transit g) in (get :sector_time g))
	(max (if out (min +double_1 (max +double_0 (/ (- out (dbl 0.7)) (dbl 0.8)))) +double_0)
		(if (and (> (get :sector g) 0) (< in (dbl 0.7))) (- +double_1 (/ in (dbl 0.7))) +double_0)))

(defun finale-locked? (g)
	; (finale-locked? g) -> :nil | :t
	;is there a last stand, not yet over
	(and (nempty? (get :reserves (game-sector g))) (nql (get :finale g) :ready)))

(defun finale-step (g dt)
	;the last stand: those there, a purge, those held back, and out
	(case (get :finale g)
		(:defend (when (= (threats g) 0)
				(def g :finale :purge :purge_time (dbl 6) :pumping +double_0)
				(cue g :surge)
				(cue g :flood)))
		(:purge (def g :purge_time (- (get :purge_time g) dt))
			(if (< (get :purge_time g) +double_2) (def g :intensity 1))
			(when (<= (get :purge_time g) +double_0)
				(defq held (map (const machine-copy) (get :reserves (game-sector g))))
				(each (# (def %0 :alert :t)) held)
				(def g :finale :reserve :machines (cat (get :machines g) held))
				(effect g :reserve)
				(cue g :surge)))
		(:reserve (when (= (threats g) 0)
				(def g :finale :ready)
				(pumps-start g (dbl 9))
				(cue g :gate)))
		(:t :nil)))

(defun terminal-log (g)
	; (terminal-log g) -> :nil | (line ...)
	;the crew log, to who stands at its terminal
	(defq s (game-sector g))
	(and (eql (get :status g) :playing) (in-reach? g (get :terminal s)) (get :log s)))

(defun panel-of (g)
	; (panel-of g) -> :nil | panel
	;what the runner's hands are on, and what it would do: :breaker, the
	;next to be reset; :valve_fill or :valve_drain; the main control,
	;:gate, or :gate_locked till the breakers are done, and once it is open
	;:pumps, :pumps_charging or :pumps_locked; and the hatch, :evacuation,
	;or :sealed by the last stand, or :hatch_sealed by the machines
	(when (and (eql (get :status g) :playing) (not (get :transit g)))
		(defq s (game-sector g) open (get :gate_open g) breaker (get :breakers g)
			breaker (if (< breaker (length (get :breakers s))) (elem-get (get :breakers s) breaker)))
		(cond
			((in-reach? g breaker) :breaker)
			((in-reach? g (get :valve s)) (if (get :lock_filling g) :valve_drain :valve_fill))
			((in-reach? g (get :panel s))
				(cond
					((not open) (if breaker :gate_locked :gate))
					((not (get :pumps (game-mission g))) :nil)
					((eql (get :finale g) :purge) :pumps_locked)
					((> (get :pump_cooldown g) +double_0) :pumps_charging)
					(:t :pumps)))
			((and open (in-reach? g (get :exit s)))
				(cond
					((finale-locked? g) :sealed)
					((> (threats g) 0) :hatch_sealed)
					(:t :evacuation))))))

(defun gate-work (g)
	;the main control: the gate opens, the pumps run, and if there is a
	;last stand it is on
	(def g :gate_open :t :gate_time +double_0)
	(if (nempty? (get :reserves (game-sector g))) (def g :finale :defend))
	(pumps-start g (dbl 9))
	(checkpoint g)
	(cue g :gate)
	(effect g :gate))

(defun breaker-work (g)
	;the next breaker reset, a short run of the pumps with it, that does
	;not hold up the main control's
	(defq cooldown (get :pump_cooldown g))
	(pumps-start g +double_3)
	(def g :pump_cooldown cooldown :breakers (inc (get :breakers g)))
	(checkpoint g)
	(cue g :breaker)
	(effect g :breaker))

(defun panel-work (g panel)
	; (panel-work g panel)
	;what the runner's hands are on, worked. The hatch is last of a step,
	;(hatch-work)
	(case panel
		(:pumps (pumps-start g (dbl 7)) (effect g :breaker))
		((:valve_fill :valve_drain)
			(def g :lock_filling (eql panel :valve_fill))
			(cue g (if (eql panel :valve_fill) :flood :drain))
			(effect g :valve (first (get :valve (game-sector g))) (second (get :valve (game-sector g)))))
		(:breaker (breaker-work g))
		(:gate (gate-work g))
		(:t :nil)))

(defun hatch-work (g)
	;out: the mission is won, or on through the hatch
	(cond
		((last-sector? g) (sector-next g))
		(:t (def g :transit +double_0)
			(cue g :hatch)
			(cue g :gate))))

(defun stance-step (g dt in)
	;up, down and in the air
	(bind '(crouch aim feet rise) (list (get :crouch in) (get :aim in) (get :feet g) (get :rise g)))
	(def g :aim (approach (get :aim g) (if aim +double_1 +double_0) (* dt (dbl 7)))
		:stance (approach (get :stance g) (if crouch +crouch_eye +stand_eye) (* dt +double_3))
		:sprinting (and (get :sprint in) (> (get :forward in) 0) (nor crouch aim) (< (water-depth g) (dbl 0.7))))
	(defq ground (ground-at g (get :x g) (get :z g) feet))
	(when (and (get :jump in) (not crouch) (<= feet ground) (= rise +double_0))
		(setq rise +jump)
		(cue g :jump))
	(cond
		((nor (> feet ground) (> rise +double_0)) (def g :feet ground :rise +double_0))
		(:t (setq feet (+ feet (* dt rise)) rise (- rise (* dt +fall)))
			(def g :feet feet :rise rise)
			(when (<= feet ground)
				(def g :feet ground :rise +double_0)
				(at-least g :shake (if (< rise +double_-3) (dbl 0.14) (dbl 0.08)))
				(cue g :land)))))

(defun in-water? (g)
	; (in-water? g) -> :nil | :t
	;is the runner's step a splash: in the surge, or a pool not yet drained
	(or (> (water-depth g) (dbl 0.04))
		(and (> (get :water_level g) (dbl 0.3))
			(some (# (box-over? (get :x g) (get :z g) +double_0 %0)) (get :water (game-sector g))))))

(defun footsteps (g moved)
	;how far the runner went, as steps
	(when (= (get :rise g) +double_0)
		(def g :bob (+ (get :bob g) (* moved (dbl 2.6))) :stride (+ (get :stride g) moved))
		(when (> (get :stride g) (if (get :sprinting g) (dbl 2.3) (dbl 1.8)))
			(def g :stride +double_0)
			(cond
				((in-water? g)
					(cue g :footstep_water)
					(effect g :splash (get :x g) (get :z g)))
				((cue g :footstep))))))

(defun walk-step (g dt in)
	;the eye turned by the mouse, less while aiming, and where the runner
	;would go
	(defq turn (* +mouse_turn (- +double_1 (* (dbl 0.4) (get :aim g)))) forward (n2d (get :forward in)) strafe (n2d (get :strafe in))
		yaw (+ (get :yaw g) (* (n2d (get :mouse_x in)) turn)))
	(def g :yaw (- yaw (* +double_2pi (n2d (n2i (/ yaw +double_2pi)))))
		:pitch (max (neg +pitch_most) (min +pitch_most (- (get :pitch g) (* (n2d (get :mouse_y in)) turn)))))
	(defq pace (cond ((get :crouch in) +pace_crouch) ((get :aim in) +pace_aim) ((get :sprinting g) +pace_sprint) (:t +pace_walk))
		speed (/ (* pace (wade (water-depth g))) (max +double_1 (flat-dist +double_0 +double_0 forward strafe)))
		s (sin (get :yaw g)) c (cos (get :yaw g)))
	(def g :walking (or (/= forward +double_0) (/= strafe +double_0)))
	;and as a shove carries them
	(walk-go g (+ (get :push_x g) (* speed (+ (* s forward) (* c strafe))))
		(+ (get :push_z g) (* speed (- (* s strafe) (* c forward))))))

(defun walked-step (g dt)
	;the runner has gone on: what of it was steps, and a shove dying away,
	;till something solid
	(bind '(went px pz) (list (get :went g) (get :push_x g) (get :push_z g)))
	(if (get :walking g) (footsteps g went))
	(cond
		((= (+ (abs px) (abs pz)) +double_0))
		((or (< (+ (abs px) (abs pz)) (dbl 0.05)) (< went (dbl 0.0001))) (def g :push_x +double_0 :push_z +double_0))
		(:t (defq left (exp (* (dbl -2.2) dt)))
			(def g :push_x (* px left) :push_z (* pz left)))))

(defun world-step (g dt)
	;the clocks: the pools drained, the gate's leaf, a hull that mends when
	;it has been calm a while, and what is shown for a time
	(defq wet (or (not (get :gate_open g)) (eql (get :finale g) :purge)))
	(def g :water_level (approach (get :water_level g) (if wet +double_1 +double_0) (* dt (if wet (dbl 0.45) (dbl 0.28))))
		:time (+ (get :time g) dt) :sector_time (+ (get :sector_time g) dt)
		:calm_time (if (= (get :intensity g) 0) (+ (get :calm_time g) dt) (min (get :calm_time g) +double_2)))
	(if (get :gate_open g) (def g :gate_time (min +double_5 (+ (get :gate_time g) dt))))
	(count-down g (* dt (dbl 1.8)) :shake)
	(count-down g (* dt (dbl 1.4)) :damage_time)
	(count-down g dt :notice_time :pickup_time)
	(and (> (get :calm_time g) +double_5) (< 0 (get :health g) +hull_most)
		(def g :health (min +hull_most (+ (get :health g) (max 1 (n2i (+ (* dt (dbl 8)) +double_1/2))))))))

(defun game-play (g dt in)
	;a step of a game that is on
	(count-down g dt :saved_time)
	(stance-step g dt in)
	(walk-step g dt in)
	(defq panel (if (get :interact in) (panel-of g)))
	(panel-work g panel)
	(arms-step g dt (and (get :fire in) (not (get :sprinting g))) (get :weapon in) (get :reload in))
	(machines-step g dt)
	(bodies-step g dt)
	(walked-step g dt)
	(pickups-take g)
	(caches-take g)
	(each (# (if (eql (get :status g) :playing) (%0 g dt)))
		(const (list quote (list flood-step lock-step waves-step finale-step))))
	(world-step g dt)
	(and (eql panel :evacuation) (eql (get :status g) :playing) (hatch-work g)))

(defun game-step (g dt in)
	; (game-step g dt in) -> g
	;the game on by so long, what is asked of it an input
	(def g :events (list) :effects (list))
	(cond
		((nql (get :status g) :playing))
		((get :transit g) (world-step g dt) (transit-step g dt))
		((game-play g dt in)))
	g)

;module
(export-symbols '(input-make checkpoint mission-begin game-retry sector-skip transit-fade finale-locked? terminal-log
	panel-of game-step))
(env-pop)
