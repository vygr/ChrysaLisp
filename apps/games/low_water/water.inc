;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, the water, from Anthony Green's game.lisp. The surge rises
; all the time, and in a rush now and then; the pumps drain it for a
; while. A lock's chamber fills and empties by its valve, and shorts out
; what machines are in it. Out on the crest waves break across the deck.
; And a runner whose head is under drowns.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./machine.inc")

;a lock's water when it is full, just over a walkway
(defq +lock_full (dbl 1.22))

;module
(env-push)

;the pumps: how long till a control can run them again, how fast they
;drain; a lock's filling and emptying; the waves: how long before one the
;horn sounds, how fast it goes, how hard it carries; how high the last
;stand's purge floods the deck; how long a breath lasts
(defq +pump_recharge (dbl 40) +pump_rate (dbl 0.16) +lock_fill (dbl 0.22) +lock_drain (dbl 0.3)
	+wave_warning +double_3 +wave_speed (dbl 9) +wave_push (dbl 11) +purge_depth (dbl 0.75) +breath +double_1)

(defun flood-rate (g)
	; (flood-rate g) -> metres a second
	(* (difficulty-of g +difficulty_flood) (elem-get (get :rates (game-mission g)) (get :sector g))))

(defun burst-flow (g)
	; (burst-flow g) -> 0 to 1
	;how hard a burst main pours: each breaker reset chokes it, and the
	;gate's control shuts it off
	(if (get :gate_open g) +double_0 (recip (+ +double_1 (* (dbl 1.5) (n2d (get :breakers g)))))))

(defun pumps-start (g seconds)
	; (pumps-start g seconds)
	;the pumps run, where there are any: in the core they are dead
	(when (get :pumps (game-mission g))
		(at-least g :pumping seconds)
		(at-least g :pump_cooldown +pump_recharge)
		(def g :flood_warned :nil)
		(emit g :drain)))

(defun surge-step (g dt)
	;the surge up a little, and in a rush every half a minute or so
	(def g :flood (+ (get :flood g) (* dt (flood-rate g))) :surge_time (- (get :surge_time g) dt))
	(when (<= (get :surge_time g) +double_0)
		(def g :surge_time (+ (dbl 22) (* (dbl 12) (roll g))) :surge_rise (dbl 0.07))
		(emit g :surge)
		(effect g :surge))
	(when (> (defq rise (get :surge_rise g)) +double_0)
		(defq rush (min rise (* dt (dbl 0.05))))
		(def g :surge_rise (- rise rush) :flood (+ (get :flood g) rush)))
	;the last stand's purge floods the deck to the waist
	(if (eql (get :finale g) :purge)
		(def g :flood (approach (get :flood g) (max (get :flood g) +purge_depth) (* dt (dbl 0.14))))))

(defun drown-step (g dt)
	;head under: a breath, then it hurts till the runner is up or lost
	(cond
		((not (head-under? g)) (def g :drowning +double_0))
		(:t (def g :drowning (+ (get :drowning g) dt) :calm_time +double_0)
			(when (> (get :drowning g) +breath)
				(def g :health (- (get :health g) (max 1 (n2i (+ (* dt (dbl 22)) +double_1/2)))))
				(at-least g :damage_time +double_1/2)
				(if (<= (get :health g) 0) (lost g :drowned))))))

(defun flood-step (g dt)
	; (flood-step g dt)
	(count-down g dt :pump_cooldown)
	(cond
		((> (get :pumping g) +double_0)
			(count-down g dt :pumping)
			(def g :flood (max +double_0 (- (get :flood g) (* dt +pump_rate))) :surge_rise +double_0))
		(:t (surge-step g dt)))
	(def g :flood (min (get :flood_cap (game-mission g)) (get :flood g)))
	(when (and (> (get :flood g) (dbl 0.9)) (not (get :flood_warned g)))
		(def g :flood_warned :t)
		(emit g :flood_alarm))
	(drown-step g dt))

(defun lock-shorts (g dt)
	;water in the works of what is in a flooded chamber, but what swims or
	;flies, and a sentinel only when it is near full
	(defq level (get :lock_level g))
	(each (lambda (m)
			(bind '(kind x z) (list (get :kind m) (get :x m) (get :z m)))
			(when (and (machine-active? g m) (in-lock? g x z) (not (find kind '(:eel :drone)))
					(or (nql kind :sentinel) (> level (dbl 1.1))))
				(def m :drown (+ (get :drown m) dt))
				(when (>= (get :drown m) (dbl 0.7))
					(def m :drown +double_0 :hit_time (dbl 0.1) :health (dec (get :health m)))
					(effect g :short x z)
					(unless (machine-alive? m) (machine-destroy g m)))))
		(get :machines g)))

(defun lock-step (g dt)
	; (lock-step g dt)
	;a chamber's water toward full or dry
	(when (nempty? (get :locks (game-sector g)))
		(def g :lock_level (if (get :lock_filling g)
			(approach (get :lock_level g) +lock_full (* dt +lock_fill))
			(approach (get :lock_level g) +double_0 (* dt +lock_drain))))
		(if (> (get :lock_level g) (dbl 0.7)) (lock-shorts g dt))))

(defun wave-coming? (g)
	; (wave-coming? g) -> :nil | :t
	;has the horn sounded, and the wave not yet come
	(and (sector-sky? (game-sector g)) (not (get :wave_front g)) (< (get :wave_time g) +wave_warning)))

(defun sheltered? (g x z way)
	; (sheltered? g x z way) -> :nil | :t
	;is a place in the lee of something solid from a wave running that way
	;along x, 1 or -1, no more than a couple of metres behind it, or the
	;runner up on a walkway over it
	(or (> (get :feet g) (dbl 0.9))
		(some (lambda (box)
				(bind '((x0 & z0) (x1 & z1) &ignore) box)
				(and (>= (box-top box) +double_1) (< (- z0 (dbl 0.2)) z (+ z1 (dbl 0.2)))
					(< +double_0 (if (> way +double_0) (- x x1) (- x0 x)) (dbl 2.2))))
			(solids g))))

(defun wave-strike (g way)
	;in the open it throws the runner down and carries them along
	(bind '(x z) (list (get :x g) (get :z g)))
	(runner-damage g 14 (- x way) z)
	(def g :push_x (* way +wave_push) :push_z +double_0)
	(at-least g :shake (dbl 0.45))
	(emit g :wave_hit)
	(effect g :wave_hit x z))

(defun wave-run (g dt front x0 x1)
	;the wave on across the deck, from one side to the other
	(bind '(way x) (list (get :wave_dir g) (get :x g)))
	(defq on (+ front (* way +wave_speed dt)))
	(def g :wave_front on)
	(when (and (not (get :wave_struck g)) (<= (min front on) x (max front on)))
		(def g :wave_struck :t)
		(unless (sheltered? g x (get :z g) way) (wave-strike g way)))
	(unless (<= (- x0 +double_2) on (+ x1 +double_2))
		(def g :wave_front :nil :wave_time (+ (dbl 28) (* (dbl 8) (roll g))))))

(defun waves-step (g dt)
	; (waves-step g dt)
	;out on the crest: a horn, a wait, then a wave
	(when (sector-sky? (game-sector g))
		(bind '((x0 &ignore) (x1 &ignore) &ignore) (get :floor (game-sector g)))
		(defq front (get :wave_front g) was (get :wave_time g))
		(cond
			(front (wave-run g dt front x0 x1))
			(:t (def g :wave_time (- was dt))
				(when (and (>= was +wave_warning) (< (get :wave_time g) +wave_warning))
					(def g :wave_dir (if (< (roll g) +double_1/2) +double_1 +double_-1))
					(emit g :wave_warning))
				(when (<= (get :wave_time g) +double_0)
					(def g :wave_struck :nil
						:wave_front (if (> (get :wave_dir g) +double_0) (- x0 +double_1) (+ x1 +double_1)))
					(emit g :wave))))))

;module
(export-symbols '(flood-rate burst-flow pumps-start flood-step lock-step wave-coming? sheltered? waves-step))
(env-pop)
