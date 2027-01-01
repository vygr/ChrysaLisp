;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what a game is and what a machine is, from Anthony Green's
; game.lisp. Each is an env, its fields read by (get :field it) and set by
; (def it :field val ...), so a copy is (env-copy): a checkpoint is one. A
; field not set is :nil. A game keeps a seed of its own, (roll), so one
; begun again from a checkpoint has the same luck, and so has a test.
;
; What happens in a step is said, not done: (cue) an event, what is to be
; heard, (kind [x z]), and (effect) what is to be seen, (kind ...). The
; lists of them are the step's own, those who show and sound them read
; them after it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./space.inc")

;how hard a game is: its name, how fast its water rises and how hard its
;hits are, of the standard's
(enums +difficulty 0
	(enum key label flood damage))
(defq +difficulties (list quote (list
	(list :relaxed "RELAXED" (dbl 0.7) (dbl 0.6))
	(list :standard "STANDARD" +double_1 +double_1)
	(list :hard "HARD" (dbl 1.25) (dbl 1.35)))))

;the health of a runner who is whole
(defq +hull_most 100)

;module
(env-push)

;an env's buckets: a game has some 90 fields, a machine some 30; the seed
;of a new game, and the numbers of its sums, C's own rand's
(defq +game_buckets 97 +machine_buckets 37 +game_seed 4242
	+roll_mul 1103515245 +roll_add 12345 +roll_mask 0x7fffffff
	+roll_most (n2d 0x80000000)
	;the eye's height standing
	+stand_eye (dbl 1.45))

(defun fields-set (it vals)
	; (fields-set it (key val ...)) -> it
	(if (nempty? vals) (apply (const def) (cat (list it) vals)))
	it)

(defun machine-make (kind x z &rest vals)
	; (machine-make kind x z [key val] ...) -> machine
	;:crawler :skitter :warden :sentinel :eel :drone or :rig, at a place.
	;:delay keeps one that lies in wait asleep till the gate has been open
	;that long; :phase sets what weaves apart; :mode is :nil or what it is
	;in the middle of, :windup :pounce :recover :vent :strike :dive
	(def (defq m (env +machine_buckets)) :kind kind :x x :z z :health 3
		:attack_time +double_0 :warning_time +double_0 :mode_time +double_0
		:yaw +double_0 :hit_time +double_0 :dead_time +double_0 :stride +double_0 :step_time +double_0
		:charge_x +double_0 :charge_z +double_0 :delay +double_0 :phase +double_0
		:repath +double_0 :drown +double_0 :lift +double_0 :angle +double_0)
	(fields-set m vals))

(defun machine-copy (m)
	; (machine-copy m) -> machine
	;as it is, but for the route it was on, it asks for its own
	(def (defq c (env-copy m +machine_buckets)) :nav :nil :go_x :nil :go_z :nil)
	c)

(defun machine-alive? (m)
	; (machine-alive? m) -> :nil | :t
	(> (get :health m) 0))

(defun game-make (&rest vals)
	; (game-make [key val] ...) -> game
	;a game as the first mission begins, but with no machines, and what is
	;given set over it
	(def (defq g (env +game_buckets)) :mission 0 :sector 0 :difficulty :standard :status :playing
		:machines (list) :upgrades '() :caches '() :pickups '() :events (list) :effects (list)
		;the runner, where, how turned and how high
		:x +double_4 :z +double_-1 :yaw +double_0 :pitch +double_0 :feet +double_0 :rise +double_0
		:stance +stand_eye :aim +double_0 :health +hull_most :push_x +double_0 :push_z +double_0
		:stride +double_0 :bob +double_0
		;the weapons
		:weapon :sidearm :sidearm 8 :carbine 18 :scatter 5 :harpoon 1
		:carbine_reserve 36 :scatter_reserve 0 :harpoon_reserve 0
		:shot_time +double_0 :reload_time +double_0 :burst 0 :crits 0
		;the sector, its breakers, its gate and its water
		:breakers 0 :gate_time +double_0 :purge_time +double_0 :water_level +double_1
		:flood +double_0 :pumping +double_0 :surge_time (dbl 24) :surge_rise +double_0
		:pump_cooldown +double_0 :drowning +double_0 :lock_level +double_0
		:wave_time (dbl 16) :wave_dir +double_1
		;what is shown for a while, each counted down
		:flash_time +double_0 :hit_time +double_0 :kill_time +double_0 :crit_time +double_0
		:damage_time +double_0 :damage_x +double_0 :damage_z +double_0 :shake +double_0
		:notice_time +double_0 :pickup_time +double_0 :saved_time +double_0
		:warning_x (dbl 5.6) :warning_z (dbl -8.1)
		;how near the fight is, 0 to 2, how long it has been calm, the clocks
		:intensity 0 :calm_time +double_0 :time +double_0 :sector_time +double_0
		:seed +game_seed)
	(fields-set g vals))

(defun game-copy (g)
	; (game-copy g) -> game
	;a game of its own, its machines too, so neither changes the other, and
	;no world yet, solid.inc makes it one as it is wanted
	(def (defq c (env-copy g +game_buckets)) :machines (map (const machine-copy) (get :machines g))
		:events (list) :effects (list) :solid :nil :go_x :nil :go_z :nil)
	c)

(defun roll (g)
	; (roll g) -> double
	;the game's next number by luck, 0 to 1, never 1
	(def g :seed (logand (+ (* (get :seed g) +roll_mul) +roll_add) +roll_mask))
	(/ (n2d (get :seed g)) +roll_most))

(defun difficulty-of (g field)
	; (difficulty-of g field) -> val
	(some (# (if (eql (first %0) (get :difficulty g)) (elem-get %0 field))) +difficulties))

(defun eye-height (g)
	; (eye-height g) -> y
	(+ (get :feet g) (get :stance g)))

(defun cue (g kind &rest place)
	; (cue g kind [x z])
	(push (get :events g) (cat (list kind) place)))

(defun effect (g &rest what)
	; (effect g kind ...)
	(push (get :effects g) what))

(defun event? (g kind)
	; (event? g kind) -> :nil | :t
	;did it happen in the last step
	(some (# (eql (first %0) kind)) (get :events g)))

(defun count-down (it dt &rest keys)
	; (count-down it dt key ...)
	;the clocks of a game or a machine that run down to 0 and stay
	(each (# (def it %0 (max +double_0 (- (get %0 it) dt)))) keys))

(defun at-least (it key val)
	; (at-least it key val)
	;a field made at least so much
	(def it key (max (get key it) val)))

(defun upgraded? (g what)
	; (upgraded? g what) -> :nil | :t
	(and (find what (get :upgrades g)) :t))

;module
(export-symbols '(machine-make machine-copy machine-alive? game-make game-copy roll difficulty-of eye-height cue effect
	event? count-down at-least upgraded?))
(env-pop)
