;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "tests/apps/games/low_water/rooms.inc")
(import "apps/games/low_water/game.inc")

(report-header "Low Water: a step of the game")

;the real missions, a one sector mission is made over them below
(defq real *missions* tick +game_step none (input-make))

;a mission begun
(defq g (mission-begin 0))
(assert-list-eq "the first with a sidearm, at its first sector" '(:sidearm 0 :playing) (list (get :weapon g) (get :sector g) (get :status g)))
(assert-true "with that sector's machines" (= (length (get :machines g)) (length (get :machines (game-sector g)))))
(def (first (get :machines g)) :health 1)
(assert-true "its own, not the sector's" (nql (get :health (first (get :machines (game-sector g)))) 1))
(defq g (mission-begin 2 :hard '(:choke)))
(assert-list-eq "a later one with all there is" '(:hard :t :t) (list (get :difficulty g) (get :has_scatter g) (get :has_harpoon g)))
(assert-list-eq "no event of its checkpoint is heard" '() (get :events g))
(assert-eq "the second has no harpoon gun yet" :nil (get :has_harpoon (mission-begin 1)))
(defq g (sector-skip (mission-begin 1) 4))
(assert-list-eq "skipped to a later sector, it is" '(4 :t) (list (get :sector g) (get :has_harpoon g)))
(assert-list-eq "a scattergun by Surge Gallery" '(3 :t) (list (get :sector (defq g (sector-skip (mission-begin 0) 3))) (get :has_scatter g)))

;lost, and tried again
(defq g (sector-skip (mission-begin 0) 1))
(def g :health 5 :flood +double_1)
(checkpoint g)
(def g :status :lost :health 0 :x +double_0)
(defq again (game-retry g))
(assert-list-eq "a retry is from the checkpoint, never at death's edge" '(:playing 70 1)
	(list (get :status again) (get :health again) (get :sector again)))
(assert-eq "nor under water" (dbl 0.4) (get :flood again))
(assert-true "nor where it was lost" (nql (get :x again) +double_0))
(def again :status :lost :health 0)
(assert-eq "and again" 70 (get :health (game-retry again)))
(defq g (mission-begin 0 :hard))
(def g :status :lost)
(assert-eq "with no checkpoint the mission is begun again, as hard" :hard (get :difficulty (game-retry g)))

;a sector of our own, its runner walked about
(defq room (room-of '(
	"#######"
	"#     #"
	"#  X  #"
	"###G###"
	"#   P3#"
	"#V   3#"
	"#$ S  #"
	"#######")))
(defun play (g seconds in)
	; (play g seconds in) -> g
	;so long with the one input, all that was heard in :heard
	(defq heard (list))
	(times (n2i (* (n2d seconds) (dbl 60)))
		(game-step g tick in)
		(setq heard (cat heard (map (const first) (get :events g)))))
	(def g :heard heard)
	g)
(defun fresh (&rest vals)
	; (fresh [key val] ...) -> game
	(apply (const game-in) (cat (list room :yaw +double_pi :machines '()) vals)))
(defun heard? (g kind)
	; (heard? g kind) -> :nil | :t
	(if (find kind (get :heard g)) :t))

(defq start (fresh) z (get :z start) ahead (input-make :forward 1))
(defun gone (in &rest vals)
	; (gone in [key val] ...) -> metres
	;how far half a second of it takes the runner
	(defq g (play (apply (const fresh) vals) +double_1/2 in))
	(flat-dist (get :x g) (get :z g) (get :x start) (get :z start)))
(assert-true "forward is the way it faces" (> (get :z (play (fresh) +double_1/2 ahead)) (+ z +double_1)))
(assert-true "a walk is 3.6 metres a second" (close? (gone ahead) (dbl 1.8) (dbl 0.05)))
(assert-true "both ways at once no faster" (close? (gone (input-make :forward 1 :strafe 1)) (dbl 1.8) (dbl 0.05)))
(assert-true "sprinting is the quickest, then walking, aiming, crouching"
	(> (gone (input-make :forward 1 :sprint :t)) (gone ahead)
		(gone (input-make :forward 1 :aim :t)) (gone (input-make :forward 1 :crouch :t))))
(assert-true "deep water drags" (< (gone ahead :flood (dbl 1.2)) (gone ahead)))
(assert-true "a step is heard" (heard? (play (fresh) +double_1 ahead) :footstep))
(assert-true "and in water a splash" (heard? (play (fresh :flood (dbl 0.3)) +double_1 ahead) :footstep_water))
(defq g (play (fresh) +double_1 (input-make :mouse_y -40)))
(assert-eq "an eye does not go over backward" (dbl 1.4) (get :pitch g))
(game-step (defq g (fresh)) tick (input-make :mouse_x 400))
(assert-true "the mouse turns it" (close? (get :yaw g) (+ +double_pi +double_1)))

;up and down
(defq g (fresh))
(game-step g tick (input-make :jump :t))
(assert-true "a jump" (and (event? g :jump) (> (get :feet g) +double_0)))
(play g +double_1 none)
(assert-list-eq "is come down from" (list +double_0 +double_0) (list (get :feet g) (get :rise g)))
(assert-true "and heard" (heard? g :land))
(assert-eq "crouched the eye is lower" +double_1 (get :stance (play (fresh) +double_1 (input-make :crouch :t))))
(assert-eq "no jump from a crouch" +double_0 (get :feet (play (fresh) (dbl 0.1) (input-make :crouch :t :jump :t))))

;the controls
(bind '(px pz) (get :panel room))
(bind '(vx vz) (get :valve room))
(bind '(ex ez) (get :exit room))
(defq work (input-make :interact :t))
(assert-eq "nothing in reach" :nil (panel-of (fresh)))
(assert-eq "the main control" :gate (panel-of (fresh :x px :z pz)))
(assert-eq "a valve" :valve_fill (panel-of (fresh :x vx :z vz)))
(assert-eq "turned, the other way" :valve_drain (panel-of (fresh :x vx :z vz :lock_filling :t)))
(defq g (play (fresh :x px :z pz) tick work))
(assert-list-eq "it opens the gate and runs the pumps" '(:t :t :t :t)
	(list (get :gate_open g) (heard? g :gate) (heard? g :drain) (heard? g :checkpoint)))
(assert-eq "then is charging" :pumps_charging (panel-of g))
(def g :pump_cooldown +double_0)
(assert-eq "then can be run again" :pumps (panel-of g))
(defq g (play (fresh :x vx :z vz) tick work))
(assert-true "a valve fills a lock" (get :lock_filling g))
(defun at-exit (&rest vals)
	; (at-exit [key val] ...) -> game
	(apply (const fresh) (cat (list :x ex :z ez :gate_open :t) vals)))
(assert-eq "the hatch is held by the machines" :hatch_sealed (panel-of (at-exit :machines (list (machine-make :crawler px pz)))))
(assert-eq "else the way out" :evacuation (panel-of (at-exit)))
(assert-eq "not with the gate shut" :nil (panel-of (at-exit :gate_open :nil)))
(defq g (play (at-exit) tick work))
(assert-list-eq "the last hatch of a mission wins it" '(:won :t) (list (get :status g) (heard? g :victory)))
(defq time (get :time g))
(assert-eq "and the game is over" time (get :time (play g +double_1 ahead)))

;breakers first
(defq room (room-of '("#######" "#  X  #" "###G###" "# KPK #" "#  S  #" "#######")) g (fresh))
(bind '((ax az &ignore) &ignore) (get :breakers room))
(bind '(px pz) (get :panel room))
(assert-eq "with breakers to reset the control is locked" :gate_locked (panel-of (fresh :breakers 1 :x px :z pz)))
(def g :x ax :z az)
(assert-eq "a breaker" :breaker (panel-of g))
(play g tick work)
(assert-eq "reset" 1 (get :breakers g))
(assert-eq "holds up no pumps" +double_0 (get :pump_cooldown g))

;the last stand
(defq room (room-of '("#######" "#  X  #" "###G###" "#  P  #" "#  S q#" "#######"))
	g (fresh :finale :defend :gate_open :t))
(assert-true "the way out is sealed" (finale-locked? g))
(play g tick none)
(assert-eq "with none left the purge" :purge (get :finale g))
(play g (dbl 6.1) none)
(assert-list-eq "then those held back" '(:reserve 1) (list (get :finale g) (length (get :machines g))))
(assert-eq "the reserves themselves are kept" 1 (length (get :reserves room)))
(def g :machines '() :status :playing :health 100)
(play g tick none)
(assert-list-eq "then it is over" '(:ready :nil) (list (get :finale g) (finale-locked? g)))

;a hull mends in the calm, a shove dies away
(assert-true "a hull mends" (> (get :health (play (fresh :health 50 :calm_time +double_6) +double_1 none)) 60))
(assert-eq "not in a fight" 50 (get :health (play (fresh :health 50) +double_1 none)))
(defq g (play (fresh :push_x +double_4) (dbl 0.3) none))
(assert-true "a shove carries the runner, less and less"
	(and (> (get :x g) (first (get :start room))) (< (get :push_x g) +double_4)))

;out through a hatch into the next sector
(setq *missions* real)
(defq g (mission-begin 0))
(bind '(ex ez) (get :exit (game-sector g)))
(def g :machines '() :gate_open :t :x ex :z ez)
(game-step g tick work)
(assert-eq "a hatch is gone through" +double_0 (get :transit g))
(assert-eq "nothing else can be done" :nil (panel-of g))
(play g +double_1 none)
(assert-true "the picture goes" (> (transit-fade g) (dbl 0.3)))
(play g (dbl 0.7) none)
(assert-list-eq "and it is the next" '(1 :nil) (list (get :sector g) (get :transit g)))
(assert-true "with a checkpoint" (get :kept g))
(assert-true "the picture coming back" (> (transit-fade g) +double_0))

;a crew's log
(assert-true "a terminal somewhere has a log to be read" (some (lambda (index)
		(defq g (sector-skip (mission-begin 0) index))
		(when (defq at (get :terminal (game-sector g)))
			(def g :x (first at) :z (second at) :feet (ground-at g (first at) (second at)))
			(nempty? (terminal-log g))))
	'(0 1 2 3 4 5)))
(assert-eq "not from afar" :nil (terminal-log (mission-begin 0)))
