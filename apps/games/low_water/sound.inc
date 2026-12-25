;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What Low Water sounds of but its score, from the mixer of Anthony Green's
; audio.lisp: what happened in the game's last step, and in the menus, each
; a recording of a few, sounds/, from where it was, (sounds-play), and what
; goes on, the last stand's rig and a main that has burst, (sounds-keep).
; (state-of) is the game as the score is to hear of it, score.inc.
;
; What loads a file and plays it is given, (sounds-make), the audio
; service's own, service/audio/app.inc, or a test's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq *sound_root* (path-to-file))

(import "./session.inc")
(import "./hunt.inc")
(import "./water.inc")
(import "./score.inc")

;module
(env-push)

(enums +heard 0
	(enum kind count gain pitch jitter warning))

;each sound: how many recordings there are of it, as loud as it is, how far
;its pitch strays, up or down, how much quieter it may be, by luck, and of
;one that warns, how long it does, the music down for it
(defq *effects* (dbls '(
		(:shot 3 0.95 0.03 0.12) (:carbine_shot 3 0.9 0.03 0.12) (:scatter_shot 2 1.0 0.02 0.12)
		(:harpoon_shot 3 0.95 0.03 0.12) (:reload 2 0.85 0.015 0.12) (:dry_fire 3 0.8 0.03 0.12)
		(:switch 2 0.8 0.02 0.12) (:damage 3 1.0 0.03 0.12)
		(:footstep_concrete 4 0.75 0.05 0.25) (:footstep_metal 4 0.7 0.05 0.25) (:footstep_water 3 0.8 0.06 0.25)
		(:footstep_wade 4 0.8 0.06 0.25) (:jump 2 0.7 0.03 0.12) (:land 2 0.85 0.03 0.12)
		(:gate 1 1.0 0.0 0.12) (:hatch 1 1.0 0.0 0.12) (:breaker 1 1.0 0.02 0.12) (:pickup 1 0.8 0.0 0.0)
		(:surge 3 0.8 0.05 0.15) (:drain 1 0.9 0.0 0.12) (:flood 1 0.9 0.0 0.12) (:flood_alarm 1 0.9 0.0 0.0)
		(:wave_warning 1 1.0 0.0 0.0) (:wave 2 1.0 0.04 0.12) (:wave_hit 2 1.0 0.04 0.12) (:thunder 2 0.75 0.06 0.12)
		(:checkpoint 1 0.8 0.0 0.0) (:ui_select 1 0.8 0.0 0.0) (:ui_move 1 0.7 0.01 0.0)
		(:warning 3 1.1 0.02 0.05 0.2) (:sentinel_warning 2 1.1 0.01 0.05 1.0) (:drone_warning 2 1.05 0.02 0.05 0.65)
		(:sentinel_fire 2 1.0 0.03 0.12) (:drone_fire 3 0.85 0.05 0.12) (:beam_cut 3 1.0 0.04 0.08)
		(:crawler_step 4 0.8 0.08 0.25) (:skitter_step 4 0.55 0.1 0.3) (:pounce 3 1.0 0.04 0.12) (:slam 2 1.0 0.04 0.12)
		(:eel_strike 3 0.95 0.05 0.12) (:emerge 2 0.95 0.05 0.12)
		(:hit 4 0.9 0.05 0.12) (:crit 3 0.85 0.04 0.12) (:impact 4 0.8 0.06 0.12) (:shield 3 0.85 0.05 0.12)
		(:machine_death 2 1.0 0.04 0.12) (:core_burst 2 1.0 0.04 0.12) (:rig_down 1 1.0 0.0 0.0)))
	;what goes on, by its file
	+loops ''("rig_hum" "rig_beam" "roar")
	;the themes whose floors are gratings, and the water waded, not splashed in
	+metal_floors (list quote (list +theme_filter +theme_surge)) +wade_deep (dbl 0.3)
	;how much of a sound the water leaves
	+sound_under (dbl 0.55))

(defun sound-file (name)
	; (sound-file name) -> path
	(cat *sound_root* "sounds/" name ".wav"))

(defun effect-name (kind)
	(slice (str kind) 1 -1))

(defun effect-files (effect)
	; (effect-files effect) -> (path ...)
	;the recordings of one of *effects*
	(map! (# (sound-file (cat (effect-name (elem-get effect +heard_kind)) "_" (str (inc (!)))))) '()
		0 (elem-get effect +heard_count)))

(defun sounds-make (loader play hold release)
	; (sounds-make loader play hold release) -> sounds
	;(loader path) -> :nil | sound, (play sound :volume v :pan p :pitch n),
	;(hold voice sound :volume v :pan p) -> voice and (release voice)
	(defq kinds (Fmap 61))
	(each (# (. kinds :insert (first %0) (list %0 (filter (const identity) (map loader (effect-files %0)))))) *effects*)
	(def (defq sounds (env 11)) :kinds kinds :play play :hold hold :release release :warned +double_0
		:loops (map (# (loader (sound-file %0))) +loops) :voices (map (lambda (&ignore) :nil) +loops))
	sounds)

(defun sounds-each (sounds fnc)
	; (sounds-each sounds fnc)
	;(fnc sound) of each there is, to be let go of
	(. (get :kinds sounds) :each (lambda (& (& handles)) (each fnc handles)))
	(each (# (if %0 (fnc %0))) (get :loops sounds)))

(defun place-heard (g x z)
	; (place-heard g x z) -> (volume pan)
	;how the runner hears what is at a place: fainter the further, a little
	;more so from behind, and from its side
	(dbls (defq dx (- x (get :x g)) dz (- z (get :z g)) far (sqrt (+ (* dx dx) (* dz dz)))
			c (cos (get :yaw g)) s (sin (get :yaw g)) right (+ (* dx c) (* dz s)) front (- (* dx s) (* dz c))
			near (< far 0.05))
		(list (* (if (or near (>= front 0.0)) 1.0 (+ 1.0 (* 0.2 (/ front far)))) (/ 1.0 (+ 1.0 (* 0.16 far))))
			(if near 0.0 (* 0.85 (max -1.0 (min 1.0 (/ right far))))))))

(defun effect-of (g event)
	; (effect-of g event) -> kind
	;the sound of what happened in a game: a step's is the floor's, or the
	;water's, and the drones warn with a voice of their own
	(defq kind (first event))
	(case kind
		(:footstep (if (find (get :theme (game-sector g)) +metal_floors) :footstep_metal :footstep_concrete))
		(:footstep_water (if (> (get :flood g) +wade_deep) :footstep_wade kind))
		(:sentinel_warning
			(if (and (> (length event) 2) (some (# (and (eql (get :kind %0) :drone)
						(< (flat-dist (get :x %0) (get :z %0) (second event) (third event)) +double_2))) (get :machines g)))
				:drone_warning kind))
		(:t kind)))

(defun sound-play (sounds kind loud pan)
	; (sound-play sounds kind loud pan)
	;one of a kind's recordings, by luck, its pitch and how loud it is
	;strayed; nothing of a kind with none, a victory's is the score's
	(when (defq found (. (get :kinds sounds) :find kind))
		(bind '((& & gain pitch jitter &optional warning) handles) found)
		(if warning (def sounds :warned (max warning (get :warned sounds))))
		(defq luck (lambda (most) (* most (/ (n2d (random 1001)) (dbl 1000)))))
		(and (nempty? handles) (> loud +double_0)
			((get :play sounds) (elem-get handles (random (length handles)))
				:volume (* loud gain (- +double_1 (luck jitter))) :pan pan
				:pitch (+ +double_1 (- (luck (* +double_2 pitch)) pitch))))))

(defun sounds-play (sounds g loud)
	; (sounds-play sounds g loud)
	;what happened in a game's last step, by one as loud as loud, fainter
	;with their head under
	(if (head-under? g) (setq loud (* loud +sound_under)))
	(defq hatch (event? g :hatch))
	(each (lambda (event)
			;the gate that goes with a hatch is not heard for it
			(unless (and hatch (eql (first event) :gate))
				(bind '(near pan) (if (> (length event) 2) (place-heard g (second event) (third event)) (list +double_1 +double_0)))
				(sound-play sounds (effect-of g event) (* loud near) pan)))
		(get :events g)))

(defun beam-near (g rig)
	; (beam-near g rig) -> 0 to 1
	;how nearly a beam of the rig's points at the runner
	(defq bearing (heading (- (get :x g) (get :x rig)) (- (get :z g) (get :z rig))))
	(reduce (lambda (most angle)
		(defq off (/ (turn-wrap (- angle bearing)) (dbl 0.45)))
		(max most (exp (neg (* off off))))) (rig-beams rig) +double_0))

(defun loops-of (g)
	; (loops-of g) -> ((volume pan) ...)
	;how what goes on is heard, each of +loops: the rig's hum and the whine
	;of its beam, loudest as it goes by, and the main's roar as it pours
	(defq rig (some (# (and (eql (get :kind %0) :rig) (machine-alive? %0) %0)) (get :machines g))
		burst (sector-piece (game-sector g) :burst_main) hush (list +double_0 +double_0))
	(dbls (cat
		(if rig
			(progn
				(bind '(loud pan) (place-heard g (get :x rig) (get :z rig)))
				(list (list (* 0.35 loud) pan) (list (* 0.65 loud (+ 0.06 (* 0.94 (beam-near g rig)))) pan)))
			(list hush hush))
		(list (if burst
			(progn
				(bind '(loud pan) (place-heard g (second burst) (third burst)))
				(list (* 0.5 loud (burst-flow g)) pan))
			hush)))))

(defun sounds-keep (sounds g loud)
	; (sounds-keep sounds g loud)
	;what goes on in a game kept going, as it is heard now, or if g is :nil,
	;none is played, let go
	(defq loops (if g (loops-of g) (map (lambda (&ignore) (list +double_0 +double_0)) +loops)) voices (get :voices sounds))
	(each (lambda (sound voice (near pan))
			(cond
				((and sound (> (* near loud) (dbl 0.001)))
					(elem-set voices (!) ((get :hold sounds) voice sound :volume (* near loud) :pan pan)))
				(voice ((get :release sounds) voice) (elem-set voices (!) :nil))))
		(get :loops sounds) voices loops))

(defun loud-of (level)
	; (loud-of level) -> 0 to 1
	;a setting of 0 to 10 as it is heard
	(* (setq level (/ (n2d level) +double_10)) level))

(defun state-of (sounds s dt)
	; (state-of sounds s dt) -> state
	;how a session is for the score to hear, (score-state), so many seconds
	;on from when it was last asked
	(count-down sounds dt :warned)
	(defq progress (get :progress s) g (get :game s) cue (score-of s) state (score-state cue
		:music (loud-of (. progress :find :music)) :effects (loud-of (. progress :find :effects))))
	(unless (or (menu? s) (not g))
		(def state :mission (get :mission g) :theme (get :theme (game-sector g)) :intensity (get :intensity g)
			:boss (and (eql (get :status g) :playing) (last-sector? g))
			:under (head-under? g) :drowning (get :drowning g) :warning (> (get :warned sounds) +double_0)))
	state)

;module
(export-symbols '(*effects* +loops sound-file effect-files sounds-make sounds-each place-heard effect-of sound-play sounds-play
	loops-of sounds-keep loud-of state-of))
(env-pop)
