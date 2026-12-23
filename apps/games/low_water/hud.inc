;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, what is written over the picture as it is played, from Anthony
; Green's hud.lisp: where to go and what to do, the crosshair, where the
; threats are, the hull, the water, the rounds, and what is said to the
; runner, (hud-draw).
;
; All of it is rectangles and letters, an instance of hud_vertex.shader's
; each, 10 numbers, put on *ink* by (rect) (wash) (panel) and (text). They
; and all that write are given places in whole pixels from the top left,
; colours a list of three, and are of the page they are on, (page-new): its
; size, *wide* by *high*, and *unit*, the pixels of a letter's dot.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./look.inc")
(import "./game.inc")

(defq +white (list quote (dbls '(0.93 0.96 0.98))) +teal (list quote (dbls '(0.32 0.96 0.80)))
	+amber (list quote (dbls '(1.0 0.72 0.26))) +red (list quote (dbls '(1.0 0.27 0.22)))
	+dim (list quote (dbls '(0.55 0.63 0.68))) +blue (list quote (dbls '(0.36 0.72 0.98)))
	+black (list quote (dbls '(0.0 0.0 0.0))) +slate (list quote (dbls '(0.12 0.16 0.18)))
	+night (list quote (dbls '(0.0 0.01 0.02))))

(defmacro page-new (w h)
	; (page-new w h)
	;a new page of a size to write on, in the function that asks
	`(defq *ink* (doubles) *wide* ,w *high* ,h *unit* (max 1 (min (/ (+ ,h 165) 330) (/ (+ ,w 280) 560)))))

;numbers of a rectangle or a letter, the last how many are before it
(defq +ink_size 11)

;module
(env-push)

;the dots of each letter as its two numbers, and those of a plain
;rectangle; a letter's width with the gap after it, in dots, and its height
(defq *letters* (scatter (Fmap 61))
	+all_top (n2d 0xfffff) +all_low (n2d 0x7fff) +letter 6 +tall 7)

(each (lambda (rows key)
		(defq pack (lambda (rows) (n2d (rreduce (# (+ (* %0 32) %1)) rows 0))))
		(. *letters* :insert key (list (pack (slice rows 0 4)) (pack (slice rows 4 7)))))
	+glyphs +glyph_chars)

(defun rect (x y w h ink &optional alpha)
	; (rect x y w h ink [alpha])
	(bind '(r g b) ink)
	(push *ink* (n2d x) (n2d y) (n2d w) (n2d h) r g b (ifn alpha +double_1) +all_top +all_low (n2d (length *ink*))))

(defun wash (y h ink alpha up)
	; (wash y h ink alpha up)
	;a band of the page that fades out upward, or downward if up is :nil
	(rect 0 y *wide* h ink (if up (+ +double_1 alpha) (neg alpha))))

(defun panel (x y w h &optional alpha)
	; (panel x y w h [alpha])
	;the dark plate that words are written on
	(rect x y w h (const (list quote (dbls '(0.015 0.035 0.045)))) (dbls (* 0.9 (ifn alpha 0.62)))))

(defun text-wide (words size)
	; (text-wide words size) -> pixels
	(max 0 (* size (dec (* +letter (length words))))))

(defun letters (x y size words ink alpha)
	;each letter a rectangle of its own, none for a space
	(bind '(r g b) ink)
	(defq step (n2d (* size +letter)) w (n2d (* size 5)) h (n2d (* size +tall)) x (n2d x) y (n2d y))
	(each (lambda (letter)
			(when (defq dots (. *letters* :find letter))
				(push *ink* x y w h r g b alpha (first dots) (second dots) (n2d (length *ink*))))
			(setq x (+ x step)))
		words))

(defun text (x y size words ink &optional alpha plain)
	; (text x y size words ink [alpha plain])
	;words by their top left, a shadow under them unless plain
	(setd alpha +double_1)
	(defq off (max 1 (/ size 2)))
	(unless plain (letters (+ x off) (+ y off) size words +black (* alpha (dbl 0.6))))
	(letters x y size words ink alpha))

(defun text-right (x y size words ink &optional alpha)
	; (text-right x y size words ink [alpha])
	;words that end at x
	(text (- x (text-wide words size)) y size words ink alpha))

(defun text-middle (y size words ink &optional alpha)
	; (text-middle y size words ink [alpha])
	;words across the middle of the page
	(text (/ (- *wide* (text-wide words size)) 2) y size words ink alpha))

(defun text-glow (x y size words ink alpha)
	; (text-glow x y size words ink alpha)
	;large words with a soft light round them
	(dbls (each (lambda ((dx dy a)) (letters (+ x dx) (+ y dy) size words ink (* a alpha)))
			'((-2 0 0.10) (2 0 0.10) (0 -2 0.10) (0 2 0.10) (-4 0 0.05) (4 0 0.05) (0 -4 0.05) (0 4 0.05))))
	(text x y size words ink alpha))

(defun beat (time rate)
	; (beat time rate) -> 0.1 to 1
	;how bright a thing that blinks is now
	(dbls (+ 0.55 (* 0.45 (sin (* rate time))))))

(defun stack (y lines)
	; (stack y ((size words ink alpha plate) ...)) -> y
	;lines one under another across the middle on the one plate, plate how
	;dark each has it, so one that blinks does not blink the plate; and
	;where what is under them goes
	(cond
		((empty? lines) y)
		(:t (defq pad (* 3 *unit*) w (reduce (# (max %0 (text-wide (second %1) (first %1)))) lines 0)
				h (- (reduce (# (+ %0 (* +tall (first %1)) pad)) lines 0) pad) at y)
			(panel (- (/ (- *wide* w) 2) pad) (- y pad) (+ w pad pad) (+ h pad pad)
				(* (dbl 0.62) (reduce (# (max %0 (elem-get %1 4))) lines +double_0)))
			(each (lambda ((size words ink alpha &ignore))
					(text-middle at size words ink alpha)
					(setq at (+ at (* +tall size) pad)))
				lines)
			(+ y h pad pad))))

(defun objective-of (g)
	; (objective-of g) -> str
	;what the runner is to do now
	(defq s (game-sector g) left (threats g))
	(case (get :finale g)
		(:defend (if (> left 0) "CLEAR THE CONTROL DECK" "REACH THE RELAY"))
		(:purge "SURGE PURGE - RELOAD AND PREPARE")
		(:reserve "CLEAR THE RESERVE MACHINES")
		(:ready "OPEN THE EVACUATION CHANNEL")
		(:t (cond
				((and (get :gate_open g) (> left 0)) (cat "CLEAR THE MACHINES  -  " (str left) " LEFT"))
				((get :gate_open g) (get :approach s))
				((>= (get :breakers g) (length (get :breakers s))) (get :objective s))
				((= (get :breakers g) 0) "RESET THE WEST BREAKER")
				("RESET THE EAST BREAKER")))))

(defun prompt-of (g)
	; (prompt-of g) -> :nil | (words use)
	;what the control at the runner's hands would do, and can it be used
	(case (panel-of g)
		(:gate (list (slice (get :prompt (game-sector g)) 3 -1) :t))
		(:breaker '("RESET BREAKER" :t))
		(:pumps '("RUN THE PUMPS" :t))
		(:valve_fill '("FLOOD THE LOCK" :t))
		(:valve_drain '("DRAIN THE LOCK" :t))
		(:hatch_sealed (list (cat "HATCH HELD BY MACHINES  -  " (str (threats g)) " LEFT") :nil))
		(:pumps_charging (list (cat "PUMPS RECHARGING  " (str (inc (n2i (get :pump_cooldown g))))) :nil))
		(:pumps_locked '("PUMPS OVERRIDDEN BY THE PURGE" :nil))
		(:gate_locked '("RESET BOTH BREAKERS FIRST" :nil))
		(:evacuation (list (if (last-sector? g) (get :final_prompt (game-mission g)) "ENTER NEXT SECTOR") :t))
		(:sealed (list (if (eql (get :finale g) :purge) "WAIT FOR THE PURGE" "CONTROL LOCKED DURING ALERT") :nil))
		(:t :nil)))

(defun marks (cx cy from to size ink alpha)
	;an X round the crosshair, its arms from so far out to so far
	(for from to
		(defq i (!) back (neg (dec size)))
		(each (lambda ((dx dy)) (rect (+ cx dx) (+ cy dy) size size ink alpha))
			(list (list i i) (list (- back i) i) (list i (- back i)) (list (- back i) (- back i))))))

(defun crosshair (g)
	;closer as it is aimed, thrown open by a shot, a mark when it hits, a
	;gold one on a weak point, and a red one that flies out for a kill
	(dbls (defq cx (/ *wide* 2) cy (/ *high* 2) aim (get :aim g) hit (get :hit_time g) crit (get :crit_time g) kill (get :kill_time g)
			gap (n2i (+ 4.5 (* 7.0 (- 1.0 aim)) (* 40.0 (get :flash_time g)) (if (eql (get :weapon g) :scatter) 8.0 0.0)))
			alpha (- 0.9 (* 0.55 aim)) ink (if (> hit 0.0) +red +white))
		(each (lambda ((x y w h)) (rect (+ cx x) (+ cy y) w h ink alpha))
			(list '(-1 -1 2 2) (list gap 0 8 1) (list (- 0 gap 8) 0 8 1) (list 0 gap 1 8) (list 0 (- 0 gap 8) 1 8)))
		(cond
			((and (> hit 0.0) (> crit 0.0)) (marks cx cy 6 18 3 +amber (min 1.0 (/ crit 0.12))))
			((> hit 0.0) (marks cx cy 6 13 2 +white (min 1.0 (/ hit 0.12)))))
		(when (> kill 0.0)
			(defq k (/ kill 0.4) near (n2i (+ 10.0 (* 14.0 (- 1.0 k)))))
			(marks cx cy near (+ near 11) 3 +red k))))

(defun chevron (g x z ink alpha out)
	;a mark on a ring round the crosshair, toward a place of the world
	(dbls (defq turn (- (heading (- x (get :x g)) (- z (get :z g))) (get :yaw g)))
		(each (lambda (i)
				(defq a (+ turn (* 0.06 i)) r (- out (* 3.0 (abs i))))
				(rect (- (+ (/ *wide* 2) (n2i (* r (sin a)))) 3) (- (/ *high* 2) (n2i (* r (cos a))) 3) 6 6 ink
					(* alpha (- 1.0 (* 0.15 (abs i))))))
			'(-2.0 -1.0 0.0 1.0 2.0))))

(defun threat-marks (g)
	;the way to the last machines that hold the hatch, to one about to
	;strike or close by, to where a hit came from and to a wave
	(dbls (defq left (threats g) x (get :x g) z (get :z g))
		(if (get :gate_open g) (each (lambda (m)
				(defq mx (get :x m) mz (get :z m) far (flat-dist mx mz x z))
				(and (<= left 2) (nql (get :kind m) :eel)
					(chevron g mx mz +teal (+ 0.35 (* 0.2 (sin (* 3.0 (get :time g))))) 120.0))
				(cond
					((or (get :charging m) (eql (get :mode m) :windup)) (chevron g mx mz +red 0.95 70.0))
					((and (find (get :kind m) '(:crawler :skitter)) (< far 8.0))
						(chevron g mx mz +amber (* 0.8 (- 1.0 (/ far 8.0))) 80.0))))
			(filter (# (machine-active? g %0)) (get :machines g))))
		(if (> (get :damage_time g) 0.0)
			(chevron g (get :damage_x g) (get :damage_z g) +red (min 1.0 (get :damage_time g)) 110.0))
		(if (wave-coming? g)
			(chevron g (- x (* 100.0 (get :wave_dir g))) z +blue (beat (get :time g) 12.0) 95.0))))

(defun flood-critical? (g)
	;is it time the runner was told to run the pumps
	(and (> (get :flood g) (dbl 0.9)) (= (get :pumping g) +double_0) (get :gate_open g) (get :pumps (game-mission g))
		(= (get :pump_cooldown g) +double_0) (eql (get :status g) :playing) (nql (get :finale g) :purge)))

(defun tenths (val)
	;a number to one place
	(defq n (n2i (+ (* val (dbl 10)) +double_1/2)))
	(cat (str (/ n 10)) "." (str (% n 10))))

(defun water-draw (g)
	;how deep it is and what it is doing, and how near it is to the chin
	(dbls (defq flood (get :flood g) x 24 u *unit* low (- *high* 24 (* 17 u) 18) pumping (> (get :pumping g) 0.0) under (head-under? g)
			w (+ (text-wide "WATER 0.0M" u) (text-wide "DROWNING" u) (* 6 u)) danger (or under (> flood 0.9))
			ink (cond (pumping +teal) (danger +red) (+blue)) pulse (if (and danger (not pumping)) (beat (get :time g) 9.0) 1.0)
			bar (- low (* 3 u)))
		(panel (- x 10) (- low (* 13 u)) (+ w 20) (+ (* 13 u) 6))
		(text x (- low (* 11 u)) u (cat "WATER " (tenths flood) "M") +dim 0.9)
		(text-right (+ x w) (- low (* 11 u)) u
			(cond (under "DROWNING") (pumping "PUMPING") ((> (get :surge_rise g) 0.0) "SURGE") ("RISING")) ink pulse)
		(rect x bar w (* 2 u) +slate 0.8)
		(rect x bar (n2i (* (n2d w) (min 1.0 (/ flood 1.4)))) (* 2 u) ink (* 0.95 pulse))
		(rect (+ x (/ w 2)) (- bar u) 1 (* 4 u) +dim 0.8)
		(rect (+ x w -1) (- bar u) 2 (* 4 u) +red 0.8)))

(defun drowning-draw (g)
	(when (head-under? g)
		(dbls (defq k (min 1.0 (* 3.0 (get :drowning g))))
			(rect 0 0 *wide* *high* (const (list quote (dbls '(0.03 0.16 0.18)))) (* 0.72 k))
			(text-middle (/ *high* 3) (* 2 *unit*) "DROWNING" +red (* k (beat (get :time g) 7.0))))))

(defun hull-draw (g)
	(dbls (defq health (max 0 (get :health g)) x 24 u *unit* low (- *high* 24) step (* 8 u) weak (< health 35)
			ink (if weak +red +teal) pulse (if weak (+ 0.6 (* 0.4 (sin (* 8.0 (get :time g))))) 1.0))
		(panel (- x 10) (- low (* 17 u)) (+ (* 10 step) (* 16 u) 20) (+ (* 17 u) 10))
		(text x (- low (* 15 u)) u "INTEGRITY" +dim 0.9)
		(text-right (+ x (* 10 step) (* 20 u)) (- low (* 6 u) 2) u (str health) ink pulse)
		(times 10
			(defq at (+ x (* step (!))) full (max 0 (min 10 (- health (* 10 (!))))))
			(rect at (- low (* 4 u)) (* 7 u) (* 4 u) +slate 0.8)
			(if (> full 0) (rect at (- low (* 4 u)) (/ (* 7 u full) 10) (* 4 u) ink pulse)))))

(defun reload-draw (g rounds spare)
	;how far on a reload is, or that one is wanted
	(dbls (defq u *unit* reload (get :reload_time g) w (* 60 u) x (/ (- *wide* w) 2) y (+ (/ *high* 2) (* 22 u)))
		(cond
			((> reload 0.0)
				(text-middle (- y (* 10 u)) u "RELOADING" +amber 0.9)
				(rect x y w (max 2 u) +slate 0.8)
				(rect x y (n2i (* (n2d w) (- 1.0 (min 1.0 (/ reload (arm-reload g (get :weapon g))))))) (max 2 u) +amber 0.95))
			((= rounds 0)
				(text-middle (+ (/ *high* 2) (* 14 u)) u (if (eql spare 0) "NO RESERVE  -  PRESS 1" "R  RELOAD") +red
					(beat (get :time g) 10.0))))))

(defun rounds-draw (g)
	;the weapon, what is loaded, a pip each, and what is in reserve
	(dbls (defq weapon (get :weapon g) rounds (loaded g) holds (arm-holds g weapon) spare (reserve g weapon) u *unit* big (* 2 u) pip (inc u)
			label (case weapon (:sidearm "SIDEARM") (:carbine "BURST CARBINE") (:scatter "SCATTERGUN") (:t "HARPOON GUN"))
			count (cat (if (< rounds 10) "0" "") (str rounds)) words (cond ((not spare) "") ((= spare 0) "EMPTY") ((str spare)))
			column (if spare (+ (* 6 u) (max (text-wide "RESERVE" u) (text-wide words u))) 0)
			w (max (+ (text-wide count big) column) (text-wide label u) (* holds (+ pip 2)))
			right (- *wide* 24) low (- *high* 24) pips (- low (* 2 pip)) top (- pips (* 16 u)) name (- top (* 10 u)))
		(panel (- right w 10) (- name 8) (+ w 20) (+ (- low name) 10))
		(text-right right name u label +dim 0.9)
		(text (- right w) top big count (if (= rounds 0) +red +white))
		(when spare
			(defq x (- right (- column (* 6 u))))
			(rect (- x (* 3 u)) top 1 (* 14 u) +dim 0.5)
			(text x top u "RESERVE" +dim 0.8)
			(text x (+ top (* 8 u)) u words (if (= spare 0) +red +white)))
		(times holds (rect (- right (* (inc (!)) (+ pip 2)) -2) pips pip (* 2 pip) (if (< (!) rounds) +amber +slate) 0.9))
		(reload-draw g rounds spare)))

(defun objective-draw (g)
	(dbls (defq s (game-sector g) u *unit* x 24 y 22 words (objective-of g) h (+ (* 20 u) 10)
			head (cat "SECTOR " (str (inc (get :sector g))) "/" (str (length (get :sectors (game-mission g)))) "  " (get :label s))
			w (max (text-wide head u) (text-wide words u)))
		(panel (- x 10) (- y 8) (+ w 22) h)
		(rect (- x 10) (- y 8) (max 3 u) h +teal)
		(text (+ x 2) y u head +dim 0.9)
		(text (+ x 2) (+ y (* 10 u)) u words +white)
		(if (eql (get :finale g) :purge)
			(rect (+ x 2) (+ y (* 18 u)) (n2i (* (n2d w) (max 0.0 (/ (get :purge_time g) 6.0)))) (max 2 (/ u 2)) +amber))))

(defun prompt-draw (g y)
	; -> y
	;what the control would do, by its key, and where what is under it goes
	(cond
		((defq prompt (prompt-of g))
			(bind '(words use) prompt)
			(dbls (defq u *unit* key (* 9 u) w (+ (text-wide words u) (if use (+ key (* 3 u)) 0)) x (/ (- *wide* w) 2))
				(panel (- x 12) (- y 8) (+ w 24) (+ (* 7 u) 16) 0.75)
				(when use
					(rect x (- y 3) key (+ (* 7 u) 6) +amber 0.95)
					(text (+ x (* 2 u)) y u "E" +black 1.0 :t)
					(setq x (+ x key (* 3 u))))
				(text x y u words (if use +white +amber))
				(+ y (* 7 u) 16)))
		(y)))

(defun log-draw (g y)
	(when (defq lines (terminal-log g))
		(dbls (defq u *unit* w (+ (reduce (# (max %0 (text-wide %1 u))) lines 0) (* 12 u)) x (/ (- *wide* w) 2))
			(panel x y w (+ (* 10 u (inc (length lines))) (* 8 u)) 0.8)
			(text (+ x (* 6 u)) (+ y (* 4 u)) u "CREW LOG" +teal 0.95)
			(each (# (text (+ x (* 6 u)) (+ y (* u (+ 14 (* 10 (!))))) u %0 +white 0.9)) lines))))

(defun messages-of (g)
	; (messages-of g) -> ((size words ink alpha plate) ...)
	;what is said over the crosshair, the most urgent alone: a wave, the
	;flood, then the sector come to, a notice, and that it is saved
	(dbls (defq u *unit* time (get :time g) in (get :sector_time g) notice (get :notice_time g) saved (get :saved_time g)
			say (lambda (size words ink alpha) (list size words ink alpha alpha))
			note (if (> notice 0.0) (list (say u (get :notice g) +amber (min 1.0 notice))) '()))
		(cond
			((wave-coming? g) (list (list (* 2 u) "WAVE INCOMING  -  TAKE COVER" +blue (beat time 12.0) 1.0)))
			((flood-critical? g) (list (list u "FLOOD CRITICAL  -  RUN THE PUMPS" +red (beat time 9.0) 1.0)))
			((and (< in 4.0) (eql (get :status g) :playing))
				(defq alpha (min 1.0 (- 4.0 in) (* 2.0 in)))
				(cat (list (say u (cat "SECTOR " (str (inc (get :sector g)))) +teal alpha)
					(say (* 2 u) (get :label (game-sector g)) +white alpha)) note))
			((nempty? note) note)
			((> saved 0.0) (list (say u "CHECKPOINT SAVED" +teal (min 1.0 saved))))
			('()))))

(defun rig-bar (g)
	;the rig's three cores, across the top
	(and (get :gate_open g) (defq rig (some (# (and (eql (get :kind %0) :rig) (machine-alive? %0) %0)) (get :machines g)))
		(dbls (defq u *unit* w (* 6 u 34) x (/ (- *wide* w) 2) y (* 34 u) part (/ (- w (* 4 u)) 3))
			(panel (- x 8) (- y 6) (+ w 16) (* 18 u) 0.7)
			(text-middle y u "MAINTENANCE RIG  -  COOLANT CORES" +red 0.95)
			(each (lambda (health)
					(defq at (+ x (* (!) (+ part (* 2 u)))))
					(rect at (+ y (* 10 u)) part (* 3 u) +slate 0.9)
					(rect at (+ y (* 10 u)) (/ (* part health) 6) (* 3 u) +amber 0.95))
				(get :cores rig)))))

(defun hud-draw (g)
	; (hud-draw g)
	;all that is written over a game
	(defq playing (eql (get :status g) :playing) u *unit* y (+ (/ *high* 2) (* 30 u)))
	(drowning-draw g)
	(when playing
		(crosshair g)
		(threat-marks g)
		(rig-bar g)
		(setq y (prompt-draw g y)))
	(if (> (get :pickup_time g) +double_0)
		(setq y (stack (+ y (* 3 u)) (list (list u (get :pickup_text g) +teal (defq alpha (min +double_1 (* +double_2 (get :pickup_time g)))) alpha)))))
	(if playing (log-draw g (+ y (* 3 u))))
	(objective-draw g)
	(water-draw g)
	(hull-draw g)
	(rounds-draw g)
	(stack (/ *high* 5) (messages-of g)))

;module
(export-symbols '(*letters* rect wash panel text-wide text text-right text-middle text-glow beat objective-of prompt-of messages-of hud-draw))
(env-pop)
