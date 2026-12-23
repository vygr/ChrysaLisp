;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;a runner who plays by themselves, Green's own smoke test's: along a
;sector's routes, at whatever machine is in sight, back to the pumps when
;the water is high, and after the last of them, wherever it is
(import "tests/apps/games/low_water/rooms.inc")
(import "apps/games/low_water/game.inc")

(defq +pilot_step (dbl 0.04) +pilot_far (dbl 4.5))

(defun aim-point (g m)
	; (aim-point g m) -> (x y z)
	;where to put a round on it, for the rig the nearest living core
	(defq x (get :x m) z (get :z m) best :nil)
	(cond
		((eql (get :kind m) :rig)
			(each (# (when (> %0 0)
					(defq at (rig-core-place m (!)) far (flat-dist2 (first at) (third at) (get :x g) (get :z g)))
					(if (or (not best) (< far (first best))) (setq best (list far at)))))
				(get :cores m))
			(if best (second best) (list x +double_1 z)))
		(:t (list x (case (get :kind m) (:crawler (dbl 0.86)) (:sentinel (dbl 1.6)) (:skitter (dbl 0.3)) (:warden (dbl 1.1))
				(:t (get :lift m))) z))))

(defun shot-open? (g m)
	; (shot-open? g m) -> :nil | :t
	;would a round hurt it from here, not glance off a shield or the armour
	(cond
		((eql (get :kind m) :rig)
			(bind '(cx & cz) (aim-point g m))
			(bind '(x z) (list (get :x m) (get :z m)))
			(defq ox (- cx x) oz (- cz z) px (- (get :x g) x) pz (- (get :z g) z))
			(> (+ (* ox px) (* oz pz)) (* (dbl 0.6) (flat-dist cx cz x z) (flat-dist (get :x g) (get :z g) x z))))
		((eql (get :kind m) :warden) (or (eql (get :mode m) :vent) (not (front? m (get :x g) (get :z g)))))
		(:t :t)))

(defun round-place (g m)
	; (round-place g m) -> (x z)
	;where to be to have an open shot: behind a warden, out before a core
	(bind '(cx & cz) (aim-point g m))
	(bind '(x z yaw) (list (get :x m) (get :z m) (get :yaw m)))
	(cond
		((eql (get :kind m) :rig)
			(defq far (max (dbl 0.01) (flat-dist cx cz x z)))
			(list (+ x (* +pilot_far (/ (- cx x) far))) (+ z (* +pilot_far (/ (- cz z) far)))))
		((list (- x (* +double_3 (sin yaw))) (+ z (* +double_3 (cos yaw)))))))

(defun target-of (g)
	; (target-of g) -> :nil | machine
	;the nearest in sight, one that can be hurt before one that can not
	(defq best :nil least (dbl 100000) eye (eye-height g))
	(if (get :gate_open g)
		(each (lambda (m)
				(when (machine-active? g m)
					(bind '(ax ay az) (aim-point g m))
					(defq dx (- ax (get :x g)) dz (- az (get :z g)) far (flat-dist +double_0 +double_0 dx dz)
						score (+ (* far far) (if (shot-open? g m) +double_0 (dbl 400))))
					(and (< (dbl 0.31) far (dbl 13)) (< score least)
						(progn (defq from (doubles (get :x g) eye (get :z g))
								way (doubles (/ dx far) (/ (- ay eye) far) (/ dz far)))
							(not (line-meets g from way (- far (dbl 0.3)))))
						(setq best m least score))))
			(get :machines g)))
	best)

(defun beam-near? (g)
	; (beam-near? g) -> :nil | :t
	;is a beam of the rig about to come round to the runner
	(some (lambda (m)
			(and (eql (get :kind m) :rig) (machine-alive? m)
				(some (# (< +double_0 (turn-wrap (- (heading (- (get :x g) (get :x m)) (- (get :z g) (get :z m))) %0)) (dbl 0.32)))
					(rig-beams m))))
		(get :machines g)))

(defun toward (p g place)
	; (toward p g place) -> (x z)
	;the next step of the way there, by a route kept to for half a second, as
	;the machines do, or till it is somewhere else that is gone to
	(bind '(nav asked was) (list (get :nav p) (get :asked p) (get :place p)))
	(defq at (doubles (get :x g) (get :feet g) (get :z g)))
	(when (or (> (- (get :time g) asked) +double_1/2) (> (flat-dist (first place) (second place) (first was) (second was)) +double_1))
		(def p :asked (get :time g) :place place)
		(route-ask nav g at (doubles (first place) (ground-at g (first place) (second place)) (second place))))
	(bind '(x & z) (route-next nav at))
	(list x z))

(defun input-toward (g place far)
	; (input-toward g place far) -> (forward strafe)
	;the way to a place as the runner faces, of so much
	(defq dx (- (first place) (get :x g)) dz (- (second place) (get :z g)) w (max (dbl 0.01) (flat-dist +double_0 +double_0 dx dz))
		sx (sin (get :yaw g)) sz (neg (cos (get :yaw g))))
	(map (# (* far (/ %0 w))) (list (+ (* dx sx) (* dz sz)) (- (* dz sx) (* dx sz)))))

(defun pilot-make ()
	; (pilot-make) -> pilot
	(def (defq p (env 7)) :sector -1 :open :nil :route '() :nav (route-make :runner :t) :asked (dbl -1)
		:place (list +double_0 +double_0))
	p)

(defun rest? (route)
	(> (length route) 1))

(defun route-on (p)
	(def p :route (rest (get :route p))))

(defun pilot-route (p g)
	;the route it is on, of the sector and the gate shut or open, with the
	;points it has come to taken off
	;the first sector of all has none, straight for its control and its exit
	(defq s (game-sector g))
	(unless (and (= (get :sector p) (get :sector g)) (eql (get :open p) (get :gate_open g)))
		(def p :sector (get :sector g) :open (get :gate_open g))
		(bind '(way end) (if (get :gate_open g) '(:exit_route :exit) '(:panel_route :panel)))
		(if (empty? (get way s)) (def p :route (list (get end s))) (def p :route (get way s))))
	(while (and (> (length (defq route (get :route p))) 1)
			(nql (last (first route)) :use) (near? g (first (first route)) (second (first route)) (dbl 0.12)))
		(route-on p))
	(get :route p))

(defun pilot-goal (p g route target pump)
	;where to go: the pumps, the last machine about, or on along the route
	(defq next (first route) left (if (nor target (rest? route)) (some (# (if (machine-active? g %0) %0)) (get :machines g))))
	(cond
		(pump (toward p g (get :panel (game-sector g))))
		((and left (get :gate_open g) (or (> (threats g) 0) (finale-locked? g)))
			(toward p g (if (eql (get :kind left) :rig) (round-place g left) (list (get :x left) (get :z left)))))
		((near? g (first next) (second next) (dbl 1.5)) next)
		((toward p g next))))

(defun pilot-input (p g)
	; (pilot-input p g) -> input
	(defq route (pilot-route p g) next (first route) target (target-of g) panel (panel-of g)
		pump (and (> (get :flood g) (dbl 0.9)) (get :gate_open g) (= (get :pump_cooldown g) +double_0)
			(get :pumps (game-mission g)) (nql (get :finale g) :purge))
		here (and (eql (last next) :use) (near? g (first next) (second next) (dbl 0.7)))
		ready (and (not target) (or (eql panel :breaker) (and pump (eql panel :pumps))
			(and here (find panel '(:valve_fill :valve_drain))) (and (not (rest? route)) (find panel '(:gate :evacuation)))))
		open (and target (shot-open? g target)) goal (pilot-goal p g route target pump))
	(bind '(ax ay az) (if target (aim-point g target) (list (first goal) (eye-height g) (second goal))))
	(defq dx (- ax (get :x g)) dz (- az (get :z g)) far (flat-dist +double_0 +double_0 dx dz)
		yaw (if (> far (dbl 0.001)) (turn-wrap (- (heading dx dz) (get :yaw g))) +double_0)
		pitch (- (atan2 (- ay (eye-height g)) (max far (dbl 0.01))) (get :pitch g)))
	(bind '(forward strafe) (cond
		((and target (not open)) (input-toward g (toward p g (round-place g target)) +double_1))
		(target (list +double_0 (if (> (sin (* (dbl 2.2) (get :time g))) +double_0) +double_1 +double_-1)))
		(ready (list +double_0 +double_0))
		(:t (list (min +double_1 (/ far (* (dbl 3.6) +pilot_step))) +double_0))))
	(and here ready (route-on p))
	(input-make :forward forward :strafe strafe :mouse_x (* yaw (dbl 400)) :mouse_y (* pitch (dbl -400))
		:fire open :interact ready :reload (= (loaded g) 0) :jump (beam-near? g)))
