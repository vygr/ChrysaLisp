;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the guns of its mechs and tanks, units.inc: what each design
; fires, how hard that hits, and when it does.
;
; A scout has lasers alone, light ones, a shot at a time. A walker fires
; bolts as hard as the player's in short bursts, and a missile for every
; eight of them, half as hard as the player's. A brawler has the player's
; own bolts, in long bursts, and its missiles, as often, and a tank the
; pair of lasers on its turret. Only a brawler's missiles harm the city.
;
; One fires only as it sees the player and its guns are on it, a moment
; after it first does, so its beam gone the colour of its paint is a
; warning, and aims to be seen: most of its shots go close by in front,
; at a place on the line straight out from the player's eye the way it
; looks, its pitch too, so they cross its view from every side, and only
; a few at the player. Its barrel is turned to that place first, so a
; shot goes where it points.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./units.inc")
(import "./pilot.inc")
(import "lib/gpu/bolts.inc")

;a design's bolts, (*gun_bolts*), and its missiles, (*gun_missiles*)
(enums +gun_bolt 0
	(enum many quick pause power wide))
(enums +gun_missile 0
	(enum every power reach))

;module
(env-push)

(defq ;each +design's bolts: how many a burst, how long between two of it and
	;from one burst to the next, how hard one hits, the player's being 1,
	;and how wide of its mark it may go, for each metre off
	*gun_bolts* (map (const (# (cat (list (first %0)) (map! (const n2d) (list %0) 1 -1))))
		'((1 2.2 2.2 0.667 0.08) (3 0.44 3.0 1.0 0.05) (6 0.28 2.6 1.0 0.05) (2 0.24 3.2 1.0 0.035)))
	;how wide its bolts are, about its barrel's opening
	*gun_widths* (map (const n2d) '(0.12 0.2 0.26 0.25))
	;its missiles: one for how many bolts, how hard in the player's bolts
	;and how far one reaches, half the player's reaching less; :nil none
	*gun_missiles* (map (const (# (if %0 (cat (list (first %0)) (map! (const n2d) (list %0) 1 -1))))) '(:nil (8 4.5 14) (8 9 18) :nil))
	;do its missiles break what stands, buildings, trees and the ground, as
	;the player's do: a brawler's only, and no bolt of any of them, so a
	;battle is not a city gone by their misses
	*gun_breaks* '(:nil :nil :t :nil)
	;where its bolts come from, ((bone at) ...), and its missiles, each
	;barrel and each tube of its own in turn, (mech-mouths)
	*gun_mouths* (map (const mech-mouths) (list +design_scout +design_walker +design_brawler))
	*gun_muzzles* (push (map (const first) *gun_mouths*) (map (lambda (at) (list :gun (apply (const doubles) (map (const n2d) at)))) '((-1.75 0.0 -3.83) (1.75 0.0 -3.83))))
	*gun_racks* (push (map (const second) *gun_mouths*) '())
	;does each arm fire its two barrels together, two bolts side by side,
	;the arms in turn: the walker's, its muzzles the upper of each arm then
	;the lower
	*gun_pairs* '(:nil :t :nil :nil)
	;how long after it first sees the player one fires, how long after a
	;look found it it still does, how near its aim must be, and no missile
	;any nearer than this
	+gun_wait (n2d 0.7) +gun_sees (n2d 0.8) +gun_on (n2d 0.03) +gun_near (n2d 25)
	;how long before it fires it lays its gun on the next mark, and how
	;long after a look found the player it holds it there
	+gun_lay (n2d 0.6) +gun_holds (n2d 1.5)
	;one that is hidden, not posed, fires from this far ahead of its eye
	+gun_ahead +double_3
	;how many of its bolts, and of its missiles, are aimed to hit, how
	;close by the rest go at least, how far out along the player's view
	;and how much more, most near the least, how far about that line at
	;most, and how far down a missile that is to miss; and how far in, for
	;each metre, the barrels of a pair are set to meet
	+gun_true (n2d 0.05) +gun_true_missile (n2d 0.1) +gun_close (n2d 2.5) +gun_wide +double_4 +gun_first +double_4 +gun_more +double_4
	+gun_wander +double_1 +gun_short +double_-7 +gun_meet (n2d 0.03))

(defun gun-wide (unit from at way &optional blast)
	; (gun-wide unit from at way [blast]) -> doubles
	;how far off the player, its eye at a place and looking along a way,
	;one fires from a place: now and then at it, or wide of that by as
	;much as its design may be. Most are to be seen, not felt, at
	;somewhere close on the line straight out from the player's eye, a
	;little about it, (bolt-past), so a bolt streaks across its view; a
	;missile, its blast reaching so far, lands on the ground that way, just
	;too far off to harm it. One on or near that line itself, ahead or
	;behind, would hit each time: its bolt goes to the side, enough to
	;pass clear
	(cond
		((< (rnd-unit) (if blast +gun_true_missile +gun_true))
			(bolt-near (* (vec-dist from at) (elem-get (elem-get *gun_bolts* (get :design unit)) +gun_bolt_wide))))
		(:t (defq ahead (if blast
					(nums-scale (vec-norm (doubles (first way) +double_0 (third way)))
						(* blast (rnd-between (const (n2d 1.15)) (const (n2d 1.7)))))
					(bolt-past way +gun_first +gun_more +gun_wander))
				;on the flat, the way it would go, and how far that passes by
				dx (- (+ (first at) (first ahead)) (first from)) dz (- (+ (third at) (third ahead)) (third from)) flat (max +double_1 (sqrt (+ (* dx dx) (* dz dz))))
				rx (- (first at) (first from)) rz (- (third at) (third from)) by (/ (- (* dx rz) (* dz rx)) flat) along (max +double_1 (/ (+ (* dx rx) (* dz rz)) flat)))
			(cond
				(blast (nums-add ahead (doubles +double_0 +gun_short +double_0)))
				(:t ;moved to the side it goes by already, the more the further
					;the mark is beyond the player
					(defq clear (- (rnd-between +gun_close +gun_wide) (abs by))
						aside (if (> clear +double_0) (* clear (max +double_1 (/ flat along)) (if (> by +double_0) +double_1 +double_-1)) +double_0))
					(nums-add ahead (doubles (* (/ dz flat) aside) +double_0 (* (/ (neg dx) flat) aside))))))))

(defun gun-next (unit)
	; (gun-next unit) -> :bolt | :missile
	;what a machine's next shot is: a missile once so many bolts are gone,
	;if it is not too near the player for one
	(defq missile (elem-get *gun_missiles* (get :design unit)))
	(if (and missile (>= (ifn (get :gun_count unit) 0) (elem-get missile +gun_missile_every)) (> (get :far unit) +gun_near)) :missile :bolt))

(defun gun-axis (unit what &optional lower)
	; (gun-axis unit what [lower]) -> (from way)
	;where a machine's next bolt, or missile, comes from, and the way that
	;barrel points, as it is posed; or one not posed from its eye, the way
	;it aims. Of one whose arms fire their barrels together, (*gun_pairs*),
	;the next arm's upper barrel, or with lower its lower
	(defq rig (get :rig unit) ways (elem-get *gun_muzzles* (get :design unit)) aim (get :aim unit) tilt (get :pitch unit)
		arms (if (elem-get *gun_pairs* (get :design unit)) (/ (length ways) 2) (length ways))
		muzzle (if (eql what :missile)
			(elem-get (defq tubes (elem-get *gun_racks* (get :design unit))) (% (ifn (get :gun_tube unit) 0) (length tubes)))
			(elem-get ways (+ (% (ifn (get :gun_next unit) 0) arms) (if lower arms 0)))))
	(cond
		((or (get :hidden unit) (not (. rig :on? (first muzzle))))
			(defq way (doubles (* (sin aim) (cos tilt)) (sin tilt) (neg (* (cos aim) (cos tilt)))))
			(list (nums-add (. unit :eye) (nums-scale way +gun_ahead)) way))
		(:t (defq from (. rig :place (first muzzle) (second muzzle)))
			(list from (vec-norm (nums-sub from (. rig :place (first muzzle) (nums-add (second muzzle) (const (doubles +double_0 +double_0 +double_1))))))))))

(defun gun-aim (unit at vel eye way now pace pace_missile)
	; (gun-aim unit at vel eye way now pace pace_missile) -> :nil | (aim tilt)
	;the way a machine that sees the player turns its body or its turret,
	;and how high its guns, the player at a place, going so fast, its eye
	;at a place and looking along a way, its shots going at a pace: at
	;where its next is to go, (gun-wide), a bolt's about its eye and a
	;missile's by its feet, picked a little before it fires and held for
	;all of a burst, so the gun is seen to point where the bolt goes
	(defq seen (get :seen_at unit) what (gun-next unit))
	(when (and seen (<= (- now seen) +gun_holds) (get :gun_at unit))
		(defq from (first (gun-axis unit what)) missile (eql what :missile)
			at (nums-add (if missile at eye) (nums-scale vel (/ (vec-dist from at) (if missile pace_missile pace)))))
		(when (or (nql (get :gun_kind unit) what) (and (not (get :gun_laid unit)) (>= now (- (get :gun_at unit) +gun_lay))))
			(def unit :gun_kind what :gun_laid :t :gun_off (gun-wide unit from at way (if missile (elem-get (elem-get *gun_missiles* (get :design unit)) +gun_missile_reach)))))
		(defq mark (nums-add at (get :gun_off unit)) dx (- (first mark) (first from)) dz (- (third mark) (third from))
			aim (atan2 (- (first mark) (get :x unit)) (- (get :z unit) (third mark)))
			tilt (atan2 (- (if missile (second at) (second mark)) (second from)) (max +double_1 (sqrt (+ (* dx dx) (* dz dz))))))
		(def unit :gun_mark mark :gun_yaw aim :gun_tilt tilt)
		(list aim tilt)))

(defun gun-shot (unit what)
	; (gun-shot unit what) -> ((from to) ...)
	;the shots of a machine's that go together: where each is from and
	;what it goes through, a missile its mark, a bolt straight out of its
	;barrel, the barrels of a pair set a little in, to meet as far off as
	;the mark; and of one whose arms fire their barrels together, the lower
	;barrel's bolt beside the upper's, the same way
	(bind '(from way) (gun-axis unit what))
	(defq mark (get :gun_mark unit))
	(cond
		((eql what :missile)
			(def unit :gun_tube (inc (ifn (get :gun_tube unit) 0)))
			(list (list from mark)))
		(:t (defq aim (get :aim unit) right (doubles (cos aim) +double_0 (sin aim))
				far (vec-dist from mark) most (* far +gun_meet)
				side (max (neg most) (min most (nums-dot right (nums-sub from (doubles (get :x unit) +double_0 (get :z unit))))))
				to (nums-sub (nums-add from (nums-scale way far)) (nums-scale right side))
				out (list (list from to)))
			;not of one fired from its eye, not posed, the barrels in one place
			(and (elem-get *gun_pairs* (get :design unit))
				(> (vec-dist (defq lower (first (gun-axis unit what :t))) from) +double_1/10)
				(push out (list lower (nums-add lower (nums-sub to from)))))
			(def unit :gun_next (inc (ifn (get :gun_next unit) 0)))
			out)))

(defun gun-breaks (unit)
	; (gun-breaks unit) -> :t | :nil
	;does a missile of a machine's break what stands
	(elem-get *gun_breaks* (get :design unit)))

(defun gun-due (unit now)
	; (gun-due unit now) -> :nil | :bolt | :missile
	;what a machine fires now, if anything, and when it may again
	(defq seen (get :seen_at unit) design (get :design unit))
	(cond
		;no sight of it, so it waits again as it next has
		((or (not seen) (> (- now seen) +gun_sees)) (def unit :gun_at :nil) :nil)
		((not (get :gun_at unit))
			(def unit :gun_at (+ now +gun_wait) :gun_laid :nil :gun_left (elem-get (elem-get *gun_bolts* design) +gun_bolt_many))
			:nil)
		((or (< now (get :gun_at unit)) (not (get :gun_laid unit))) :nil)
		;not till its gun is on its mark
		((> (max (abs (angle-near (- (get :gun_yaw unit) (get :aim unit)))) (abs (- (get :gun_tilt unit) (get :pitch unit)))) +gun_on) :nil)
		((eql (get :gun_kind unit) :missile)
			(def unit :gun_count 0 :gun_laid :nil :gun_at (+ now (elem-get (elem-get *gun_bolts* design) +gun_bolt_quick)))
			:missile)
		(:t
			(enum-bind +gun_bolt (elem-get *gun_bolts* design) many quick pause)
			(defq left (dec (get :gun_left unit)))
			(def unit :gun_count (inc (ifn (get :gun_count unit) 0)))
			(if (> left 0)
				(def unit :gun_left left :gun_at (+ now quick))
				(def unit :gun_left many :gun_laid :nil :gun_at (+ now (* pause (rnd-between (const (n2d 0.85)) (const (n2d 1.15)))))))
			:bolt)))

;module
(export-symbols '(*gun_bolts* *gun_widths* *gun_missiles* *gun_muzzles* *gun_racks* *gun_breaks* *gun_pairs* gun-axis gun-aim gun-shot gun-breaks gun-due))
(env-pop)
