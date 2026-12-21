;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the pilots of its mechs and tanks, units.inc: what each knows
; of the walker, where it goes and where it looks.
;
; A mech sees by its beacon, the beam its eye: what that sweeps over, no
; further off than its kind sees and with nothing between, it has seen,
; and the beam stops on it. A tank sees what its turret faces. A machine
; hears what goes off or crashes near enough, and is told what others
; see: a scout its squad, a tank the mechs about. What it last knew, its clue,
; is where it goes to look, and lasts a while.
;
; Some of each kind are always on their way to where the walker is, told
; about where, (. pilots :hunt), and the rest find it or do not.
;
; A mech hunts. With a clue it goes there, over open ground, round what
; stands, by a graph of the city's ground, lib/nav/graph.inc; seeing the
; walker it goes round it at the distance its kind fights at, its body
; turned to it; with none it looks about, drifting toward the walker. A scout
; and a walker go round trees and street lamps, a brawler through them. The
; scouts of a squad school, (. world :flock), after their first. A tank
; keeps to the roads, the outer ones, by the ruins and the badlands, till
; it has a clue, then comes by the roads as far in as that is, goes round
; the blocks there as it fires, and once it has lost it goes back out.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./city.inc")
(import "./units.inc")
(import "./ways.inc")

;module
(env-push)

;a kind of machine, of *pilot_kinds*: how far it sees, how far off it
;fights, how far round it goes at a time and how fast; a clue of the
;walker, :clue: where, when, and :t if seen, not heard
(enums +pilot_kind 0
	(enum sees ring round fast))
(enums +clue 0
	(enum x z at seen))

(defq ;each kind, the scout, the walker, the brawler and the tank: how far it
	;sees, an eighth, a quarter and half of the city, how far off it fights,
	;how far round it goes at a time, and how fast as it does, of its most
	*pilot_kinds* (map (const (# (map (const n2d) %0)))
		'((160 45 0.9 1.0) (320 85 0.4 0.7) (640 75 0.3 0.6) (640 110 0.0 0.0)))
	;how near its beam, or its turret, must be to the way to the walker to
	;see it, how long between two looks, and how long it is sure with no
	;sight of it; how long a clue lasts
	+pilot_cone +double_1/4 +pilot_turret +double_1 +pilot_look (n2d 0.3) +pilot_sure (n2d 1.5) +pilot_clue (n2d 30)
	;one going round it: which ways it tries, and how much nearer or
	;further off than its distance it may
	+pilot_tries `'(,+double_1 ,+double_1 ,+double_1 ,+double_-1 ,+double_-1 ,+double_-1 ,+double_1/4 ,+double_-1/4)
	+pilot_nearer (n2d 0.6) +pilot_further (n2d 1.5)
	;how long between two thoughts, how near a place it is there, and how
	;far a goal moves before it is routed to again
	+pilot_think +double_1/2 +pilot_there +double_6 +pilot_moved (n2d 24)
	;how far about where it is one with no clue goes, how much of the way
	;to the walker besides, or away from it, so many mechs within so far of
	;it being enough, and how fast; how far off a tank is heard by the
	;mechs it tells; how many junctions in from the edge a tank's zone is
	+pilot_about (n2d 160) +pilot_drawn (n2d 0.2) +pilot_many 9 +pilot_by (n2d 300) +pilot_stroll (n2d 0.7) +pilot_calls (n2d 400) +tank_zone 1
	;how many of each kind, squads of scouts, are kept on their way to the
	;walker, how often that is seen to, and how far ahead of it they are
	;told, and how wide of that
	*hunt_many* '(3 2 1 3) +hunt_every +double_1 +hunt_ahead (n2d 110) +hunt_about (n2d 10)
	;how far ahead along the road's middle a tank makes for, so it is back
	;on it soon, and how near a junction's middle it is there; how far off
	;its way it stops to turn, how near it is turned, and how long it is
	;still either side of that
	+tank_ahead (n2d 14) +tank_there +double_2 +tank_off (n2d 0.4) +tank_on (n2d 0.06) +tank_still (n2d 0.35) +track_turning (n2d 0.4)
	;how far from the walker it goes round, how fast then, how long it
	;waits for one in its way, and how much of which way is chance
	+tank_rounds (n2d 100) +tank_fights (n2d 0.6) +tank_waits +double_2 +tank_stray (n2d 40)
	;a squad's: how near two of it is too near, and how hard one keeps
	;apart beside 1 of where it goes; their places about its first, by
	;which of it each is, how far behind and to the right, and how far
	;behind each other in its tracks where there is no room; how far from
	;it one goes by a route of its own; how hard it makes for its place;
	;and how fast the first goes, so the rest keep up
	+squad_near (n2d 11) +squad_apart (n2d 0.4) *squad_places* (map (const (# (map (const n2d) %0))) '((16 0) (6 -11) (6 11) (16 0)))
	+squad_behind (n2d 10) +squad_far (n2d 70) +squad_pull (n2d 0.7) +squad_pace (n2d 0.85)
	;how far about it one that goes round trees knows of them, how far
	;ahead it looks for one in its way, how wide of one each design keeps,
	;and the turns it tries from its way, each way, the least first; how
	;many thoughts of getting nowhere one is stuck after, how little is
	;nowhere, and how far it then steps aside
	+post_near (n2d 18) +post_ahead +double_10 *post_wide* (map (const n2d) '(1.8 3.1))
	+post_turns `'(,(n2d 0.2) ,(n2d 0.4) ,(n2d 0.6) ,(n2d 0.8) ,(n2d 1.0) ,(n2d 1.2) ,(n2d 1.4)) +stuck_after 4 +stuck_by +double_1/2 +stuck_aside (n2d 22))

(defun pilot-yaw (dx dz)
	; (pilot-yaw dx dz) -> double
	(atan2 dx (neg dz)))

(defun squad-place (first_of place)
	; (squad-place first_of place) -> (x z)
	;where a place by the first of a squad is, (back side), behind it and
	;to its right as it faces
	(bind '(back side) place)
	(defq yaw (get :yaw first_of) s (sin yaw) c (cos yaw))
	(list (+ (get :x first_of) (- (* c side) (* s back))) (+ (get :z first_of) (* s side) (* c back))))

(defun post-in-way? (posts x z way wide far)
	; (post-in-way? posts x z way wide far) -> :nil | side
	;is a post in the way of one so wide that goes from x z along a way, an
	;angle, so far: how far to the right of the way it is
	(defq fx (sin way) fz (neg (cos way)))
	(some (lambda ((px pz))
			(defq dx (- px x) dz (- pz z) side (- (* dz fx) (* dx fz)))
			(and (< +double_0 (+ (* dx fx) (* dz fz)) far) (< (abs side) wide) (neg side)))
		posts))

(defun post-round (posts x z way wide far side)
	; (post-round posts x z way wide far side) -> (way side)
	;the way one so wide goes to go round the posts in its way, the least
	;turn from it that is clear, and to which side, 1 right, -1 left: the
	;side it was going round to, if it was, else away from the post; as
	;it was if none is clear
	(if (defq off (post-in-way? posts x z way wide far))
		(progn
			(setd side (if (> off +double_0) +double_-1 +double_1))
			(or (some (lambda (turn)
					(some (lambda (s) (defq to (+ way (* turn s))) (unless (post-in-way? posts x z to wide far) (list to s)))
						(list side (neg side))))
				+post_turns) (list way :nil)))
		(list way :nil)))

(defun pilot-sight (design)
	; (pilot-sight design) -> double
	;how far a kind of machine sees
	(elem-get (elem-get *pilot_kinds* design) +pilot_kind_sees))

(defclass Pilots (walls ask sight posts) :nil
	; (Pilots walls ask sight posts) -> pilots
	;the pilots of a city's machines: walls the (Walls) of it, (ask num x0
	;z0 x1 z1) asks for the way from one place to another, to be told to
	;(. pilots :came) when it is found, (sight from to) is nothing between
	;two places, and (posts x z r) is where the trees and lamps standing so
	;near one are, ((x z) ...)
	(def this :walls walls :ask ask :asks 0 :sight sight :posts posts :at (list +double_0 +double_0 +double_0))

	(defmethod :walker (units x y z)
		; (. pilots :walker units x y z) -> pilots
		;where the walker is now, its middle, and how many mechs are by it
		(defq n 0)
		(. units :each (# (and (get :gait %0) (< (+ (abs (- (get :x %0) x)) (abs (- (get :z %0) z))) +pilot_by) (++ n))))
		(def this :at (list x y z) :many n))

	(defmethod :hunt (units now way)
		; (. pilots :hunt units now way) -> pilots
		;so many of each kind kept on their way to the walker, a squad by its
		;first, so it is never long without one to fight however big the city
		;is, and cut off, not followed: now and then, of a kind that has too
		;few with a clue, the nearest to a place ahead of it, the way it
		;faces, is told about that
		(when (>= now (ifn (get :hunt_at this) +double_0))
			(def this :hunt_at (+ now +hunt_every))
			(bind '(px & pz) (get :at this))
			(setq px (+ px (* +hunt_ahead (sin way))) pz (- pz (* +hunt_ahead (cos way))))
			(each (lambda (many)
					(defq design (!) near :nil best +double_0)
					(. units :each (lambda (unit)
						(when (and (= (get :design unit) design) (not (get :leader unit)))
							(defq far (+ (abs (- (get :x unit) px)) (abs (- (get :z unit) pz))))
							(cond
								((get :clue unit) (-- many))
								((or (not near) (< far best)) (setq near unit best far))))))
					(and near (> many 0)
						(def near :clue (list (+ px (* +hunt_about (rnd-between +double_-1 +double_1))) (+ pz (* +hunt_about (rnd-between +double_-1 +double_1))) now :nil)
							:think_at +double_0)))
				*hunt_many*))
		this)

	(defmethod :came (units num route)
		; (. pilots :came units num route) -> pilots
		;the way asked for by that number found, ((x z) ...), '() if there is
		;none: the machine's that still wants it
		(. units :each (lambda (unit)
			(when (and (defq asked (get :way_asked unit)) (= (first asked) num))
				(def unit :way_asked :nil :goal (rest asked) :route route)
				;no way there, its clue is no use
				(if (empty? route) (def unit :clue :nil)))))
		this)

	(defmethod :told (unit x z now &optional seen)
		; (. pilots :told unit x z now [seen]) -> pilots
		;a machine told of something at x z: its clue, unless it has seen the
		;walker itself not long ago and this is but heard
		(defq was (get :clue unit))
		(if (or seen (not was) (not (elem-get was +clue_seen)) (> (- now (elem-get was +clue_at)) +double_5))
			(def unit :clue (list x z now seen)))
		this)

	(defmethod :shot (units unit now)
		; (. pilots :shot units unit now) -> pilots
		;the walker's shot has hit one: it and its squad know where from,
		;however far that is, and turn to it at once
		(bind '(px & pz) (get :at this))
		(defq me this squad (get :squad unit))
		(. units :each (lambda (other)
			(when (or (eql other unit) (and squad (eql (get :squad other) squad)))
				(. me :told other px pz now :t)
				(unless (. me :sure? other now) (def other :way_asked :nil :route '() :think_at +double_0)))))
		this)

	(defmethod :heard (units x z far now)
		; (. pilots :heard units x z far now) -> pilots
		;something gone off or crashing at x z, heard as far as far
		(defq me this)
		(. units :each (lambda (unit)
			(defq dx (- (get :x unit) x) dz (- (get :z unit) z))
			(if (< (+ (* dx dx) (* dz dz)) (* far far)) (. me :told unit x z now))))
		this)

	(defmethod :look (units unit now)
		; (. pilots :look units unit now)
		;does it see the walker now: in the beam of a mech's beacon, or where
		;a tank's turret faces, near enough and nothing between. Seen, it and
		;those it tells know where, and its beam takes the colour of its
		;paint; a mech sure of it still sees it wherever its beam turns, so
		;the beams sweep on and are never all on the walker at once, lighting
		;all about it
		(bind '(px py pz) (get :at this))
		(defq dx (- px (get :x unit)) dz (- pz (get :z unit)) far (sqrt (+ (* dx dx) (* dz dz))) way (pilot-yaw dx dz) mech (get :gait unit)
			seen_at (ifn (get :seen_at unit) (const (n2d -100))))
		(def unit :far far :way way)
		;not before it has stood a moment, posed, nor all at once
		(unless (get :look_at unit) (def unit :look_at (+ now +double_1/10 (* (rnd-unit) +pilot_look))))
		(when (and (< far (pilot-sight (get :design unit))) (>= now (get :look_at unit))
				(or (and mech (< (- now seen_at) +pilot_sure))
					(< (abs (unit-near (- way (if mech (- (get :aim unit) (get :spin unit)) (get :aim unit))))) (if mech +pilot_cone +pilot_turret))))
			(def unit :look_at (+ now +pilot_look))
			(defq eye (. unit :eye))
			(when ((get :sight this) eye (doubles px py pz))
				(def unit :seen_at (setq seen_at now))
				(. this :told unit px pz now :t)
				(defq me this tells (if mech (get :squad unit) :all))
				(if tells (. units :each (# (and (nql %0 unit) (get :gait %0) (or (and (eql tells :all) (< (+ (abs (- (get :x %0) (get :x unit))) (abs (- (get :z %0) (get :z unit)))) +pilot_calls)) (eql tells (get :squad %0)))
					(. me :told %0 px pz now :t)))))))
		;its beam its colour; a route it had let go of as it first sees it
		(defq sure (< (- now seen_at) +pilot_sure))
		(and sure (not (get :was_sure unit)) (def unit :way_asked :nil :route '() :think_at +double_0))
		(def unit :was_sure sure :lit (if sure +float_1 +float_0)))

	(defmethod :sure? (unit now)
		; (. pilots :sure? unit now) -> :t | :nil
		;does it see the walker, or did just now
		(and (get :seen_at unit) (< (- now (get :seen_at unit)) +pilot_sure)))

	(defmethod :think (units unit now)
		; (. pilots :think units unit now)
		;where a mech goes, now and then: round the walker if it sees it, in
		;its place by the first of its squad, to its clue, or about where the
		;walker may be
		(raise :walls)
		(bind '(px py pz) (get :at this))
		(enum-bind +pilot_kind (ring round) (elem-get *pilot_kinds* (get :design unit)))
		(defq x (get :x unit) z (get :z unit) clue (get :clue unit) route (ifn (get :route unit) '()) goal (get :goal unit) first_of (get :leader unit)
			in_city (lambda (v) (max (const (- (n2d 20) +city_half)) (min (const (- +city_half (n2d 20))) v)))
			go (lambda (gx gz)
				(setq gx (in_city gx) gz (in_city gz))
				(when (or (empty? route) (not goal)
						(> (+ (* (- gx (first goal)) (- gx (first goal))) (* (- gz (second goal)) (- gz (second goal)))) (const (* +pilot_moved +pilot_moved))))
					(cond
						((. walls :clear? x z gx gz) (def unit :way_asked :nil :goal (list gx gz) :route (list (list gx gz))))
						;asked for, it goes on as it was till it comes, and asks no
					;more till then
					((get :way_asked unit))
					(:t (def this :asks (inc (get :asks this)))
						(def unit :way_asked (list (get :asks this) gx gz))
						((get :ask this) (get :asks this) x z gx gz))))))
		(and clue (> (- now (elem-get clue +clue_at)) +pilot_clue) (def unit :clue (setq clue :nil)))
		;one that should go and does not, another in its way, steps aside
		(defq was (ifn (get :thought_at unit) (list x z)) dx (- x (first was)) dz (- z (second was))
			stuck (if (and (nempty? route) (< (+ (* dx dx) (* dz dz)) (const (* +stuck_by +stuck_by)))) (inc (ifn (get :stuck unit) 0)) 0))
		(def unit :thought_at (list x z) :stuck stuck :beside :nil)
		(cond
			((>= stuck +stuck_after)
				(def unit :stuck 0)
				(if (defq post (some (# (defq a (* +double_2pi (+ %0 (rnd-unit))) gx (in_city (+ x (* +stuck_aside (cos a)))) gz (in_city (+ z (* +stuck_aside (sin a)))))
						(if (. walls :clear? x z gx gz) (list gx gz))) +pilot_tries))
					(def unit :way_asked :nil :goal post :route (setq route (list post)))))
			((. this :sure? unit now)
				;round it, on the way it was going if the ground lets it, nearer or
				;further off as it finds room, else up to it; one with a post
				;still to come to goes on to it
				(when (empty? route)
					(defq side (ifn (get :side unit) (if (> (get :hash unit) +float_1/2) +double_1 +double_-1)) from (+ (get :way unit) +double_pi)
						post (some (# (defq turn (* %0 side round (rnd-between +double_1/2 +double_1)) far (* ring (rnd-between +pilot_nearer +pilot_further))
								gx (in_city (+ px (* far (sin (+ from turn))))) gz (in_city (- pz (* far (cos (+ from turn))))))
							(if (. walls :clear? x z gx gz) (list gx gz (* %0 side)))) +pilot_tries))
					(cond
						(post (def unit :goal (slice post 0 2) :route (list (slice post 0 2)) :side (if (< (third post) +double_0) +double_-1 +double_1)))
						((> (get :far unit) ring) (go px pz)))))
			(first_of
				;its place beside the first of its squad, or in its tracks, if it
				;may go straight there, else the way to it
				(defq slot (ifn (get :slot unit) 1) place (some (lambda (place)
						(bind '(gx gz) (squad-place first_of place))
						(and (< (+ (abs (- gx x)) (abs (- gz z))) +squad_far) (. walls :clear? x z gx gz) place))
					(list (elem-get *squad_places* (% slot (length *squad_places*))) (list (* +squad_behind (n2d (inc slot))) +double_0))))
				(if place (def unit :beside place :way_asked :nil :route '())
					(go (get :x first_of) (get :z first_of))))
			(clue
				(defq dx (- (elem-get clue +clue_x) x) dz (- (elem-get clue +clue_z) z))
				(cond
					;there, and nothing seen: no clue any more
					((< (+ (* dx dx) (* dz dz)) (const (* (n2d 12) (n2d 12)))) (def unit :clue :nil :route (list)))
					(:t (go (elem-get clue +clue_x) (elem-get clue +clue_z)))))
			((empty? route)
				;nearer the walker a little each time, unless there are enough by it
				(defq k (if (< (get :many this) +pilot_many) +pilot_drawn (neg +pilot_drawn)))
				(if (defq to (some (lambda (&ignore) (defq gx (in_city (+ x (* k (- px x)) (* +pilot_about (rnd-between +double_-1 +double_1))))
							gz (in_city (+ z (* k (- pz z)) (* +pilot_about (rnd-between +double_-1 +double_1)))))
						(if (. walls :clear? gx gz gx gz) (list gx gz))) +pilot_tries))
					(go (first to) (second to))))))

	(defmethod :beside (unit first_of place)
		; (. pilots :beside unit first_of place) -> (way speed)
		;which way and how fast, a share of its most, one of a squad goes to
		;keep its place by the first of it: as that goes, and the quicker
		;toward its place the further from it; there, with the first stood, it
		;stands and faces as that does
		(bind '(gx gz) (squad-place first_of place))
		(defq yaw (get :yaw first_of) fx (sin yaw) fz (neg (cos yaw)) fast (get :speed first_of)
			vx (+ (* fx fast) (* +squad_pull (- gx (get :x unit)))) vz (+ (* fz fast) (* +squad_pull (- gz (get :z unit))))
			go (sqrt (+ (* vx vx) (* vz vz))))
		(if (< go +double_1) (list (doubles fx +double_0 fz) +double_0)
			(list (doubles (/ vx go) +double_0 (/ vz go)) (min +double_1 (/ go (first (last (get :made unit))))))))

	(defmethod :mech (units unit now)
		; (. pilots :mech units unit now) -> (want yaw)
		;a mech's way and speed: along its route, schooling if of a squad
		(when (>= now (ifn (get :think_at unit) +double_0))
			(def unit :think_at (+ now +pilot_think (* (rnd-unit) +double_1/10)))
			(. this :think units unit now)
			(if (< (get :design unit) 2) (def unit :trunks ((get :posts this) (get :x unit) (get :z unit) +post_near))))
		(defq route (ifn (get :route unit) '()) x (get :x unit) z (get :z unit) sure (. this :sure? unit now)
			speed (cond (sure (elem-get (elem-get *pilot_kinds* (get :design unit)) +pilot_kind_fast)) ((get :clue unit) +double_1) (+pilot_stroll)))
		(when (nempty? route)
			(defq dx (- (first (first route)) x) dz (- (second (first route)) z))
			(when (< (+ (* dx dx) (* dz dz)) (const (* +pilot_there +pilot_there)))
				(def unit :route (setq route (rest route)))
				(and sure (empty? route) (def unit :think_at +double_0))))
		(defq first_of (get :leader unit) beside (and first_of (not sure) (get :beside unit)) want (cond
			(beside (bind '(to go) (. this :beside unit first_of beside)) (setq speed go) to)
			((nempty? route) (vec-norm (doubles (- (first (first route)) x) +double_0 (- (second (first route)) z))))))
		(and (get :squad unit) (not first_of) (not sure) (setq speed (min speed +squad_pace)))
		(cond
			((not want) (list +double_0 (get :yaw unit)))
			(:t ;kept apart from the rest of its squad
				(when (defq flock (if (get :squad unit) (. units :school unit +squad_near)))
					(setq want (nums-add want (nums-scale (last flock) +squad_apart))))
				(defq way (pilot-yaw (first want) (third want)))
				;round the trees and lamps in its way, which a brawler goes
				;through, none further off than where it goes
				(when (< (get :design unit) 2)
					(defq far +post_ahead)
					(unless (or beside (empty? route))
						(defq dx (- (first (first route)) x) dz (- (second (first route)) z) far (min far (sqrt (+ (* dx dx) (* dz dz))))))
					(bind '(to side) (post-round (ifn (get :trunks unit) '()) x z way (elem-get *post_wide* (get :design unit)) far (get :veer unit)))
					(def unit :veer side)
					(setq way to))
				(list speed way))))

	(defmethod :tank (units unit now)
		; (. pilots :tank units unit now) -> (want yaw)
		;a tank's: along the middle of the road to the junction it goes to,
		;clear of the lamps and the trees either side, and the next from
		;there, slower with the walker in sight and near, so it is always on
		;the move as it fires; still for one in the way, and held up so long
		;it turns back, and goes another way round
		(defq x (get :x unit) z (get :z unit) clue (get :clue unit) aim_at (lambda ()
				;a little way on along the road's middle, or the junction's
				(bind '(i j) (get :to unit))
				(bind '(lx lz) (city-block-at i j))
				(defq dx (- lx x) dz (- lz z) far (max (abs dx) (abs dz)))
				(if (= i (first (get :from unit)))
					(list dx (max (neg +tank_ahead) (min +tank_ahead dz)) far)
					(list (max (neg +tank_ahead) (min +tank_ahead dx)) dz far))))
		(and clue (> (- now (elem-get clue +clue_at)) +pilot_clue) (def unit :clue (setq clue :nil)))
		(bind '(dx dz far) (aim_at))
		(when (< far +tank_there)
			(. this :next unit)
			(setq dx (first (defq on (aim_at))) dz (second on)))
		;a corner: stopped, still a moment, turned where it stands, still
		;again, and off
		(defq held (. units :ahead? unit (first (get :at this)) (third (get :at this))) want (cond
				(held +double_0)
				((and (. this :sure? unit now) (< (get :far unit) (const (* +tank_rounds (n2d 1.5))))) +tank_fights)
				(clue +double_1)
				(+pilot_stroll))
			way (pilot-yaw dx dz) yaw (get :yaw unit) off (abs (unit-near (- way yaw))) corner (get :corner unit) speed (get :speed unit)
			till (lambda (next) (def unit :corner next :corner_at (+ now +tank_still))) turned +double_0)
		(cond
			((and (find corner '(:stopped :turned)) (< now (get :corner_at unit))) (setq want +double_0 way yaw))
			((eql corner :stopped) (def unit :corner :turning) (setq want +double_0 turned +track_turning))
			((eql corner :turning) (setq want +double_0 turned +track_turning) (if (< off +tank_on) (till :turned)))
			((eql corner :turned) (def unit :corner :nil))
			((> off +tank_off)
				(setq want +double_0 way yaw)
				(if (< speed +double_1/10) (till :stopped))))
		;held up too long, back the way it came
		(cond
			((not held) (def unit :held_at :nil))
			((not (get :held_at unit)) (def unit :held_at (+ now (* +tank_waits (rnd-between +double_1 +double_2)))))
			((and (not corner) (> now (get :held_at unit)))
				(def unit :held_at :nil :to (get :from unit) :from (get :to unit))))
		;how loud its tracks are, rolling or turning, easing to it
		(defq roll (max turned (/ speed (first (last (get :made unit))))) was (ifn (get :rolling unit) +double_0))
		(def unit :rolling (+ was (* (- roll was) +double_1/4)))
		(list want way))

	(defmethod :next (unit)
		; (. pilots :next unit)
		;the junction a tank goes to next from the one it is at, never back
		;unless there is no other: with a clue the one nearest to so far
		;about it as it fights at, so it comes by the roads from afar and
		;then goes round the blocks there; with none the nearer its zone the
		;better, at random of those as good
		(bind '(i j) (get :to unit))
		(defq from (get :from unit) clue (get :clue unit) least :nil to :nil)
		(each (lambda ((ni nj))
				(when (and (<= 0 ni +blocks) (<= 0 nj +blocks))
					(bind '(lx lz) (city-block-at ni nj))
					(defq back (if (and from (= ni (first from)) (= nj (second from))) (const (n2d 100000)) +double_0)
						cost (+ back (* (rnd-unit) +tank_stray) (if clue
							(abs (- (vec-length (doubles (- lx (elem-get clue +clue_x)) (- lz (elem-get clue +clue_z)))) +tank_rounds))
							(* +block (n2d (max 0 (- (min ni nj (- +blocks ni) (- +blocks nj)) +tank_zone)))))))
					(if (or (not least) (< cost least)) (setq least cost to (list ni nj)))))
			(list (list (inc i) j) (list (dec i) j) (list i (inc j)) (list i (dec j))))
		(def unit :from (list i j) :to to))

	(defmethod :drive (units unit now)
		; (. pilots :drive units unit now) -> (want yaw aim pitch)
		;what a machine does now, for its (. unit :step): how fast, which
		;way, and where it aims: at the walker if it sees it, to its clue, or
		;looking about
		(. this :look units unit now)
		(bind '(want yaw) (if (get :gait unit) (. this :mech units unit now) (. this :tank units unit now)))
		(defq clue (get :clue unit) own (* (n2d (get :hash unit)) +double_2pi))
		(cond
			((. this :sure? unit now)
				(list want yaw (get :way unit) (atan2 (- (second (get :at this)) (second (. unit :eye))) (max +double_1 (get :far unit)))))
			(clue (list want yaw (+ (pilot-yaw (- (elem-get clue +clue_x) (get :x unit)) (- (elem-get clue +clue_z) (get :z unit)))
					(* +double_1/2 (sin (+ own (* now (const (n2d 0.9))))))) +double_0))
			(:t (list want yaw (+ (get :yaw unit) (* (if (get :gait unit) (const (n2d 0.8)) +double_hpi) (sin (+ own (* now (const (n2d 0.35)))))))
					(* (const (n2d 0.08)) (sin (+ own (* now (const (n2d 0.23))))))))))
	)

;module
(export-symbols '(*hunt_many* *pilot_kinds* *squad_places* *post_wide* squad-place pilot-sight post-in-way? post-round))
(export-classes '(Pilots))
(env-pop)
