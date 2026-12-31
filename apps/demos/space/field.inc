;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space's field of rocks: where they are, how they drift, and how they
; move each other, pulled together and bounced apart. It is a box of rocks
; that goes on the same every way, so the ship never comes to its end: a
; rock that drifts out of one side comes in at the other, and is drawn and
; met where it is nearest. Rocks are only met by those near them, the
; box cut into a grid of cells, a rock asked only of its own and those
; round it. No GUI here, so it is timed and tested on its own.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/vector.inc")
(import "lib/math/random.inc")
(import "lib/physics/world.inc")
(import "lib/gpu/space_sky.inc")
(import "lib/consts/numbers.inc")

;the types of the things of the world, each its own bit: the rocks and
;the buoys. A rock meets both, a buoy only the rocks, a rock's pull finds
;the rocks
(bits +type 0
	(bit rock buoy ship visitor))

;a rock, (make-rock): where it is, its velocity, its size, its kind, its
;tumble, a spin and how it is turned, the patch of the moon's map on it,
;where and how much, and the shove still to move it out of another
(enums +asteroid 0
	(enum at vel bulk kind spin patch shove))

;a marker buoy, (make-buoys): where it is, its velocity, its hazard, 0 to
;1, its light's colour, its station, a cluster's number, :nil in open
;space, how many looks running it has read calm, and over how many its
;cluster has been too crowded, (buoy-look), when it was armed to go
;nuclear, 0 if not, minus as it rests till after, the app's, when it comes
;to its station, 0 if it is not coming, (buoys-bring), and the shove as a
;rock's
(enums +marker 0
	(enum at vel hazard colour station calm over armed coming shove))

;a cluster's account of itself, (clusters-summarise): the middle of its
;mass, its velocity, as big as one rock of all of it, how far it reaches,
;and its hazard, its mass by its count
(enums +account 0
	(enum mid vel bulk reach hazard))

;module
(env-push)

;how many kinds of rock, how many rocks, and how big the box of them
(defq +rock_kinds 8 +rock_count 450 +field (n2d 1000) +field_round (doubles (n2d 1000) (n2d 1000) (n2d 1000))
	;the rocks, each (at vel bulk kind spin patch shove), make-rocks, and the
	;clusters, each the numbers of its rocks, its big one first
	rocks (list) clusters (list) cluster_info (list)
	;the marker buoys, make-buoys, how many, how many at swarms, how far
	;round one it counts
	;rocks, how soon its light follows its hazard, and its colours, safe,
	;crowded and dangerous, and safe in open space
	buoys (list) buoy_turns (list)
	;how they all move and meet, lib/physics: the world of them, each rock
	;a thing of it, its number its own, each buoy one after them, what the
	;world was made of, its mover, and a frame's seconds for its pulls
	physics :nil physics_of :nil mover :nil pull_pairs :nil meet_now 0
	;the clock of all that goes on in it, (field-time): how long it has been
	;held in all, and when it was held, :nil as it goes
	field_away 0 field_held :nil
	+buoys 32 +buoys_at_swarms 20 +buoy_round (n2d 100) +buoy_close (n2d 24) +buoy_ease (n2d 1.5)
	;how fast a rock's shove out of another is eased in, of what is left of
	;it a second, so most of it in the frames before the pair meets again
	+shove_rate (n2d 10)
	;a buoy at a swarm moved to another when its own has gone: under what
	;hazard it is calm, and for how many looks running; one brought to a
	;cluster in sight with none, how far past where buoys are drawn it
	;starts, and how fast it comes, a second
	+buoy_calm +double_1/20 +calm_looks 50
	;the least rocks a cluster must have for a buoy to go to it: one of
	;fewer, a big rock left alone, would read calm the moment it came
	+interest_least 3
	+bring_beyond (n2d 10) +bring_speed (n2d 45)
	;a buoy goes nuclear in a heap too crowded to draw: how big its cluster
	;must be, the sizes of its rocks added, so small rocks count for little
	;and many gather to be shattered, for how many looks running, and how
	;far round it every rock is broken
	+nuke_hazard (n2d 490) +nuke_count_bias +double_1/2 +nuke_looks 3 +nuke_core (n2d 130)
	+buoy_green (doubles (n2d 0.2) (n2d 1.0) (n2d 0.35)) +buoy_yellow (doubles (n2d 1.0) (n2d 0.82) (n2d 0.15))
	+buoy_red (doubles (n2d 1.0) (n2d 0.15) (n2d 0.1)) +buoy_blue (doubles (n2d 0.25) (n2d 0.6) (n2d 1.0))
	;how far out each kind of rock reaches from its middle, as it turns, of
	;its size, near 1 till its mesh has come; and its shape, its bound baked
	;of its mesh, lib/physics/bake.inc, a box or a ball, :nil till it has come
	kind_reach (fill (doubles) +rock_kinds (const (n2d 0.9))) kind_shapes (map! (lambda () :nil) '() 0 +rock_kinds)
	;how fast at most they drift at first, a second; how many clusters of
	;them; in how many parts, a part a frame, they are moved by each other;
	;cells each way of the box of their world, lib/physics, for its regions
	;and rays; how strong the pull, how far it reaches, how soft it is close
	;to, how big one of a pair is for it, and in how many rounds of meetings
	;it is, as much the more, it changing slowly; and how much of its speed
	;a hit keeps, little, rock on rock is a crunch, and how much of the
	;sideways part of it is ground down
	+drift_most +double_3 +clusters 45 +meet_parts 12 +fine_side 16 +pull (n2d 0.025)
	;the speed a rock is slowed to by the dust of space, faster than any
	;drift or orbit, and how fast, a share a second of what is over it
	+rock_cruise (n2d 12) +rock_drag (n2d 0.33)
	;how big a rock a buoy pulls as, its gravity, whatever its size
	+buoy_pull (n2d 35)
	;how far out a cluster's rocks go from its middle for its mass, as a
	;rock's reach is of its size, a buoy keeping station past it; and how
	;near two clusters' middles come, of their reaches, to be one
	+station_reach (n2d 0.9) +merge_near (n2d 80)
	;the most buoys that may share a cluster, met as clusters merge, never
	;sent to one with a buoy
	+gather_most 3
	;the chance a cluster left empty is sent out again, each look, the more
	;of them empty the sooner one is
	+reseed_chance (n2d 0.04)
	;a rock of a cluster further than +member_far from its middle no more of
	;it, a loose rock nearer than +member_near to one's middle of it, so a
	;cluster is the heap round its middle; how many rocks looked at, by
	;chance, each look
	+member_far (n2d 260) +member_near (n2d 160) +tend_sample 40
	;how fast a buoy on station comes to its big rock's velocity again, a
	;share a second, so a knock carries it off a while
	+buoy_settle (n2d 0.8)
	+pull_least (n2d 25) +pull_every 3 +pull_reach (n2d 250) +pull_soft (n2d 400) +bounce (n2d 0.15) +grind (n2d 0.4)
	;a blast: how far it reaches, how hard it throws, a rock of size 1 at
	;its middle thrown so fast, one of size b a b'th of it, the fastest a
	;missile's throws any rock, how fast its
	;front of pressure goes out, a second, and how much of how hard a rock is
	;thrown sets it tumbling; how fast a rock struck by a missile spins, at
	;its edge and of size 1; how fast a rock tumbles at most, and its surface
	;goes round at most, so a big rock the slower; how well two rocks' faces
	;grip as they grind past; and how much of a rock's spin a nuke's blast
	;leaves it
	+blast_reach (n2d 140) +blast_strength (n2d 120) +blast_kick_most +double_10 +nuke_kick_most (n2d 40)
	+blast_front (n2d 280) +blast_spin (n2d 0.15)
	+strike_spin (n2d 40) +spin_most +double_4 +rim_most (n2d 40) +grip (n2d 0.15) +blast_calm +double_1/5
	;the ship keeps clear of rocks: how far ahead it looks, each way, and
	;how many seconds ahead
	+look_far (n2d 380) +look_time +double_10
	;threading: how far a heading tried is from the way wanted, at most, a
	;tangent, and how far past a rock's reach is clear
	+thread_cone (n2d 0.9) +thread_safe (n2d 1.5)
	;how much better a new heading must score than the last, still clear,
	;to be taken for it, of a way's turn and of a tour guide's gap
	+thread_keep (n2d 0.06) +thread_keep_gap +double_4
	;the widest a gap is that is a gap, past it all are as dull
	+gap_most (n2d 80)
	;the headings tried, as far across and up from the way wanted: it, and
	;five rings of eight round it
	thread_offsets (cat (list (list +double_0 +double_0))
		(reduce (lambda (out ring)
				(defq r (* +thread_cone (/ (n2d ring) +double_5)))
				(each! (lambda () (defq a (/ (* +double_2pi (n2d (!))) +double_8))
						(push out (list (* r (cos a)) (* r (sin a))))) '() 0 8)
				out)
			'(1 2 3 4 5) (list)))
	;how many hits there have been, and the hits since the app last took
	;them, each (x y z speed), where they touched and how hard, for it to
	;hear and see
	bumps 0 hits (list)
	;how many direct hits of a missile each rock has taken; a rock breaks at
	;one for each so much of its size, into two or three of the next size
	;down, its volume kept; one whose pieces would be smaller than the least
	;shatters; a cluster's big rock breaks no smaller than its least, so a
	;cluster keeps its middle; how hard the pieces drift apart, a second,
	;and how far out from where it broke they start, of their reach, half
	;in each other, the shove of their meeting easing them apart
	rock_hits :nil rock_start :nil rock_pool :nil rock_pool_of :nil rock_place :nil +start_big 0 +start_small 1 +start_loner 2 +hit_bulk (n2d 12) +piece_least +double_8 +split_kick +double_2 +split_off (n2d 0.3)
	+third (/ +double_1 +double_3)
	;when each rock's pieces stop parting, and for how long after a break
	;they part, shoved apart but so little of the way each time
	rock_parting :nil +part_long (* 3 +second) +part_ease (n2d 0.08)
	;how far off a rock starts to go into the sky behind it and is gone into
	;it, and is drawn: all of it inside half the box, as past that a rock is
	;drawn on the other side of the eye, where it is next as the field goes
	;on, and would come from nowhere
	+fade_near (* +field (n2d 0.30)) +fade_far (* +field (n2d 0.47)) +rock_far (* +field (n2d 0.48)))

;the numbers of the functions below: a second, microseconds; a rock's patch of the surface, the least and the spread
;past it; the most a rock tumbles; the gap round a cluster's big rock its
;small ones orbit in and its spread, how much of an orbit's speed they
;hold and its spread, and how far off it they wander; the size of a big rock, of a small one, and
;of a loner, and a loner's drift; the most a blast turns a rock; how far
;behind the eye, in its sizes, a rock is still near; the weight of a
;heading's way off on the tour; the gap off a cluster a buoy keeps
;station at and its spread, and its least drift; how near past a rock's
;reach a buoy pushes it off; the hazard of a crowd, how many is the most
;of it, and the hazard of a rock close
(defq +micro (n2d 1000000) +patch_least (n2d 0.06) +patch_spread (n2d 0.12)
	+tumble_most (n2d 0.35) +orbit_gap (n2d 15) +orbit_spread (n2d 90) +orbit_hold_least (n2d 0.75)
	+orbit_hold_spread (n2d 0.35) +orbit_wander (n2d 0.8) +big_least (n2d 35) +big_spread (n2d 25)
	+small_least +double_4 +small_spread (n2d 16) +loner_least +double_5 +loner_spread (n2d 55)
	+loner_drift_least (n2d 0.15) +loner_drift_spread (n2d 0.85) +blast_turn_most (n2d 12)
	+behind_bulks (n2d 1.5) +thrill_weight +double_8 +station_gap (n2d 45) +station_spread (n2d 40)
	+buoy_drift_least (n2d 0.4) +buoy_near +double_4 +crowd_hazard (n2d 0.65) +crowd_full +double_5
	+close_hazard (n2d 100))


(defun field-time ()
	; (field-time) -> num
	;the time by the field's own clock, as (pii-time), less all it was held
	(- (ifn field_held (pii-time)) field_away))

(defun field-hold (held)
	; (field-hold held)
	;the field's clock stopped, or let go on from where it was
	(cond
		(held (unless field_held (setq field_held (pii-time))))
		(field_held (setq field_away (+ field_away (- (pii-time) field_held)) field_held :nil))))

(defun rock-tumble ()
	; (rock-tumble) -> doubles
	;a rock's tumble, (wx wy wz qw qx qy qz): how fast it turns, about which
	;way, radians a second along it, and how it is turned now, a quaternion,
	;both at random, slow
	(defq way (nums-scale (rnd-way) (* (rnd-unit) +tumble_most)) axis (rnd-way) half (* (rnd-unit) +double_pi)
		s (sin half))
	(cat way (doubles (cos half) (* s (first axis)) (* s (second axis)) (* s (third axis)))))

(defun field-place ()
	; (field-place) -> doubles
	;a place for a cluster's middle or a loose rock as the field is made:
	;anywhere in the field, or, rock_place (eye forward right up near far
	;spread) given, a benchmark's, in the view ahead of the eye, as near as
	;near to as far as far, as wide as spread each way, as likely anywhere
	;in it, so all the field is seen
	(ifn rock_place
		(doubles (* (rnd-unit) +field) (* (rnd-unit) +field) (* (rnd-unit) +field))
		(bind '(eye ahead right up near far spread) rock_place)
		(defq d (+ near (* (- far near) (pow (rnd-unit) +third)))
			a (* spread (- (* +double_2 (rnd-unit)) +double_1)) b (* spread (- (* +double_2 (rnd-unit)) +double_1))
			way (nums-add ahead (nums-add (nums-scale right a) (nums-scale up b)))
			at (nums-add eye (nums-scale way (/ d (sqrt (nums-dot way way))))))
		(apply (const doubles) (map (# (- %0 (* +field (floor (/ %0 +field))))) at))))

(defun make-rock (at vel bulk)
	; (make-rock at vel bulk) -> rock
	;a rock (at vel bulk kind spin patch shove) at a place, drifting, of
	;a size: its kind, its tumble, rock-tumble, the patch of the moon's map
	;on it, where and how much, at random, and the shove that is still to
	;move it out of another it has sunk into, none
	(list at vel bulk (random +rock_kinds) (rock-tumble)
		(doubles (rnd-unit) (rnd-unit) (+ +patch_least (* +patch_spread (rnd-unit))))
		(doubles +double_0 +double_0 +double_0)))

(defun field-wrap (v)
	; (field-wrap v) -> double
	;a place's number back in the box, as the box goes on every way
	(cond ((< v +double_0) (+ v +field)) ((>= v +field) (- v +field)) (v)))

(defun orbit-at (middle vel big small)
	; (orbit-at middle vel big small) -> (at vel)
	;a place and a drift for a small rock in orbit round a big one at
	;middle, drifting: clear of it, going round it, across the way out at
	;the speed the big one's pull holds it there, with its softness, a
	;little more or less, so its orbit is an ellipse, some of them dipping
	;close, and their orbits crossing, so they meet and crunch
	(defq way (rnd-way) out_by (+ big small +orbit_gap (* +orbit_spread (rnd-unit)))
		round (vec-norm (vec-cross-3d way (rnd-way)))
		hold (sqrt (/ (* +pull big big big out_by) (+ (* out_by out_by) +pull_soft))))
	(list (apply (const doubles) (map (# (field-wrap (+ %0 (* %1 out_by)))) middle way))
		(nums-add (nums-add vel (nums-scale round (* hold (+ +orbit_hold_least (* +orbit_hold_spread (rnd-unit))))))
			(nums-scale way (* (- (rnd-unit) +double_1/2) +orbit_wander)))))

(defun make-rocks ()
	; (make-rocks) -> rocks
	;the rocks of the field: clusters, each a big rock with smaller ones in
	;orbit round it, drifting together, orbit-at, each cluster kept, the
	;numbers of its rocks, to put them in orbit again; and the rest loose,
	;anywhere, each its own way. Sizes most of them middling and a few big,
	;as asteroids are
	(defq out (list) starts (nums))
	(setq clusters (list) cluster_info (list))
	(times +clusters
		(defq middle (field-place)
			vel (nums-scale (rnd-way) (* +drift_most (rnd-unit)))
			big (+ +big_least (* +big_spread (rnd-unit))) members (list (length out)))
		(push out (make-rock middle (cat vel) big))
		(push starts +start_big)
		(times (+ 5 (random 7))
			(defq small (+ +small_least (* +small_spread (rnd-unit) (rnd-unit))))
			(bind '(at go) (orbit-at middle vel big small))
			(push members (length out))
			(push out (make-rock at go small))
			(push starts +start_small))
		(push clusters members))
	(setq rock_hits (fill (nums) +rock_count 0) rock_parting (fill (nums) +rock_count 0))
	(while (< (length out) +rock_count)
		(push starts +start_loner)
		(push out (make-rock (field-place)
			(nums-scale (rnd-way) (* +drift_most (+ +loner_drift_least (* +loner_drift_spread (rnd-unit)))))
			(+ +loner_least (* +loner_spread (rnd-unit) (rnd-unit))))))
	(setq rock_start starts)
	out)

(defun rock-start-size (i)
	; (rock-start-size i) -> bulk
	;a size of the range rock i began in, a cluster's big rock, a small one
	;of a cluster or a loner, make-rocks, so a rock sent away and made again
	;keeps the field's sizes as it began, and its mass
	(defq start (elem-get rock_start i))
	(cond
		((= start +start_big) (+ +big_least (* +big_spread (rnd-unit))))
		((= start +start_small) (+ +small_least (* +small_spread (rnd-unit) (rnd-unit))))
		((+ +loner_least (* +loner_spread (rnd-unit) (rnd-unit))))))

(defun way-from-eye (at eye)
	; (way-from-eye at eye) -> doubles
	;the way from the eye, or any place, to a place, the shortest, as the
	;box goes on every way, the world's own, lib/physics
	(collide-near-of (nums-sub at eye) +field_round))

(defun out-of-sight? (at eye far)
	; (out-of-sight? at eye far) -> :t | :nil
	;is a place further from the eye than far
	(> (nums-dot (defq r (way-from-eye at eye)) r) (* far far)))

(defun field-apart (a b)
	; (field-apart a b) -> double
	;how far apart two places are, round the field
	(sqrt (nums-dot (defq d (way-from-eye a b)) d)))

(defun cluster-mass (members)
	; (cluster-mass members) -> (middle velocity bulk reach)
	;a cluster as it is, no rock of it special: the middle of its mass, a
	;place round the field from the place of the first, the velocity of
	;its mass, as big as one rock of all of it, and how far it reaches
	;from its middle, its furthest rock's far side
	(defq from (elem-get (elem-get rocks (first members)) +asteroid_at) m +double_0
		sum (doubles +double_0 +double_0 +double_0) going (doubles +double_0 +double_0 +double_0))
	(each (lambda (i)
			(enum-bind +asteroid (elem-get rocks i) at vel bulk)
			(defq w (* bulk bulk bulk))
			(setq m (+ m w))
			(nums-add sum (nums-scale (way-from-eye at from) w) sum)
			(nums-add going (nums-scale vel w) going))
		members)
	(defq mid (apply (const doubles) (map (const field-wrap) (nums-add from (nums-scale sum (recip m)))))
		reach +double_0)
	(each (lambda (i)
			(enum-bind +asteroid (elem-get rocks i) at bulk kind)
			(setq reach (max reach (+ (field-apart at mid) (* bulk (elem-get kind_reach kind))))))
		members)
	(list mid (nums-scale going (recip m)) (pow m +third) reach))

(defun cluster-of (c)
	; (cluster-of c) -> :nil | (middle velocity bulk reach hazard)
	;cluster c's account of itself, as it was last kept, clusters-summarise:
	;the middle of its mass, its velocity, as big as one rock of all of it,
	;how far it reaches, and its hazard, its mass by its count; :nil if
	;empty
	(if (< c (length cluster_info)) (elem-get cluster_info c)))

(defun clusters-summarise ()
	; (clusters-summarise)
	;each cluster's account of itself kept as it is now, so what looks at a
	;cluster reads it, never works it out: the middle of its mass, its
	;velocity, its bulk and reach, cluster-mass, and its hazard, its bulk by
	;its count of rocks to the +nuke_count_bias, so a heap broken up is the
	;more hazardous, its mass the same; :nil for an empty one. Kept in place, the same doubles, so a
	;buoy drawn to its cluster's velocity follows it as it changes
	(while (< (length cluster_info) (length clusters)) (push cluster_info :nil))
	(each (lambda (members)
			(defq c (!) info (elem-get cluster_info c))
			(if (empty? members)
				(elem-set cluster_info c :nil)
				(bind '(mid vel bulk reach) (cluster-mass members))
				(defq hazard (* bulk (pow (n2d (length members)) +nuke_count_bias)))
				(cond
					(info
						(nums-scale mid +double_1 (elem-get info +account_mid))
						(nums-scale vel +double_1 (elem-get info +account_vel))
						(elem-set info +account_bulk bulk) (elem-set info +account_reach reach) (elem-set info +account_hazard hazard))
					((elem-set cluster_info c (list mid vel bulk reach hazard))))))
		clusters))
(defun rock-body (i bulk)
	; (rock-body i bulk)
	;rock i's body's numbers, of its size; the dust of space slowing it
	;only when it goes faster than +rock_cruise, a rock blasted away
	;coming down to it in a few seconds, so it may be caught in a cluster
	;again, the drift and orbits below it as they are
	(. mover :set i :mass (* bulk bulk bulk) :spin_top (min +spin_most (/ +rim_most bulk))
		:bounce +bounce :grind +grind :grip +grip :rate +shove_rate :drag +rock_drag :cruise +rock_cruise
		;how hard it pulls, as its mass, and a big one, pulled by other big
		;ones' pulls as it pulls them, the pair pulled the once
		:pull (* bulk bulk bulk) :pulls_back (>= bulk +pull_least)))

(defun buoy-follow (i)
	; (buoy-follow i)
	;buoy i's body kept by its cluster, its velocity drawn to the velocity
	;of the cluster's mass, its account's, kept as the cluster changes, if
	;it is on station and not coming to it, over a while, so a knock
	;carries it off before it settles; coming to a station, its own; and of
	;no cluster, or one gone empty, drawn to rest, so it never coasts on
	;with the way it had
	(enum-bind +marker (elem-get buoys i) station coming)
	(defq info (and station (cluster-of station)))
	(. mover :set (+ (length rocks) i) :rate +shove_rate :drag (if (= coming 0) +buoy_settle +double_0)
		:flow (if (= coming 0) (and info (elem-get info +account_vel)))))

(defun rock-shape (kind)
	; (rock-shape kind) -> shape
	;a kind of rock's shape in the world, baked of its mesh, or till that
	;has come a ball as far as it reaches
	(ifn (elem-get kind_shapes kind) (list :sphere (elem-get kind_reach kind))))

(defun rock-pull (i)
	; (rock-pull i)
	;rock or buoy i's pull, a sense round it as far as a pull reaches, of
	;the rocks, looked at every +pull_every rounds
	(. physics :sense i :pull +pull_reach +type_rock (* +meet_parts +pull_every)))

(defun rocks-touch (i ri j rj way depth &optional ease)
	; (rocks-touch i ri j rj way depth [ease])
	;two rocks touching, reaching ri and rj, way from i to j, depth how far
	;one is in the other: if coming together, bounced apart by their
	;mover's hit, the bigger moved the less, losing some of their speed,
	;grinding and gripping so each is set turning, heard, a crunch as big
	;as the smaller of the two; and
	;shoved apart so they do not sink into each other: a pair is met once
	;in +meet_parts frames, so the shove is eased in over the frames till
	;the next, not a jump, ease of it if not all
	(when (< (defq closing (. mover :hit i j way depth ri rj ease)) +double_0)
		(++ bumps)
		(defq at (elem-get (elem-get rocks i) +asteroid_at))
		(push hits (list (+ (first at) (* (first way) ri)) (+ (second at) (* (second way) ri))
			(+ (third at) (* (third way) ri)) (neg closing) (min ri rj)))))

(defun rocks-met (i j way depth stands)
	; (rocks-met i j way depth stands)
	;two rocks the world says touch, rocks-touch, each as far as its bound
	;reaches: the pieces of a rock just broken parting, slowly, shoved
	;apart but a little each time
	(rocks-touch i (. physics :reach i) j (. physics :reach j) way depth
		(if (or (> (elem-get rock_parting i) meet_now) (> (elem-get rock_parting j) meet_now)) +part_ease)))

(defun field-physics (&optional again)
	; (field-physics [again]) -> physics
	;the world of the field's rocks and buoys, lib/physics, round as the
	;field is, cells of the fine grid's size, made again when they are
	;new, or if asked: each rock a thing sharing its place, drift, tumble
	;and shove, of its kind's shape so big, turned as it tumbles, as heavy
	;as its size cubed, its spin held by its size, bouncing, grinding and
	;gripping as rocks do, met with those near it every +meet_parts steps;
	;one big enough to pull, its pull; each buoy a thing after them, kept
	;by its cluster, as heavy as the least big rock, so what meets it is
	;bounced off it, not it off its station, a ball till its mesh has come,
	;buoys-shaped. Two rocks that touch are the field's,
	;rocks-met, and what is in a pull gathered, rocks-collide; a rock and a buoy the
	;world's own bounce and shove. Both meet a thing of +type_ship too, the
	;app's ship, and of +type_visitor, its visitor, things of this world of
	;kinds and handlers of the app's
	(unless (and physics (not again) (eql (first physics_of) rocks) (eql (second physics_of) buoys))
		(setq physics (Physics +field_round (/ +field (n2d +fine_side)) +meet_parts)
			physics_of (list rocks buoys) mover (. physics :mover))
		(. physics :on :rock :rock (lambda (i j way depth stands) (rocks-met i j way depth stands)))
		;the rocks in each pull gathered a step, pulled together, rocks-collide
		(setq pull_pairs (. physics :gather :pull :rock))
		(each (lambda (rock)
				(enum-bind +asteroid rock at vel bulk kind spin shove)
				(defq i (. physics :add :rock at (rock-shape kind) :scale bulk :vel vel :spin spin :shove shove
					:type +type_rock :mask (const (bit-mask +type_rock +type_buoy +type_ship +type_visitor))))
				(rock-body i bulk)
				(if (>= bulk +pull_least) (rock-pull i)))
			rocks)
		(each (lambda (buoy)
				(enum-bind +marker buoy at vel shove)
				(. physics :add :buoy at (list :sphere +double_1) :vel vel :shove shove
					:mass (* +big_least +big_least +big_least) :type +type_buoy :mask (const (bit-mask +type_rock +type_ship +type_visitor))
					:pull (* +buoy_pull +buoy_pull +buoy_pull))
				(buoy-follow (!)))
			buoys))
	physics)

(defun field-mover ()
	; (field-mover) -> mover
	;the mover of the field's world, (field-physics), the app's ship and
	;missiles bodies of it too, after the rocks and the buoys
	(. (field-physics) :mover))

(defun rock-spin (i ax ay az)
	; (rock-spin i ax ay az)
	;rock i's tumble turned faster about a way by so much, no faster than
	;its surface going round no faster than +rim_most, so a big rock, much
	;the heavier, spins the slower, and none faster than +spin_most in all
	(. (field-mover) :spin i (doubles ax ay az)))

(defun cluster-again (c eye far)
	;a cluster's rocks put in orbit round the middle of its mass again,
	;going as its mass goes, their tumbles calmed: a cluster settled into a
	;heap made lively again; its heaviest left where it is, near its
	;middle. Only those out of sight, further from the eye than far, and to
	;a place out of sight: one blown near the eye stays, not to be seen to
	;go, nor one seen to come
	(enum-bind +account (cluster-of c) mid vel bulk)
	(defq members (elem-get clusters c) heavy (reduce (lambda (h i) (if (> (elem-get (elem-get rocks i) +asteroid_bulk) (elem-get (elem-get rocks h) +asteroid_bulk)) i h))
		members (first members)))
	(each (lambda (i)
			(defq rock (elem-get rocks i))
			(bind '(new_at new_vel) (orbit-at mid vel bulk (elem-get rock +asteroid_bulk)))
			(enum-bind +asteroid rock at vel spin)
			(when (and (/= i heavy) (out-of-sight? at eye far) (out-of-sight? new_at eye far))
				(nums-scale new_at +double_1 at)
				(nums-scale new_vel +double_1 vel)
				(each! (# (elem-set spin (!) %0)) (list (nums-scale (rnd-way) (* (rnd-unit) +tumble_most))))))
		members))

(defun buoy-station (c)
	; (buoy-station c) -> (at vel)
	;where a buoy keeps station at a cluster, just outside the middle of
	;its mass and the swarm round it, and its drift, its mass's, so it goes
	;along with the cluster, of its account
	(enum-bind +account (cluster-of c) mid vel bulk)
	(defq way (rnd-way) out_by (+ (* bulk +station_reach) +station_gap (* +station_spread (rnd-unit))))
	(list (apply (const doubles) (map (# (field-wrap (+ %0 (* %1 out_by)))) mid way)) (cat vel)))

(defun buoy-again (cluster eye far)
	;the buoy of a cluster, if it has one, put back on station, if it is
	;out of sight, further from the eye than far
	(each (lambda (buoy)
			(when (and (eql (elem-get buoy +marker_station) cluster) (nempty? (elem-get clusters cluster))
					(out-of-sight? (elem-get buoy +marker_at) eye far))
				(bind '(at vel) (buoy-station cluster))
				(nums-scale at +double_1 (elem-get buoy +marker_at))
				(nums-scale vel +double_1 (elem-get buoy +marker_vel))
				(field-mover)
				(buoy-follow (!))))
		buoys))

(defun clusters-refresh (eye far)
	;a cluster at random put in orbit again, cluster-again, if it is out of
	;sight, its middle further from the eye than far, so it is never seen
	;to happen; a few tries for one that is. One a nuke has shattered all
	;the rocks of is empty, and passed over
	(defq tries 5)
	(while (> tries 0)
		(defq cluster (random (length clusters)) members (elem-get clusters cluster))
		(cond
			((and (defq info (cluster-of cluster)) (out-of-sight? (elem-get info +account_mid) eye far))
				(cluster-again cluster eye far) (buoy-again cluster eye far) (setq tries 0))
			((-- tries)))))

(defun clusters-merge ()
	; (clusters-merge)
	;two clusters whose middles have come together, nearer than +merge_near,
	;the heaps run into one another, made one, never by how far a heap
	;reaches, so the few rocks a nuke leaves flung wide do not make one of
	;a cluster far off, the one with a buoy keeping it, so a heap
	;has one middle; the other left empty, and its buoys of the one made,
	;as many as +gather_most of them there, so buoys fall in together but
	;never seek one another out, any more losing interest. One pair at a
	;time
	(defq taken (map (# (elem-get %0 +marker_station)) buoys) masses (map (lambda (&ignore) (cluster-of (!))) clusters) pair :nil)
	(each (lambda (a)
			(when (and (not pair) a)
				(defq ia (!))
				(each! (lambda (b)
						(when (and (not pair) b)
							(defq d (way-from-eye (first b) (first a)))
							(if (< (nums-dot d d) (const (* +merge_near +merge_near)))
								(setq pair (list ia (!))))))
					(list masses) (inc ia))))
		masses)
	(when pair
		(bind '(ia ib) pair)
		(and (find ib taken) (not (find ia taken)) (setq pair (list ib ia)))
		(bind '(keep gone) pair)
		(elem-set clusters keep (cat (elem-get clusters keep) (elem-get clusters gone)))
		(elem-set clusters gone (list))
		(defq there (reduce (lambda (n buoy) (if (eql (elem-get buoy +marker_station) keep) (inc n) n)) buoys 0))
		(each (lambda (buoy)
				(when (and (eql (elem-get buoy +marker_station) gone) (< there +gather_most))
					(elem-set buoy +marker_station keep)
					(++ there)
					(field-mover)
					(buoy-follow (!))))
			buoys)))

(defun rocks-move (dt)
	; (rocks-move dt)
	;the rocks and buoys on, their world's: each by its drift and as much
	;of its shove as eases in, kept in the box, tumbling as it does, and
	;the world's bounds kept as they do
	(. (field-physics) :move dt))

(defun rock-parting? (i now)
	; (rock-parting? i now) -> :t | :nil
	;is rock i a piece of a rock just broken, still parting
	(and rock_parting (< i (length rock_parting)) (> (elem-get rock_parting i) now)))

(defun rocks-blast (place from to &optional reach strength calm)
	; (rocks-blast place from to [reach strength calm]) -> num
	;a blast at a place, its front of pressure gone on from from to to out
	;from it: each rock the front has passed over in that thrown out from
	;the middle, as hard as the pressure on its face, so the less the
	;further, a missile's as the square of how far out, a nuke's straight,
	;and the less the bigger the rock, its face as its size squared and its
	;weight cubed, a big one moved little and a small one far; and set
	;tumbling the faster, as an uneven face takes the pressure, along the
	;spin it has, or about a way across the way out if it has none. How
	;many it moved. Nothing is broken, the rocks only go. Of +blast_reach and
	;+blast_strength if not said, a missile's. A calm blast, a nuke's, first takes each rock's
	;spin down to +blast_calm of it, so a heap it breaks settles. The pieces
	;of a rock just broken, parting, a missile's passes over, left to be hit
	;again; a nuke's throws them out with the rest
	(defq moved 0 reach (ifn reach +blast_reach) strength (ifn strength +blast_strength) now (field-time)
		count (length rocks))
	;only the rocks the front can have come to, those the world has near
	;the place, in their order, not every rock there is
	(each (lambda (i)
			(enum-bind +asteroid (elem-get rocks i) at vel bulk spin)
			(defq out (way-from-eye at place) d (sqrt (+ (nums-dot out out) +double_1)))
			;the pieces of a rock just broken left by a missile's, to be hit again
			(when (and (>= d from) (< d to) (< d reach) (or calm (not (rock-parting? i now))))
				;a missile's pressure falling off as the square of how far out, and
				;no faster a kick than +blast_kick_most, so a small rock by a big
				;one struck is knocked about, not out of its cluster; a nuke's
				;straight, its far reach thrown the harder, and no faster than
				;+nuke_kick_most, so its smallest pieces are seen to fly
				(defq k (- +double_1 (/ d reach))
					by (min (/ (* strength (if calm k (* k k))) bulk) (if calm +nuke_kick_most +blast_kick_most)))
				(. (field-mover) :push i out (/ by d))
				(if calm (each! (# (elem-set spin (!) (* %0 +blast_calm))) (list spin) +whirl_rate_first +whirl_turn_first))
				;its tumble along the spin it has, so blast on blast spins it
				;up, and only one all but still is set going about a way
				;across the way out, at random
				(defq w (sqrt (+ (* (first spin) (first spin)) (* (second spin) (second spin)) (* (third spin) (third spin)))))
				(bind '(ax ay az) (if (> w +double_1/20)
					(doubles (/ (first spin) w) (/ (second spin) w) (/ (third spin) w))
					(vec-norm (vec-cross-3d out (rnd-way)))))
				(defq turn (* (min by +blast_turn_most) +blast_spin))
				(rock-spin i (* ax turn) (* ay turn) (* az turn))
				(++ moved)))
		(sort (filter (# (< %0 count)) (map (const first) (. (field-physics) :near place (min reach to) +type_rock)))
			(const -)))
	moved)

(defun rock-at (place)
	; (rock-at place) -> :nil | rock
	;the rock a place is in, if any, as its bound is in the world, the
	;world's to say
	(defq n (length rocks))
	(some (lambda ((i &ignore)) (if (< i n) (elem-get rocks i))) (. (field-physics) :near place +double_0 +type_rock)))

(defun rock-strike (rock place way)
	;a rock struck at a place by something going way, of length 1: spun
	;about the way across from its middle to where it was struck and the
	;way, as hard as it was struck off its middle, the smaller the faster;
	;struck through its middle, not spun
	(enum-bind +asteroid rock at bulk kind)
	(bind '(ax ay az) (nums-scale (vec-cross-3d (way-from-eye place at) way)
		(/ +strike_spin (* bulk bulk (elem-get kind_reach kind)))))
	(rock-spin (find rock rocks) ax ay az))

(defun rocks-near (eye ahead)
	; (rocks-near eye ahead) -> ((rx ry rz dx dy dz reach) ...)
	;the rocks near enough to the eye to matter to its way, and not behind
	;it, ahead its way, each where it is from the eye, nearest, its drift,
	;and how far it reaches
	;those the world has in the box that far round the eye, in their order
	(defq out (list) count (length rocks))
	(each (lambda (i)
			(enum-bind +asteroid (elem-get rocks i) at vel bulk kind)
			(bind '(rx ry rz) (defq r (way-from-eye at eye)))
			(and (< (abs rx) +look_far) (< (abs ry) +look_far) (< (abs rz) +look_far)
				(> (nums-dot r ahead) (neg (* bulk +behind_bulks)))
				(push out (list rx ry rz (first vel) (second vel) (third vel) (* bulk (elem-get kind_reach kind))))))
		(sort (filter (# (< %0 count)) (map (const first)
			(. (field-physics) :within (list :box +look_far +look_far +look_far) eye +type_rock))) (const -)))
	out)

(defun way-clear (near vx vy vz)
	; (way-clear near vx vy vz) -> (least next)
	;how near, past their reach, the ship going at vx vy vz comes to the
	;nearest two of the near rocks in the time it looks ahead, the nearest
	;and the next: two near is a gap between them; +look_far for none
	(defq least +look_far next +look_far)
	(each (lambda ((rx ry rz dx dy dz reach))
			(defq wx (- dx vx) wy (- dy vy) wz (- dz vz)
				ww (+ (* wx wx) (* wy wy) (* wz wz) (const (/ +double_1 (n2d 1000000))))
				t (max +double_0 (min +look_time (/ (neg (+ (* rx wx) (* ry wy) (* rz wz))) ww)))
				cx (+ rx (* wx t)) cy (+ ry (* wy t)) cz (+ rz (* wz t))
				clear (- (sqrt (+ (* cx cx) (* cy cy) (* cz cz))) reach))
			(cond
				((< clear least) (setq next least least clear))
				((< clear next) (setq next clear))))
		near)
	(list least next))

(defun thread-start (eye speed want right up thrill &optional last)
	; (thread-start eye speed want right up thrill [last]) -> thread
	;a choice of the way to go begun, made a few headings at a time,
	;(thread-step), so no frame has all of it: the rocks near, the speed,
	;the way wanted and its across and up, whether a tour guide's, the
	;heading tried next, the best yet and its score, and the clearest
	(list (rocks-near eye want) speed want right up thrill 0 want :nil +double_0 want last))

(defun thread-step (thread count)
	; (thread-step thread count) -> thread | doubles
	;so many more headings of a choice tried, round the way wanted, as far
	;as +thread_cone from it, of those that clear every rock by
	;+thread_safe: with thrill, a tour guide's, the one through the tightest
	;gap, the two rocks it passes nearest the nearer each other, the way
	;wanted only to choose between those alike, threading the needle; else
	;the nearest the way wanted. With none that clear them, the one that
	;clears them the most; but the last heading chosen, last, if it still
	;clears them and the best is not clearly better. The thread, or with all
	;tried, the way chosen
	(bind '(near speed want right up thrill at best best_score most most_way last) thread)
	(each! (lambda ((across upward))
			(defq way (vec-norm (nums-add want (nums-add (nums-scale right across) (nums-scale up upward))))
				off (+ (abs across) (abs upward)))
			(bind '(least next) (way-clear near (* speed (first way)) (* speed (second way)) (* speed (third way))))
			(when (> least most) (setq most least most_way way))
			(when (>= least +thread_safe)
				(defq score (if thrill (+ (min next +gap_most) (* off +thrill_weight)) off))
				(when (or (not best_score) (< score best_score)) (setq best way best_score score))))
		(list thread_offsets) at (min (length thread_offsets) (+ at count)))
	(setq at (+ at count))
	(cond
		((< at (length thread_offsets))
			(list near speed want right up thrill at best best_score most most_way last))
		(best_score
			;the last heading kept if it still clears them and the best is not
			;clearly better, so two as good do not swap from choice to choice
			(defq keep :nil)
			(when last
				(bind '(least next) (way-clear near (* speed (first last)) (* speed (second last)) (* speed (third last))))
				(when (>= least +thread_safe)
					(defq d (nums-sub last want) off (+ (abs (nums-dot d right)) (abs (nums-dot d up)))
						score (if thrill (+ (min next +gap_most) (* off +thrill_weight)) off))
					(if (<= score (+ best_score (if thrill +thread_keep_gap +thread_keep))) (setq keep last))))
			(ifn keep best))
		(most_way)))

(defun make-buoys ()
	; (make-buoys) -> buoys
	;the marker buoys of the field, each (at vel hazard colour station
	;calm over armed coming shove), calm how many looks running it has read
	;calm, over how many it has read too crowded, buoy-look, armed when it
	;was armed to go nuclear, 0 if not, minus when it rests till after
	;going nuclear, the app's, coming when it comes to
	;its station, buoys-bring, 0 if it is not coming, and shove the way out
	;of a rock it is in still to go, buoy-look:
	;most at the swarms, a buoy keeping station at each of the first
	;clusters, station its number, buoy-station, and a few in open space
	;between, marking the safe way, drifting slowly. Their hazard is 0 till
	;looked at, buoy-look
	(clusters-summarise)
	(defq out (list))
	(each! (lambda (&ignore)
			(bind '(at vel) (buoy-station (!)))
			(push out (list at vel +double_0 (cat +buoy_green) (!) 0 0 0 0 (doubles +double_0 +double_0 +double_0))))
		(list clusters) 0 (min +buoys_at_swarms (length clusters)))
	(while (< (length out) +buoys)
		(push out (list (doubles (* (rnd-unit) +field) (* (rnd-unit) +field) (* (rnd-unit) +field))
			(nums-scale (rnd-way) (+ +buoy_drift_least (rnd-unit))) +double_0 (cat +buoy_blue) :nil 0 0 0 0
			(doubles +double_0 +double_0 +double_0))))
	out)

(defun buoys-move (dt)
	;each buoy's light's colour eased toward the colour of its hazard, calm
	;green at a swarm, ice blue in open space; one come to its station,
	;buoys-bring, kept by its cluster's big rock from then. Where each goes
	;is the field's mover's, rocks-move
	(defq now (field-time) k (min +double_1 (* dt +buoy_ease)))
	(each (lambda (buoy)
			(enum-bind +marker buoy hazard colour station coming)
			(when (and (/= coming 0) (> now coming))
				(elem-set buoy +marker_coming 0)
				(field-mover)
				(buoy-follow (!)))
			(defq want (if (< hazard +double_1/2)
					(vec-lerp (if station +buoy_green +buoy_blue) +buoy_yellow (* hazard +double_2))
					(vec-lerp +buoy_yellow +buoy_red (* (- hazard +double_1/2) +double_2))))
			(each! (# (elem-set colour (!) (+ %1 (* k (- %0 %1))))) (list want colour)))
		buoys))

(defun buoy-look (i)
	;a buoy's hazard, 0 to 1, of the rocks round it, how many within
	;+buoy_round and how near the nearest, green to red. A rock it is in
	;the world shoves it out of, buoys-shaped and rocks-collide
	(defq buoy (elem-get buoys i) at (elem-get buoy +marker_at) count 0 nearest +buoy_round n (length rocks))
	;the rocks round it the world's to find, those whose middles are
	(each (lambda ((j &ignore))
			(when (< j n)
				(defq rock (elem-get rocks j) rock_at (elem-get rock +asteroid_at))
				(enum-bind +asteroid rock bulk kind)
				(defq r (way-from-eye rock_at at) d (sqrt (+ (nums-dot r r) +double_1)))
				(when (< d +buoy_round)
					(++ count)
					(setq nearest (min nearest (- d (* bulk (elem-get kind_reach kind))))))))
		(. (field-physics) :near at +buoy_round +type_rock))
	;crowded, from one rock round it, at most yellow orange; red for a rock
	;within +buoy_close, the redder the closer; and how many looks running
	;it has been calm; and how many its cluster has been too big to leave,
	;its account's hazard +nuke_hazard or more, its mass by its count, so a
	;heap shot to pieces is the nearer going, and one nuked, its mass gone,
	;the further
	(defq hazard (max (* +crowd_hazard (max +double_0 (min +double_1 (/ (n2d (- count 1)) +crowd_full))))
			(if (< nearest +buoy_close) (- +double_1 (/ nearest +close_hazard)) +double_0)))
	(elem-set buoy +marker_hazard hazard)
	(elem-set buoy +marker_calm (if (< hazard +buoy_calm) (inc (elem-get buoy +marker_calm)) 0))
	(elem-set buoy +marker_over (if (and (defq station (elem-get buoy +marker_station)) (defq info (cluster-of station))
			(>= (elem-get info +account_hazard) +nuke_hazard))
		(inc (elem-get buoy +marker_over)) 0)))

(defun buoys-bring (eye far)
	; (buoys-bring eye far)
	;the nearest cluster in sight with no buoy given one, if it has rocks
	;enough to hold a buoy's interest, +interest_least, from out of sight,
	;further from the eye than far: one at a swarm gone calm, else one in
	;open space; put out past where buoys are drawn, beyond the cluster from
	;the eye, and flown in to its station, as fast as +bring_speed, so it is
	;seen to come; one at a time
	(unless (some (# (/= (elem-get %0 +marker_coming) 0)) buoys)
		(defq taken (map (# (elem-get %0 +marker_station)) buoys) best :nil best_far +rock_far)
		(each (lambda (members)
				(when (and (>= (length members) +interest_least) (defq info (cluster-of (!))))
					(defq to (way-from-eye (elem-get info +account_mid) eye) by (sqrt (nums-dot to to)))
					(and (not (find (!) taken)) (< by best_far) (setq best (!) best_far by))))
			clusters)
		(defq gone (some (lambda (buoy)
				(and (elem-get buoy +marker_station) (>= (elem-get buoy +marker_calm) +calm_looks) (out-of-sight? (elem-get buoy +marker_at) eye far) buoy))
			buoys))
		(unless gone
			(setq gone (some (lambda (buoy) (and (not (elem-get buoy +marker_station)) (out-of-sight? (elem-get buoy +marker_at) eye far) buoy))
				buoys)))
		(when (and best gone)
			(bind '(at vel) (buoy-station best))
			(defq to (way-from-eye at eye) by (sqrt (nums-dot to to))
				from (nums-add eye (nums-scale to (/ (+ +rock_far +bring_beyond) (max by +double_1))))
				long (/ (- (+ +rock_far +bring_beyond) by) +bring_speed))
			(each! (# (elem-set (elem-get gone +marker_at) (!) (field-wrap %0)))
				(list from))
			(nums-add vel (nums-scale (nums-sub to (nums-sub from eye)) (recip long)) (elem-get gone +marker_vel))
			(elem-set gone +marker_hazard +double_0)
			(elem-set gone +marker_station best)
			(elem-set gone +marker_calm 0)
			(elem-set gone +marker_coming (+ (field-time) (n2i (* long +micro))))
			(field-mover)
			(buoy-follow (find gone buoys)))))

(defun buoys-restation (eye far)
	;a buoy whose cluster has fewer rocks than +interest_least, lost
	;interest in it, or at a swarm that has read calm for +calm_looks looks
	;running, put on station at the cluster of the most rocks with no
	;buoy, as the auto pilot chooses its runs, and no fewer than
	;+interest_least, else it stays: one that lost interest in sight flown
	;off to it, seen to go,
	;both out of sight, further from the eye than far, so it is never seen
	;to go or come; one at a time. Those in open space stay, the safe way
	(defq lost (some (lambda (buoy)
			(and (elem-get buoy +marker_station) (= (elem-get buoy +marker_coming) 0)
				(< (length (elem-get clusters (elem-get buoy +marker_station))) +interest_least) buoy))
		buoys)
		calm (or lost (some (lambda (buoy)
			(and (elem-get buoy +marker_station) (= (elem-get buoy +marker_coming) 0) (>= (elem-get buoy +marker_calm) +calm_looks)
				(out-of-sight? (elem-get buoy +marker_at) eye far) buoy))
		buoys)) unseen (and calm (out-of-sight? (elem-get calm +marker_at) eye far)))
	(when calm
		(defq taken (map (# (elem-get %0 +marker_station)) buoys) best :nil most -1)
		(each (lambda (members)
				(and (not (find (!) taken)) (>= (length members) +interest_least) (defq info (cluster-of (!)))
					(or (not unseen) (out-of-sight? (elem-get info +account_mid) eye far))
					(> (length members) most)
					(setq best (!) most (length members))))
			clusters)
		(when best
			(bind '(at vel) (buoy-station best))
			(elem-set calm +marker_hazard +double_0)
			(elem-set calm +marker_station best)
			(elem-set calm +marker_calm 0)
			(if unseen
				(progn
					(nums-scale at +double_1 (elem-get calm +marker_at))
					(nums-scale vel +double_1 (elem-get calm +marker_vel)))
				;seen to lose interest, it flies off to its new station, as one
				;brought flies in
				(defq to (way-from-eye at (elem-get calm +marker_at)) by (sqrt (nums-dot to to)) long (/ by +bring_speed))
				(nums-add vel (nums-scale to (recip (max long +double_1/2))) (elem-get calm +marker_vel))
				(elem-set calm +marker_coming (+ (field-time) (n2i (* long +micro)))))
			(field-mover)
			(buoy-follow (find calm buoys)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a rock hit by a missile: knocked, and after enough hits broken into
; pieces, the pieces rocks borrowed from out of sight, so the field keeps
; as many as it has; the smallest shattered and sent out of sight
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun buoys-shaped (shape size drop)
	; (buoys-shaped shape size drop)
	;the buoy's mesh come, its shape baked of it: each buoy of it in the
	;world, so big, hung from its lamp, drop below it along its way up and
	;on to the middle of its shape, turned as it is, buoy_turns; met by
	;the rocks, not their pulls, and by the ship. And its gravity, a pull
	;as a big rock's, met as theirs are
	(bind '(mid fit bound) shape)
	(defq hung (list (nums-sub mid (doubles +double_0 (/ drop size) +double_0)) fit bound) n (length rocks))
	(field-physics)
	(each (lambda (buoy turn)
			(defq i (+ n (!)))
			(.-> physics (:follow i turn) (:shape i hung size))
			(if (empty? (. physics :senses i)) (rock-pull i)))
		buoys buoy_turns))

(defun rocks-shaped (kind shape reach)
	; (rocks-shaped kind shape reach)
	;a kind of rock's mesh come, its shape baked of it and how far it
	;reaches: each rock of it of that shape in the world, so big
	(elem-set kind_shapes kind shape)
	(elem-set kind_reach kind reach)
	(field-physics)
	(each (lambda (rock) (if (= (elem-get rock +asteroid_kind) kind) (. physics :shape (!) shape))) rocks))

(defun rock-resize (i bulk)
	; (rock-resize i bulk)
	;rock i made so big, in the world as big, its pull let go of when it
	;is too small to pull
	(defq rock (elem-get rocks i))
	(elem-set rock +asteroid_bulk bulk)
	(field-physics)
	(rock-body i bulk)
	(. physics :scale i bulk)
	(defq pulls (. physics :senses i))
	;too small, its pull let go of, big enough with none, one given it
	(cond
		((< bulk +pull_least) (each (# (. physics :unsense %0)) pulls))
		((empty? pulls) (rock-pull i))))

(defun rock-leave (i)
	; (rock-leave i)
	;a rock no more of its cluster
	(setq clusters (map (lambda (members) (filter (# (/= %0 i)) members)) clusters)))

(defun rock-away (i eye far)
	; (rock-away i eye far)
	;rock i out of sight, further from the eye than far, drifting and
	;tumbling a way of its own, no hits taken, its shove gone
	(enum-bind +asteroid (elem-get rocks i) at vel spin shove)
	(defq to (doubles (* (rnd-unit) +field) (* (rnd-unit) +field) (* (rnd-unit) +field)) tries 10)
	(while (and (> (-- tries) 0) (not (out-of-sight? to eye far)))
		(setq to (doubles (* (rnd-unit) +field) (* (rnd-unit) +field) (* (rnd-unit) +field))))
	(nums-scale to +double_1 at)
	(nums-scale (rnd-way) (* +drift_most (rnd-unit)) vel)
	(each! (# (elem-set spin (!) %0)) (list (nums-scale (rnd-way) (* (rnd-unit) +tumble_most))))
	(nums-scale +doubles_zero3 +double_1 shove)
	(elem-set rock_hits i 0))

(defun rock-donors (n eye far)
	; (rock-donors n eye far) -> (i ...)
	;up to n rocks to borrow, all out of sight, none near: loners, of no
	;cluster, first, then those of a swarm; from a place in the field by
	;chance
	(defq of (fill (nums) (length rocks) 0) loners (list) swarm (list) from (random (length rocks)))
	(each (lambda (members) (each (lambda (m) (elem-set of m 1)) members)) clusters)
	(each! (lambda ()
			(defq i (% (+ from (!)) (length rocks)))
			(and (out-of-sight? (elem-get (elem-get rocks i) +asteroid_at) eye far)
				(push (if (= (elem-get of i) 0) loners swarm) i)))
		'() 0 (length rocks))
	(slice (cat loners swarm) 0 (min n (+ (length loners) (length swarm)))))

(defun rocks-pool (eye far)
	; (rocks-pool eye far)
	;the rocks out of sight to borrow, kept for the field's rocks as they
	;are, made again each second and as a strike finds it gone: loners of
	;no cluster last, so taken first, rock-donors. A strike takes from its
	;end, looking each is out of sight still, and gives back to it each rock
	;it sends away, so no strike looks over the field
	(setq rock_pool (reverse (rock-donors (length rocks) eye far)) rock_pool_of rocks))

(defun strike-owners ()
	; (strike-owners) -> nums
	;each rock's cluster, -1 of none, for a strike to look up and change as
	;it goes, made the once
	(defq owner (fill (nums) (length rocks) -1))
	(each (lambda (members)
			(defq c (!))
			(each (lambda (i) (elem-set owner i c)) members))
		clusters)
	owner)

(defun strike-leave (i owner)
	; (strike-leave i owner)
	;rock i no more of its cluster, of the strike's owners, only its own
	;cluster's members gone over
	(when (>= (defq c (elem-get owner i)) 0)
		(elem-set clusters c (filter (# (/= %0 i)) (elem-get clusters c)))
		(elem-set owner i -1)))

(defun rock-split (i k eye far c pool owner sized)
	; (rock-split i k eye far c pool owner sized) -> (i ...)
	;rock i broken into k of the next size down, rocks borrowed from out of
	;sight, taken from the pool of them, (rock-donors), loners last so
	;taken first, flying apart from where it was, of cluster c, or of none
	;if -1; it sent away out of sight and made again a size of the range it
	;began in, rock-start-size, or with none to borrow only made smaller.
	;The strike's owners kept, and each rock made a new size marked in
	;sized, its world and mover made so the once as the strike ends,
	;rocks-damage. The pieces, those borrowed, or it alone
	(defq rock (elem-get rocks i) piece (* (elem-get rock +asteroid_bulk) (pow (recip (n2d k)) +third)))
	(elem-set rock_hits i 0)
	;where it was and how it went, kept, as it may be sent away
	(enum-bind +asteroid rock at vel kind)
	(defq from (cat at) going (cat vel) donors (list))
	(while (and (< (length donors) k) (defq j (pop pool)))
		(if (out-of-sight? (elem-get (elem-get rocks j) +asteroid_at) eye far) (push donors j)))
	(if (empty? donors)
		(elem-set rock +asteroid_bulk piece)
		(strike-leave i owner) (rock-away i eye far) (push pool i)
		(elem-set rock +asteroid_bulk (rock-start-size i)))
	(elem-set sized i 1)
	(each (lambda (j)
			(defq piece_rock (elem-get rocks j))
			(enum-bind +asteroid piece_rock at vel spin shove)
			(defq way (rnd-way) off (* piece (elem-get kind_reach kind) +split_off))
			(strike-leave j owner)
			(elem-set piece_rock +asteroid_kind kind)
			(elem-set piece_rock +asteroid_bulk piece)
			(elem-set sized j 1)
			(nums-add from (nums-scale way off) at)
			(nums-add going (nums-scale way +split_kick) vel)
			(each! (# (elem-set spin (!) %0)) (list (nums-scale (rnd-way) (* (rnd-unit) +tumble_most))))
			(nums-scale +doubles_zero3 +double_1 shove)
			(elem-set rock_hits j 0)
			(elem-set rock_parting j (+ (field-time) +part_long))
			;of the cluster it broke in, as the clusters are now
			(when (>= c 0) (push (elem-get clusters c) j) (elem-set owner j c)))
		donors)
	(if (empty? donors) (list i) donors))

(defun rocks-damage (struck eye far)
	; (rocks-damage struck eye far) -> ((place how) ...)
	;rocks struck, ((i hits) ...): a missile's one hit on the rock it meets,
	;or a nuke's on each in its core, rocks-in-core. Each takes its hits,
	;and when it has as many as one for each +hit_bulk of its size, it is
	;broken into two or three of the next size down, rock-split, of its
	;cluster, once: a strike breaks each rock it meets the once, and none
	;it has made, a piece or one made again, is struck again by it, the
	;hits over let go of; one whose pieces would be smaller
	;than +piece_least shattered, sent out of sight and made again a size
	;of the range it began in, so the field keeps its sizes and its mass. No rock of a cluster special. Where each
	;broke and how, :split or :shatter
	;the rocks to borrow the field's pool, rocks-pool, made now if it is
	;gone, each rock sent away given back to it, out of sight; each rock's
	;cluster the once, as a rock first breaks; and each rock made a new
	;size made so in the world the once, as the strike ends
	(defq out (list) owner :nil sized :nil)
	(unless (and rock_pool (eql rock_pool_of rocks) (nempty? rock_pool)) (rocks-pool eye far))
	(defq pool rock_pool)
	(each (lambda ((i hits))
			;one this strike has made already, a piece or one made again,
			;not struck again
			(unless (and sized (= (elem-get sized i) 1))
				(defq rock (elem-get rocks i) bulk (elem-get rock +asteroid_bulk) hits (+ hits (elem-get rock_hits i))
					need (max 1 (n2i (ceil (/ bulk +hit_bulk)))) k (+ 2 (random 2))
					piece (* bulk (pow (recip (n2d k)) +third)))
				(cond
					((< hits need) (elem-set rock_hits i hits))
					;too small to break, shattered, none borrowed to be sent back
					((< piece +piece_least)
						(unless owner (setq owner (strike-owners) sized (fill (nums) (length rocks) 0)))
						(push out (list (cat (elem-get rock +asteroid_at)) :shatter))
						(strike-leave i owner)
						(rock-away i eye far)
						(elem-set rock +asteroid_bulk (rock-start-size i))
						(elem-set sized i 1)
						(push pool i))
					(:t (push out (list (cat (elem-get rock +asteroid_at)) :split))
						(unless owner (setq owner (strike-owners) sized (fill (nums) (length rocks) 0)))
						(rock-split i k eye far (elem-get owner i) pool owner sized)))))
		struck)
	(if sized (each! (lambda (s rock) (if (= s 1) (rock-resize (!) (elem-get rock +asteroid_bulk)))) (list sized rocks)))
	out)

(defun rocks-in-core (place)
	; (rocks-in-core place) -> ((i hits) ...)
	;the rocks a nuke at a place strikes, each whose middle is nearer than
	;+nuke_core, the world's to find, every one as hard as breaks it,
	;split or shattered, rocks-damage; the smallest first, so those
	;shattered are in the pool the splits after borrow their pieces from
	(defq out (list) n (length rocks))
	(each (lambda ((i &ignore))
			(when (< i n)
				(enum-bind +asteroid (elem-get rocks i) at bulk)
				(if (< (nums-dot (defq d (way-from-eye at place)) d) (const (* +nuke_core +nuke_core)))
					(push out (list i (max 1 (n2i (ceil (/ bulk +hit_bulk)))))))))
		(. (field-physics) :near place +nuke_core +type_rock))
	(sort out (# (if (< (elem-get (elem-get rocks (first %0)) +asteroid_bulk) (elem-get (elem-get rocks (first %1)) +asteroid_bulk)) -1 1)))
	out)

(defun clusters-reseed (eye far)
	; (clusters-reseed world eye far)
	;a cluster left empty, merged or nuked away, sent out again, by chance,
	;+reseed_chance for each empty, so a field run down fills the sooner: a
	;middle at a place out of sight, drifting a way of its own, and rocks
	;borrowed from out of sight, loners first, rock-donors, as many as it
	;happens, one made big there and the rest put in orbit round it,
	;orbit-at, as the field began; so it keeps its clusters and its sizes
	;and never peters out. None if too few rocks are out of sight
	(defq empty (filter (const empty?) clusters))
	(when (and (nempty? empty) (< (rnd-unit) (* (n2d (length empty)) +reseed_chance)))
		(defq c (some (# (if (empty? %0) (!))) clusters) tries 10
			middle (doubles (* (rnd-unit) +field) (* (rnd-unit) +field) (* (rnd-unit) +field)))
		;out of sight by as far as its rocks may orbit, so none is seen to come
		(defq far (+ far (const (+ +big_least +big_spread +small_least +small_spread +orbit_gap +orbit_spread))))
		(while (and (> (-- tries) 0) (not (out-of-sight? middle eye far)))
			(setq middle (doubles (* (rnd-unit) +field) (* (rnd-unit) +field) (* (rnd-unit) +field))))
		(when (and (out-of-sight? middle eye far)
				(>= (length (defq donors (rock-donors (+ 6 (random 7)) eye far))) +interest_least))
			(defq vel (nums-scale (rnd-way) (* +drift_most (rnd-unit))) big (+ +big_least (* +big_spread (rnd-unit))))
			(each (lambda (j)
					(defq n (!))
					(defq rock (elem-get rocks j) small (elem-get rock +asteroid_bulk))
					(rock-leave j)
					(if (= n 0) (rock-resize j big))
					(bind '(new_at new_vel) (if (= n 0) (list middle vel) (orbit-at middle vel big small)))
					(enum-bind +asteroid rock at vel spin shove)
					(nums-scale new_at +double_1 at)
					(nums-scale new_vel +double_1 vel)
					(each! (# (elem-set spin (!) %0)) (list (nums-scale (rnd-way) (* (rnd-unit) +tumble_most))))
					(nums-scale +doubles_zero3 +double_1 shove)
					(elem-set rock_hits j 0))
				donors)
			(elem-set clusters c (cat donors)))))

(defun clusters-tend ()
	; (clusters-tend)
	;the clusters kept the heaps round their middles: each rock of one
	;further than +member_far from its middle no more of it, flung or
	;drifted off, every one each time; and of +tend_sample rocks by chance,
	;a loose one nearer than +member_near to a cluster's middle of the
	;nearest such, come in
	(defq masses (map (lambda (&ignore) (if (defq info (cluster-of (!))) (elem-get info +account_mid))) clusters)
		of (fill (nums) (length rocks) -1))
	(each (lambda (members)
			(defq c (!) mid (elem-get masses c))
			(elem-set clusters c (filter (lambda (i)
					(cond
						((and mid (> (field-apart (elem-get (elem-get rocks i) +asteroid_at) mid) +member_far)) :nil)
						((elem-set of i c))))
				members)))
		clusters)
	(times +tend_sample
		(defq i (random (length rocks)) at (elem-get (elem-get rocks i) +asteroid_at) best :nil near +member_near)
		(when (< (elem-get of i) 0)
			(each (lambda (mid)
					(and mid (< (defq d (field-apart at mid)) near) (setq best (!) near d)))
				masses)
			(when best
				(push (elem-get clusters best) i)
				(elem-set of i best)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the rocks meeting by lib/physics: what touches and what pulls is the
; world's to say, a part of them each frame; what it does is the field's
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun rocks-world ()
	; (rocks-world) -> collide
	;the world of the rocks and buoys as they are, made again,
	;(field-physics), its Collide, for what looks: what is near a place,
	;what a ray meets
	(. (field-physics :t) :collide))

(defun rocks-collide (dt)
	; (rocks-collide dt)
	;the rocks the world says touch this frame bounced, rocks-met, and
	;those in a big one's pull, or a buoy's, pulled, all of the frame's
	;together, the mover's, (:attract): each two toward the other as much
	;as the other is big, a buoy as a rock +buoy_pull big, no further than
	;a pull reaches, the pair of two big ones the once; dt the frame's
	;seconds, a pair's for as many frames as its test stands for. A rock
	;and a buoy, the buoy the lighter shoved off it, the world's own
	(field-physics)
	(setq meet_now (field-time))
	(. physics :meet)
	(. mover :attract pull_pairs +pull_reach +pull_soft (* +pull dt)))

;module, what the app and the tests use: its own numbers, prebound into
;its functions as they are made, go with it
(export-symbols
	'(field_away field_held rocks clusters cluster_info buoys buoy_turns physics physics_of mover pull_pairs meet_now hits bumps kind_reach kind_shapes rock_hits rock_parting rock_start rock_pool rock_pool_of rock_place thread_offsets
	+rock_kinds +rock_count +field +field_round +clusters +meet_parts +rock_far +fade_near +fade_far
	+buoys +station_reach +buoy_red +buoy_green +buoy_blue +calm_looks +nuke_looks +nuke_hazard +rim_most +spin_most
	+blast_front +blast_reach +blast_strength +blast_kick_most +nuke_kick_most
	field-time field-hold field-physics field-mover rnd way-from-eye field-apart out-of-sight? cluster-mass cluster-of clusters-summarise clusters-merge clusters-reseed clusters-tend make-rocks make-buoys rock-at rock-spin rock-strike
	rocks-blast rocks-damage rocks-in-core rocks-pool rocks-world rocks-shaped buoys-shaped rocks-collide rocks-move clusters-refresh
	cluster-again buoy-follow buoy-look buoys-move buoys-bring buoys-restation thread-start thread-step))
(env-pop)
