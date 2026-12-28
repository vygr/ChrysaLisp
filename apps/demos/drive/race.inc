;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a race: the cars on a circuit and how each is driven, the same in the app
; and in a race run with nothing drawn, to train a driver on
;
; Every car is driven the one way, the auto pilot steering for it: its
; path planned from where it is, a curve to where it is committed to be,
; then a curve to its line pulled across the road as far as its lane asks,
; (car-route), and steered along it as far as its grip lets it, too fast
; for a bend run wide, (car-advance), never up to the car in its way. What
; drives it, a brain, gives its lane and its foot, x and y, each -1 to
; 1, as the user's pointer and buttons give them, from where that car is
; and what it sees, never the view's: x where across the road it keeps,
; from one edge through the middle to the other, its line its own to find,
; y where its one foot is, the throttle above 0, the brake below, off both
; at 0, rolling. It brakes for a bend itself,
; or runs wide: the user's pointer and buttons, or a network, that sees
; the road ahead and the cars about it, never a line it is given, its own
; line its to find.
; A car may instead be steered by its wheel, (race-wheel), its two
; settings its wheel and its foot: the user's car driven by hand so, and
; the drivers trained to be.
;
; A race is (circuit line line_ks plan cars), each of the circuit's
; samples: how far across its line is, how sharp, and how fast its plan.
; A car is a list of its fields, +car_ below. so far round, s, is metres
; round the circuit from its start, on and on past a lap.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./circuit.inc")
(import "./line.inc")
(import "./livery.inc")
(import "lib/nav/race_records.inc")
(import "lib/nn/rl.inc")

(enums +race 0
	(enum circuit cars))

;a car: so far round, its speed, how far it has gone since the grid, how
;far its wheels have turned, the side it stood on the grid, its paint
;and second colour, floats, the least gap it keeps to the car in front,
;how fast it breathes and where in its breath it is;
;how far across the road it is, how fast across a metre round it goes,
;its way from the world's x, the path it planned last, how far it pulls
;its line to the right, -1 to 1, how sharp its path bends here, and
;whether it is braking; how many times it has touched another car, and
;whether it is touching one now; how many steps it has made, so one
;moved before another in a step knows if that one has moved yet; where
;its one foot is, -1 to 1, the brake all the way down to the throttle all
;the way, 0 off both; its gear, 0 the first; what its driver last
;asked, (x y), and how many steps since, (race-nn); the car in its
;way as its route was planned, (car-route), for its advance; and how long
;more it is held to a crawl, having run off
(enums +car 0
	(enum s v gone spin side colours gap rate breath
		across slope angle route lane k braking touch touching steps
		foot gear asked ask block held wheel))

(defq
	;how many steps of a race a driver's ask is held, a tenth of a second,
	;as it learnt, train.inc's +learn_hold
	+race_hold 3
	;how far a car is committed ahead, seconds of its speed and at least;
	;how far ahead its path meets its line, at least past that, at most,
	;and seconds of its speed; how far inside the road's edge it aims;
	;half its width; how far either side of it its path's bend is taken,
	;at least and seconds of its speed
	+commit_time +double_1/2 +commit_least +double_4
	+path_least (n2d 25) +path_most (n2d 180) +path_time +double_2
	+aim_inside +double_1/2 +car_half (n2d 1.05)
	+bend_least +double_8 +bend_time (n2d 0.25)
	;how fast a car's lane goes to the one wanted, a second, and how
	;eased; how wide a car is to another, how long; how far it takes up
	;its line and lane from the grid; the gap it never comes
	;inside, and how hard it closes up to the car in front
	+lane_rate +double_2 +lane_ease +double_3
	;a car steered by its wheel, (race-wheel): how far its front wheels turn
	;on full lock, radians, and the tightest it then turns, 1 over the
	;radius, theirs over its wheelbase, 3.6 m
	+wheel_lock (n2d 0.6) +wheel_k (n2d 0.19)
	;and the speed at which its lock is half, less the faster, (race-lock)
	+lock_fade (n2d 25)
	;a car steered by its wheel: how much of its speed it loses a second
	;on the grey past the kerb, how much of its way into its barrier it is
	;turned from, and how far into the grey the barrier is, its side then
	;inside a tunnel's walls, 1 m past the kerb, chunk.inc's +tube_side, and
	;a bridge's parapet; the kerb slows it not at all, (car-advance)
	+barrier_drag +double_1 +barrier_turn (n2d 3) +grey_wide (n2d 0.8)
	;how many touches running squarely into another's back counts, steered
	;by its wheel, (touch-blame)
	+touch_rear 3
	;how much slower than the car it ran into a car steered by its wheel
	;bounces, of how fast it was closing on it, (car-advance)
	+bump_back +double_1
	;how hard a car steered by its wheel turns, m/s² across, before its
	;tyres scrub its speed, (car-advance), and so the fastest it takes a
	;bend without, (race-top)
	+grip_comfort (n2d 30)
	;how much of the air's and the road's drag a car steered by its wheel
	;feels coasting, its foot off both, (car-speed)
	+coast_share (n2d 0.1)
	;the fastest a foot moves, of its -1 to 1 a second, so none stamps
	;from the brake to the throttle in no time; and how hard a car rolling
	;off both pedals slows, m/s each second, its drag past it
	+foot_most +double_4 +car_roll (n2d 0.2)
	;its gearbox, every car's, changed for it in no time, as F1's, its
	;gears' tops *gear_tops*: the revs, of the limit, its power is most at,
	;and how little of it at the least; how hard its engine brakes it at
	;the limit, m/s each second, less as the square of its revs, off the
	;throttle; and the most revs a change down under full braking leaves
	;it at
	+rev_peak (n2d 0.88) +power_least (n2d 0.05) +engine_brake (n2d 6) +rev_down (n2d 0.95)
	;as a semi-automatic box changes: the revs, of the limit, it changes up
	;at with the throttle a touch down, the limit with it all the way; of
	;those, the revs of the gear below it changes down at, so it never
	;hunts; and rolling, off both, the revs of the gear below it changes
	;down at
	+gear_light (n2d 0.55) +gear_back (n2d 0.9) +gear_coast (n2d 0.75)
	+car_wide (n2d 1.9) +car_long (n2d 5.4) +line_merge (n2d 300)
	+gap_floor (n2d 0.3) +gap_pull +double_1 +gap_time (n2d 0.05) +gap_breath (n2d 0.6)
	;how far ahead a car in another's way can matter to it, (car-in-way):
	;one further leaves its follower more than 151 m of gap, past which
	;(car-follow) gives +car_top whatever its speed, as the root of 2
	;+car_brake by it is past +car_top, its gap at most 11.3 m and 0.05 s of
	;+car_top more, and no step of it comes near it, so further is as none
	+way_far (n2d 250)
	;how far its wheels are, and the most they turn in a step, under
	;half a spoke's, so they are seen to turn on
	+race_wheel_r (n2d 0.36) +spin_step (n2d 0.28)
	;the grid: how far behind the start line its front slot is, and how
	;far apart its slots are, F1's 8 m, more than a car and the least gap
	;it keeps, so when its two columns close into one line no car is on
	;another
	+grid_front (n2d 6.5) +grid_gap (n2d 8)
	;how far a car may be into the side of another before it is pushed
	;off, how much of how far past that it is pushed off a second, and
	;the fastest it is pushed off, m/s, so cars drive apart, not jump
	+touch_give (n2d 0.2) +touch_spring (n2d 5) +touch_push (n2d 1.2)
	;how much of the gap left to the room it keeps beside another a car
	;may close a second, so its closing slows to nothing as it comes up
	;beside it, not stopped in a step; and how fast its way across the
	;road, its slope, may turn a second, so it is seen to steer
	+touch_close (n2d 4) +slope_turn (n2d 0.9)
	;the deepest a car may be into the side of another, past which it is
	;held out at once, whatever its way
	+touch_deepest (n2d 1.5)
	;how much of its speed a car loses a second on the kerb, past the road's
	;edge, circuit.inc's +kerb_wide of it either side; and run off it, held
	;to the kerb's outside as in a gravel trap, at once no faster than a
	;crawl, m/s, never stopped, and held to it so many seconds after, its
	;way turned so far back to the road, so it rejoins: run off, a car is
	;held back, and the bend it ran wide on costs it far more than its
	;brakes would have, so the wall is never a brake to use
	+kerb_slow (n2d 1) +off_crawl (n2d 12) +off_hold (n2d 3) +off_back (n2d 0.1)
	;how much of the pull across a car asks past its grip its tyres scrub
	;off its speed, sliding, and the most, m/s each second, far less than
	;its brakes; how far past its grip it slides, and how much of its grip
	;it has sliding, till it is back inside it
	+grip_scrub +double_1 +scrub_most (n2d 8) +grip_past (n2d 1.03) +grip_sliding (n2d 0.8)
	;the most a car's way turns from the road's, radians, and the least step
	;round its way is taken as, metres, so a car still divides by none
	+slope_most (n2d 1.2) +step_least (n2d 0.01)
	;how near a car's width it is still touching, so one held against
	;another is one touch, not one a step
	+touch_near (n2d 0.05)
	;the room a car leaves beside another it steers towards, so it comes
	;up beside it and does not touch
	+side_room (n2d 0.3)
	;how far behind another a car may be and still be alongside it, F1's
	;rule: its front axle at least by the other's mirrors, 1.8 m ahead of
	;its middle and 0.3 m ahead of the other's
	+alongside_by (n2d 1.5))

(defun race-make (circuit)
	; (race-make circuit) -> race
	;a race on a circuit, no cars yet
	(list circuit (list)))

(defun car-make (s side colours gap rate)
	; (car-make s side colours gap rate) -> car
	;a car still on the grid so far round, on its slot's side
	(list s +double_0 +double_0 +double_0 side colours gap rate +double_0
		side +double_0 +double_0 :nil +double_0 +double_0 :nil 0 :nil 0 +double_0 0
		(list +double_0 +double_0) 0 :nil +double_0 :nil))

;;;;;;;;;;;;;;;;
; the road
;;;;;;;;;;;;;;;;

;the circuit the road was last asked of, and what is read of it: its six
;curves, its step, half its width and how sharp it bends at each sample.
;A car asks where the road is many times a step, and a look up of a field
;of the circuit is half the cost of the asking, so what is read is read
;the once, till another circuit is asked of
(defq race_at_circuit :nil race_at_curves :nil race_at_step :nil race_at_half :nil race_at_ks :nil)

(defmacro race-read (race)
	; (race-read race)
	;what is read of a race's circuit, read if it is not the one last asked of
	(static-qq (unless (eql (defq c (elem-get ,race +race_circuit)) race_at_circuit)
		(setq race_at_circuit c race_at_curves (map (# (. c :find %0)) '(:xs :zs :hs :txs :tzs :banks))
			race_at_step (. c :find :step) race_at_half (* (. c :find :width) +double_1/2)
			race_at_ks (. c :find :ks)))))

(defun race-mix (race vs s)
	; (race-mix race vs s) -> double
	;a value of each sample, vs, so far round, s, between the samples on a
	;curve through them, not a line from each to the next, (curve-mix)
	(race-read race)
	(curve-mix vs (/ s race_at_step)))

(defun race-at (race s across)
	; (race-at race s across) -> doubles
	;where on the road so far round, so far across from its middle, on the
	;road's bank there, no further out than its edge: the six curves of
	;it at the one place, in one call, (curve-mixes)
	(race-read race)
	(bind '(x z h tx tz bank) (curve-mixes race_at_curves (/ s race_at_step)
		(doubles +double_0 +double_0 +double_0 +double_0 +double_0 +double_0)))
	(doubles (- x (* tz across)) (+ h (* bank (max (neg race_at_half) (min race_at_half across)))) (+ z (* tx across))))

(defun race-angle (race s)
	; (race-angle race s) -> double
	;the way the road goes so far round, from the world's x, turning to the
	;right as it grows, of its way's samples, (curve-angle)
	(race-read race)
	(curve-angle (elem-get race_at_curves 3) (elem-get race_at_curves 4) (/ s race_at_step)))

(defun race-field (race cars)
	; (race-field race cars) -> cars
	;the race's cars, each pointing the way the road goes where it stands,
	;as it is till it is first driven
	(each (# (elem-set %0 +car_angle (race-angle race (elem-get %0 +car_s)))) cars)
	(elem-set race +race_cars cars)
	cars)

(defun race-grid-side (race)
	; (race-grid-side race) -> double
	;how far across from the road's middle a column of the grid is: the
	;middle of its half of the road, so a field starts across the width of
	;the track; never nearer the other column than a car's width, so no car
	;starts touching another, the slots of a column two car lengths apart
	(race-read race)
	(max (* race_at_half +double_1/2) (* (+ +car_wide +touch_near) +double_1/2)))

(defun race-wrap (turn)
	; (race-wrap turn) -> radians
	;a turn the shorter way, -pi to pi
	(cond
		((> turn +double_pi) (- turn +double_2pi))
		((< turn (neg +double_pi)) (+ turn +double_2pi))
		(turn)))

(defun race-turn (race from to)
	; (race-turn race from to) -> radians
	;how far the road turns from so far round to further, the shorter way
	(race-wrap (- (race-angle race to) (race-angle race from))))

(defun race-up (race s across)
	; (race-up race s across) -> doubles
	;up from the road so far round and across, banked with it and climbing
	;with it: square to its way across and its way along, the road's own,
	;whichever way a car on it points, so one turned across it in a crowd
	;sits on it as any other
	(defq up (vec-norm (vec-cross-3d
		(nums-sub (race-at race s (+ across +double_1/2)) (race-at race s (- across +double_1/2)))
		(nums-sub (race-at race (+ s +double_1/2) across) (race-at race (- s +double_1/2) across)))))
	(if (< (second up) +double_0) (nums-scale up +double_-1) up))

(defun race-edge (race)
	; (race-edge race) -> double
	;how far out from the road's middle a car's middle may go
	(race-read race)
	(- race_at_half +car_half))

;;;;;;;;;;;;;;;;
; a car's lane
;;;;;;;;;;;;;;;;

(defun car-bent (race car s edge)
	; (car-bent race car s edge) -> double
	;how far across the road a car keeps: where its lane asks, -1 to 1, from
	;one edge to the other, edge; taken up from the side it stood on the
	;grid over +line_merge, so the field keeps its columns as it goes away
	;and does not cross into itself
	(defq f (min +double_1 (/ (elem-get car +car_gone) +line_merge)))
	(+ (* (max (neg edge) (min edge (elem-get car +car_side))) (- +double_1 f))
		(* (max +double_-1 (min +double_1 (elem-get car +car_lane))) edge f)))

(defun car-path-across (race car plan d)
	; (car-path-across race car plan d) -> (across slope)
	;how far across the road a car's path is so far ahead of where it was
	;planned from, and how fast it goes across: the committed curve, then
	;the curve to the end of its planned part, each a Hermite curve,
	;(curve-hermite), its pulled line past it
	(bind '(s0 a0 m0 cut ac mc len a1 m1 edge) plan)
	(bind '(at way) (cond
		((< d cut) (curve-hermite a0 m0 ac mc cut d))
		((< d len) (curve-hermite ac mc a1 m1 (- len cut) (- d cut)))
		(:t (defq at (car-bent race car (+ s0 d) edge))
			(list at (- (car-bent race car (+ s0 d +double_1) edge) at)))))
	(list (max (neg edge) (min edge at)) way))

(defun car-plan (race car)
	; (car-plan race car) -> (s0 a0 m0 cut ac mc len a1 m1 edge)
	;a car's path from so far round: a curve from how far across the road
	;it is and how fast it goes across a metre round, to where it is
	;committed to be, its last path's so far ahead, (+commit_time); from
	;there a curve to its line pulled as its lane asks, further ahead,
	;(+path_time); and on along that line
	(defq edge (- (race-edge race) +aim_inside) v (elem-get car +car_v) s (elem-get car +car_s)
		across (elem-get car +car_across) slope (elem-get car +car_slope) route (elem-get car +car_route)
		cut (max +commit_least (* v +commit_time))
		len (max (+ cut +path_least) (min +path_most (* v +path_time)))
		a1 (car-bent race car (+ s len) edge))
	(bind '(ac mc) (if route (car-path-across race car route (- (+ s cut) (first route)))
		(list (max (neg edge) (min edge (+ across (* slope cut)))) slope)))
	(list s across slope cut ac mc len a1 (- (car-bent race car (+ s len +double_1) edge) a1) edge))

(defun car-path-point (race car plan d)
	; (car-path-point race car plan d) -> doubles
	;where a car's path is so far ahead of where it was planned from
	(race-at race (+ (first plan) d) (first (car-path-across race car plan d))))

(defun path-k (a b c)
	; (path-k a b c) -> double
	;how sharp a path bends through three places, 1 over its radius, plus to
	;the left as the line's sharpness is
	(defq ab (nums-sub b a) bc (nums-sub c b) ac (nums-sub c a)
		lab (sqrt (+ (* (first ab) (first ab)) (* (third ab) (third ab))))
		lbc (sqrt (+ (* (first bc) (first bc)) (* (third bc) (third bc))))
		lac (sqrt (+ (* (first ac) (first ac)) (* (third ac) (third ac)))))
	(/ (* +double_2 (- (* (first ab) (third bc)) (* (third ab) (first bc)))) (max +k_least (* lab lbc lac))))

(defun car-bend (race car plan)
	; (car-bend race car plan) -> k
	;how sharp a car's path bends here, through where it was a step of its
	;speed back, where it is and a step on
	(defq step (max +bend_least (* (elem-get car +car_v) +bend_time)))
	(path-k (race-at race (- (first plan) step) (- (elem-get car +car_across) (* (elem-get car +car_slope) step)))
		(car-path-point race car plan +double_0) (car-path-point race car plan step)))

;;;;;;;;;;;;;;;;
; the cars about one
;;;;;;;;;;;;;;;;

(defun car-in-way (race car)
	; (car-in-way race car) -> :nil | car
	;the nearest other car in front of a car in its way: its path, where
	;the other is, within a car's width less the give of it, so one closing
	;into a line behind another sees it before it is on it; or touching it
	;and not alongside it, F1's rule, its front axle behind the other's
	;mirrors, so the one ahead has the corner and this one drops in behind
	;it. Alongside, neither is in the other's way: each has a car's width
	;of room, neither steering into the other, (touch-side)
	(defq s (elem-get car +car_s) across (elem-get car +car_across) plan (elem-get car +car_route) out :nil)
	(each (lambda (o)
			(defq by (- (elem-get o +car_s) s) theirs (elem-get o +car_across))
			(and (nql o car) (> by +double_0) (< by +way_far)
				(or (< (abs (- theirs (if plan (first (car-path-across race car plan (+ (- s (first plan)) by))) across)))
						(- +car_wide +touch_give))
					(and (< (abs (- theirs across)) (+ +car_wide +touch_near)) (> by +alongside_by)))
				(or (not out) (< (elem-get o +car_s) (elem-get out +car_s))) (setq out o)))
		(elem-get race +race_cars))
	out)

(defun car-ahead (race car)
	; (car-ahead race car) -> :nil | car
	;the nearest other car in front of a car, wherever across the road
	(defq s (elem-get car +car_s) out :nil)
	(each (lambda (o)
			(and (nql o car) (> (elem-get o +car_s) s)
				(or (not out) (< (elem-get o +car_s) (elem-get out +car_s))) (setq out o)))
		(elem-get race +race_cars))
	out)

(defun car-follow (s target ahead least time)
	; (car-follow s target ahead least time) -> double
	;the speed a car so far round wants of its target, held back by the car
	;ahead, if any: no nearer than least and time of its speed, closing up
	;to that as hard as +gap_pull, and no faster than it could brake from
	;to the car's speed in what is left of the gap, so it never comes up
	;too fast to stop
	(cond
		(ahead
			(defq sa (elem-get ahead +car_s) va (elem-get ahead +car_v) left (- sa s least (* va time)))
			(min target (max +double_0 (+ va (if (> left +double_0)
				(min (* left +gap_pull) (sqrt (* +double_2 +car_brake left))) (* left +gap_pull))))))
		(target)))

(defun car-least (car)
	; (car-least car) -> metres
	;the gap a car keeps to the one in front, its own breathing in and out
	(+ +car_long +gap_floor (* (elem-get car +car_gap)
		(+ +double_1 (* +gap_breath (sin (elem-get car +car_breath)))))))

;;;;;;;;;;;;;;;;
; driving
;;;;;;;;;;;;;;;;

(defun car-route (race car want dt)
	; (car-route race car want dt) -> most
	;a car's lane eased to the one wanted, -1 to 1, and its path planned
	;from where it is, (car-plan), how sharp it bends here, (car-bend), and
	;the fastest it may go, no faster than it can follow the car in its way;
	;steered by its wheel, its top, its foot alone keeping it off the car
	;in its way, no hand on it
	(defq lane (elem-get car +car_lane))
	(elem-set car +car_lane (+ lane (max (neg (* dt +lane_rate)) (min (* dt +lane_rate)
		(* (- want lane) (min +double_1 (* dt +lane_ease)))))))
	(defq plan (car-plan race car))
	(elem-set car +car_route plan)
	(elem-set car +car_k (car-bend race car plan))
	(elem-set car +car_block (car-in-way race car))
	(if (elem-get car +car_wheel) +car_top
		(car-follow (elem-get car +car_s) +car_top (elem-get car +car_block) (car-least car) +gap_time)))

(defun touch-side (from a theirs dt was_touching)
	; (touch-side from a theirs dt was_touching) -> (a hit)
	;how far across a car goes in a step from across, wanting a, beside
	;another at theirs: closing on it no faster than +touch_close of the gap
	;left to a car's width and +side_room a second, so it slows to come up
	;beside it, and never nearer it than it was inside that, so it does not
	;steer into one beside it, nor further into one it touches, and it never
	;goes through it; past the give, pushed off by how far, +touch_spring of
	;it a second, no faster than +touch_push, so the two drive apart; hit if
	;it touches, within a car's width, or +touch_near more if it was
	;touching, so a touch held is one
	(defq side (if (> from theirs) +double_1 +double_-1) was (* (- from theirs) side) want (* (- a theirs) side)
		rel (max want (- was (max +double_0 (* (- was +car_wide +side_room) (min +double_1 (* +touch_close dt))))))
		into (- +car_wide +touch_give rel))
	(if (> into +double_0) (setq rel (+ rel (min into (* (min (* into +touch_spring) +touch_push) dt)))))
	(list (if (= rel want) a (+ theirs (* side rel)))
		(< (min want rel) (if was_touching (+ +car_wide +touch_near) +car_wide))))

(defun touch-blame (car o)
	; (touch-blame car o) -> touches
	;how many touches a car steered by its wheel counts touching another, of
	;where the other is from it: the unit vector to it, along and across the
	;road, dotted with the car's own way, (1 slope) made unit, so 1 dead
	;ahead of it, 0 beside it, below 0 behind it; 1 touch, and +touch_rear
	;less 1 more as far as the other is ahead, all of it squarely into its
	;back
	(defq ds (- (elem-get o +car_s) (elem-get car +car_s)) dx (- (elem-get o +car_across) (elem-get car +car_across))
		m (elem-get car +car_slope)
		ahead (/ (+ ds (* dx m)) (max +double_1/10 (* (sqrt (+ (* ds ds) (* dx dx))) (sqrt (+ +double_1 (* m m)))))))
	(+ 1 (n2i (floor (+ (* (n2d (dec +touch_rear)) (max +double_0 ahead)) +double_1/2)))))

(defun car-s-then (o steps dt)
	; (car-s-then o steps dt) -> double
	;how far round another car is at the end of a step of a car that has
	;made steps: where it is if it has moved in this step already, more
	;steps than that, else where it will be at its speed, so cars moved one
	;after another in a step are seen as at one time
	(if (> (elem-get o +car_steps) steps) (elem-get o +car_s) (+ (elem-get o +car_s) (* (elem-get o +car_v) dt))))

(defun race-lock (v)
	; (race-lock v) -> share
	;how much of its full lock a car steered by its wheel has at speed v,
	;all standing, half at +lock_fade, less the faster, as a car's
	;steering at speed
	(defq q (/ v +lock_fade))
	(/ +double_1 (+ +double_1 (* q q))))

(defun car-advance (race car dt)
	; (car-advance race car dt)
	;a car on along its path, at its speed, as far round as the path's
	;length goes; nearer the back of the car in its way than the gap it
	;keeps, braked as hard as it brakes while faster than that car, which
	;goes on as it was, and never through it, nor moved back; alongside
	;another, never further into it, pushed off if in too far,
	;(touch-side), a touch, its path planned again from where it is; its
	;wheels turned as far as it has rolled
	(defq plan (elem-get car +car_route) v (elem-get car +car_v) s (elem-get car +car_s)
		from_s s from_a (elem-get car +car_across) steps (elem-get car +car_steps)
		here (race-at race s from_a) one (nums-sub (car-path-point race car plan +double_1) here)
		d (/ (* v dt) (max +double_1/10 (sqrt (nums-dot one one))))
		wheel (elem-get car +car_wheel) hit :nil blame 1)
	(bind '(a m) (car-path-across race car plan (+ (- s (first plan)) d)))
	(setq s (+ s d))
	;the car in its way as its route was planned, (car-route), nothing of
	;either moved since: braked out of it, but one steered by its wheel,
	;no hand on it
	(when (and (defq block (elem-get car +car_block)) (> s (- (defq sb (elem-get block +car_s)) (car-least car))))
		(defq vb (elem-get block +car_v))
		(when (and (not wheel) (> v vb))
			(defq braked (max vb (- v (* dt +car_brake))))
			(setq s (+ from_s (* d (/ braked v))) v braked)
			(elem-set car +car_braking :t))
		;in its lane now, not only on its path, never through it; one
		;steered by its wheel run into its back, a touch, bounced off it, as
		;much slower than it as it was closing on it, +bump_back of that
		(when (< (abs (- (elem-get block +car_across) from_a)) (- +car_wide +touch_give))
			(defq to (max from_s (min s (- sb +car_long))))
			(and wheel (< to s) (setq v (max +double_0 (- vb (* +bump_back (max +double_0 (- v vb))))) hit :t blame (max blame (touch-blame car block))))
			(setq s to)))
	;alongside another, never further into it, (touch-side): before its
	;way is turned for a car on its path, after for one steered by its
	;wheel, whose wheel says where it goes and the touch then eases it
	(defq sides (lambda ()
		(each (lambda (o)
				(defq theirs (elem-get o +car_across))
				(when (and (nql o car) (< (abs (- (car-s-then o steps dt) s)) +car_long)
						(or (< (abs (- theirs a)) (+ +car_wide +side_room)) (< (abs (- theirs from_a)) (+ +car_wide +side_room))))
					(bind '(to touch) (touch-side from_a a theirs dt (elem-get car +car_touching)))
					(setq a to)
					(when touch
						(setq hit :t)
						(if wheel (setq blame (max blame (touch-blame car o)))))))
			(elem-get race +race_cars))))
	(unless wheel (sides))
	;its way across turned no faster than +slope_turn a second, from where
	;it was, toward the way it would go, and it goes that way, so a car
	;pushed or held off is seen to steer, its way and where it goes as one,
	;not to jump or slide. Its way in the world, the road's and its own
	;across it, turned no sharper than its grip holds at its speed, less
	;sliding, +grip_sliding of it once past it by +grip_past: too fast for
	;its path or the road, it goes straighter than they do, running wide,
	;its tyres scrubbing its speed by how much more it asks of them, never
	;as hard as its brakes would. Never deeper into another than
	;+touch_deepest
	(defq was_m (elem-get car +car_slope) turn (* +slope_turn dt) step (max (- s from_s) +step_least)
		vv (max (* v v) +double_1) bend (race-turn race from_s s))
	;steered by its wheel, its way across the road turned as far as its
	;wheel turns it in the world, less the road's bend under it, its tyres
	;holding whatever its speed, never sliding, the sharpness its wheels
	;are drawn at, (race-wheel); turned only as far as it goes forward,
	;none standing still
	(setq m (if wheel
		(progn
			(defq k (* wheel +wheel_k (race-lock v)) lat (* v v (abs k)))
			;turning harder than +grip_comfort across, its tyres scrub its
			;speed, +grip_scrub of how much harder, at most +scrub_most, so
			;too fast for a bend it loses more than braking for it would
			(if (> lat +grip_comfort) (setq v (max +double_0 (- v (* dt (min +scrub_most (* +grip_scrub (- lat +grip_comfort))))))))
			(defq h (max (neg +slope_most) (min +slope_most (- (+ (atan was_m) (* k (- s from_s))) bend))))
			(elem-set car +car_k k)
			(/ (sin h) (cos h)))
		(max (- was_m turn) (min (+ was_m turn) (/ (- a from_a) step)))))
	(defq turned (+ bend (- (atan m) (atan was_m))) most (/ (* +car_grip step) vv))
	(if (> (abs turned) (* most +grip_past)) (setq most (* most +grip_sliding)))
	(when (and (not wheel) (> (abs turned) most))
		(defq h (max (neg +slope_most) (min +slope_most (+ (atan was_m) (- (if (> turned +double_0) most (neg most)) bend)))))
		(setq v (max +double_0 (- v (* (min +scrub_most (* +grip_scrub (- (/ (* (abs turned) vv) step) +car_grip))) dt)))
			m (/ (sin h) (cos h))))
	;across as far as its way takes it, a car steered by its wheel only as
	;far as it goes forward
	(setq a (+ from_a (* m (if wheel (- s from_s) step))))
	(if wheel (sides))
	(each (lambda (o)
			(defq theirs (elem-get o +car_across))
			(and (nql o car) (< (abs (- (car-s-then o steps dt) s)) +car_long)
				(< (abs (- a theirs)) +touch_deepest)
				(setq a (+ theirs (if (> from_a theirs) +touch_deepest (neg +touch_deepest))))))
		(elem-get race +race_cars))
	;its path planned again from where it is as a touch begins, not each
	;step it lasts, so it does not fight the one it touches
	(and hit (not (elem-get car +car_touching)) (elem-set car +car_route :nil))
	;a touch counted as it begins, not each step it lasts, as many as its
	;blame, (touch-blame)
	(and hit (not (elem-get car +car_touching)) (elem-set car +car_touch (+ (elem-get car +car_touch) blame)))
	(elem-set car +car_touching hit)
	;on the road or its kerb; run off, held to the kerb's outside, its speed
	;at once a crawl, held to it +off_hold, and its way turned a little back
	;to the road, so it is held back and rejoins; and on the kerb a little
	;slower
	(defq edge (race-edge race) out (+ edge +kerb_wide) held (elem-get car +car_held) wall (if wheel (+ out +grey_wide) out))
	;steered by its wheel, the kerb free, the grey past it treacle,
	;+barrier_drag of its speed a second as long as it is on it, never
	;stopped at once nor held, and a barrier +grey_wide into the grey: held
	;at it, never moved back, its way into it eased away, +barrier_turn a
	;second, so it comes round to run along it, never turned at once
	(and wheel (> (abs a) out) (setq v (* v (max +double_0 (- +double_1 (* +barrier_drag dt))))))
	(when (> (abs a) wall)
		(defq side (if (> a +double_0) +double_1 +double_-1))
		(setq a (* side wall))
		(if wheel
			(if (> (* m side) +double_0) (setq m (* m (max +double_0 (- +double_1 (* +barrier_turn dt))))))
			(setq m (* side (neg +off_back)) held +off_hold)))
	(when (> held +double_0)
		(setq v (min v +off_crawl))
		(elem-set car +car_held (- held dt)))
	(and (not wheel) (> (abs a) edge) (setq v (* v (- +double_1 (* +kerb_slow dt)))))
	(defq moved (* v dt))
	(elem-set car +car_s s)
	(elem-set car +car_v v)
	(elem-set car +car_across a)
	(elem-set car +car_slope m)
	(elem-set car +car_angle (+ (race-angle race s) (atan m)))
	(elem-set car +car_gone (+ (elem-get car +car_gone) moved))
	(elem-set car +car_spin (+ (elem-get car +car_spin) (min (/ moved +race_wheel_r) +spin_step)))
	(elem-set car +car_breath (+ (elem-get car +car_breath) (* dt (elem-get car +car_rate))))
	(elem-set car +car_steps (inc steps)))

;a car's gears, eight, as an F1 car's: the top speed in each, m/s, its
;engine at its limit, a long first and the rest close
(defq *gear_tops* (map (const n2d) '(27.8 36.1 44.4 52.8 61.1 69.4 79.2 95)))

(defun gear-pull (g v)
	; (gear-pull g v) -> m/s each second
	;how hard the engine pulls a car in gear g at speed v, its throttle all
	;the way down, before the air's drag: its power at its revs there, of
	;its power curve, most at +rev_peak, as far as its tyres can, and none
	;past its limit
	(defq r (/ v (elem-get *gear_tops* g)) f (/ (- r +rev_peak) +rev_peak))
	(if (> r +double_1) +double_0
		(min +car_traction (/ (* +car_power (max +power_least (- +double_1 (* f f)))) (max v +double_1)))))

(defun gear-next (g v foot)
	; (gear-next g v foot) -> g
	;the gear a car changes to from g at speed v, its foot where it is, a
	;change at a time, as a semi-automatic box does: up at its limit; on
	;the throttle up at revs the higher the further it is down, from
	;+gear_light to the limit, so its revs build, and down where the gear
	;below's are under +gear_back of those, kicked down so; braking down
	;where the gear below's are under revs the higher the further the
	;brake is down, from +gear_coast to +rev_down, for its engine's
	;braking; rolling, down where the gear below's are under +gear_coast
	(defq top (dec (length *gear_tops*)) revs (/ v (elem-get *gear_tops* g))
		below (if (> g 0) (/ v (elem-get *gear_tops* (dec g))))
		up (+ +gear_light (* (max +double_0 foot) (- +double_1 +gear_light))))
	(cond
		((and (< g top) (or (> revs +double_1) (and (> foot +double_0) (>= revs up)))) (inc g))
		((and below (<= below (cond
				((> foot +double_0) (* up +gear_back))
				((< foot +double_0) (- +gear_coast (* foot (- +rev_down +gear_coast))))
				(+gear_coast))))
			(dec g))
		(g)))

(defun car-speed (car y dt most)
	; (car-speed car y dt most) -> v
	;a car's speed a step on, no more than most, its one foot moved toward
	;y, no faster than +foot_most: above 0 the throttle that far down,
	;below it the brake. It pulls as far as its throttle is down, as hard as
	;its engine does in its gear, (gear-pull), its gears changed for it,
	;(gear-next); brakes as far as its brake is; and off the throttle its
	;engine brakes it, the more of it the less the throttle is down, harder
	;the higher its revs; and the air and +car_roll slow it always. Its
	;gear, foot and whether it is braking kept with its speed
	(defq speed (elem-get car +car_v) was (elem-get car +car_foot)
		gear (gear-next (elem-get car +car_gear) speed was)
		revs (/ speed (elem-get *gear_tops* gear)) step (* dt +foot_most)
		foot (max (- was step) (min (+ was step) (max +double_-1 (min +double_1 (ifn y +double_0)))))
		go (max +double_0 foot) stop (max +double_0 (neg foot)) rolling (+ (* +car_drag speed speed) +car_roll)
		;steered by its wheel, coasting it keeps its speed: no engine
		;braking, and of the air and the road only +coast_share off the
		;throttle, all of them as far as it is down, so a little throttle
		;never slows it more than none
		wheel (elem-get car +car_wheel)
		rolling (if wheel (* rolling (+ +coast_share (* (- +double_1 +coast_share) go))) rolling)
		;all the way down it pulls at least as hard as it did before the
		;air's drag, so it is never held short of what its route lets it
		pull (- (* go (max (+ +double_1/2 rolling) (gear-pull gear speed))) rolling
			(* stop +car_brake) (if wheel +double_0 (* (- +double_1 go) +engine_brake revs revs)))
		v (if (> speed most) (max most (- speed (* dt +car_brake)))
			(max +double_0 (min most (+ speed (* dt pull))))))
	(elem-set car +car_gear gear)
	(elem-set car +car_foot foot)
	(elem-set car +car_braking (or (> stop +double_0) (> speed most)))
	(elem-set car +car_v v)
	v)

(defun race-wheel (race car wheel)
	; (race-wheel race car wheel) -> x
	;a car steered by its wheel, its setting, -1 to 1, not a path to a
	;lane: in the middle it goes straight on, the road bending under it,
	;turned it turns as sharply as its wheel is turned, all of it on lock
	;+wheel_k standing, less the faster, (race-lock), its tyres holding at
	;any speed, (car-advance); and the x to drive it by, (race-drive), where it is
	;across the road, its path planned there only to see the cars in its
	;way
	(elem-set car +car_wheel wheel)
	(max +double_-1 (min +double_1 (/ (elem-get car +car_across) (race-edge race)))))

(defun race-drive (race car x y dt)
	; (race-drive race car x y dt)
	;a car driven a step by its lane and its foot, x and y, -1 to 1, as the
	;pointer and its buttons drive it: its lane eased to x, its path
	;planned, (car-route), its speed of its foot, (car-speed), never up to
	;the car in its way, its bends its own to brake for, or it runs wide;
	;and on along its path, (car-advance)
	(car-speed car y dt (car-route race car x dt))
	(car-advance race car dt))

(defun race-steer (race car wheel foot dt)
	; (race-steer race car wheel foot dt)
	;a car driven a step by its two settings, its steering wheel and its
	;foot, each -1 to 1, as the hand drives one and a network does,
	;(race-wheel) (race-drive)
	(race-drive race car (race-wheel race car wheel) foot dt))

(defun race-frame (race car)
	; (race-frame race car) -> (at forward up right)
	;a car's place on the road and its three ways: forward its way laid on
	;the road's bank, up from the road and to its right
	(defq s (elem-get car +car_s) across (elem-get car +car_across) at (race-at race s across)
		a (elem-get car +car_angle) way (doubles (cos a) +double_0 (sin a))
		up (race-up race s across) forward (vec-norm (nums-sub way (nums-scale up (nums-dot way up)))))
	(list at forward up (vec-norm (vec-cross-3d forward up))))

;;;;;;;;;;;;;;;;
; a network's brain
;;;;;;;;;;;;;;;;

(defq
	;how far ahead a car knows the road, metres, as a driver who has learnt
	;the circuit does, its next bends past where it could see, 480 m some
	;5 s at its top; how far round and how fast the cars it sees about it
	;are taken as all of their range, and how many it sees ahead and
	;behind; how sharp a bend is all of its range, 1 over the least radius
	;of a bend, and how far the road turns all of it, radians
	+sight_ahead ''(10 20 40 80 160 320 480) +sight_reach (n2d 100) +sight_speed (n2d 30) +sight_cars 2
	+sight_k (n2d 15) +sight_turn +double_pi
	;how many numbers a car sees, (car-sight)
	+sight_size 38
	;the least sharpness a bend is taken as, so a straight has none to divide
	+sight_k_least (str-to-double "0.00001"))

(defun sight-clip (v)
	; (sight-clip v) -> double
	(max +double_-1 (min +double_1 v)))

(defun race-sharpest (race from to)
	; (race-sharpest race from to) -> (k at)
	;the sharpest the road bends between so far round from and to, of the
	;circuit's samples, (circuit :ks), and how far round that is, so a
	;hairpin between two places a car looks is seen as sharp as it is
	(race-read race)
	(defq ks race_at_ks n (length ks) step race_at_step
		i0 (n2i (ceil (/ from step))) len (max 1 (- (n2i (floor (/ to step))) i0)) at (num-wrap i0 n)
		seg (if (<= (+ at len) n) (slice ks at (+ at len)) (cat (slice ks at n) (slice ks 0 (- (+ at len) n))))
		a (nums-abs seg) i (find (apply (const max) a) a))
	(list (elem-get seg i) (* (n2d (+ i0 i)) step)))

(defun race-top (k)
	; (race-top k) -> m/s
	;the fastest a car steered by its wheel takes a bend of sharpness k,
	;its lock then, (race-lock), all it has, and no harder across than
	;+grip_comfort, past which its tyres scrub its speed
	(defq a (max (abs k) +sight_k_least) r (/ +wheel_k a))
	(min (sqrt (/ +grip_comfort a)) (if (> r +double_1) (* +lock_fade (sqrt (- r +double_1))) +double_0)))

(defun car-sight (race car)
	; (car-sight race car) -> doubles
	;what a car sees from where it is, its own, never the view's, each of
	;-1 to 1 or near: its speed of its top, how far across the road of its
	;edge, its steering wheel, how far it heads across the road's way, and where its
	;foot is, which moves no faster than +foot_most; at each
	;of +sight_ahead, the road alone, no line it is given: how sharp it
	;bends at its sharpest since the place before, how far it has turned by there from its way here, and how
	;hard it would brake to take that bend on its lock by there, (race-top), of its
	;brakes, as a driver judges a bend coming, so it learns when to brake on
	;any circuit, not where on one: without it, a driver that learnt to brake
	;on one circuit never did on circuits new each lap;
	;and the nearest +sight_cars cars ahead of it and behind, each how far,
	;how far across of the edge and how much faster, one it does not see
	;far and as it is
	(defq s (elem-get car +car_s) v (elem-get car +car_v) edge (race-edge race) out (cap +sight_size (doubles))
		way (race-angle race s) ahead (list) behind (list))
	(push out (/ v +car_top) (sight-clip (/ (elem-get car +car_across) edge)) (ifn (elem-get car +car_wheel) +double_0)
		(sight-clip (elem-get car +car_slope)) (elem-get car +car_foot))
	(defq near +double_0)
	(each (lambda (d)
			;the sharpest bend between the place looked at before and this,
			;(race-sharpest), and how hard it would brake to be at the speed
			;its lock takes that bend by there, of its brakes, below 0 none,
			;as a driver judges it
			(defq at (+ s (n2d d)))
			(bind '(k k_at) (race-sharpest race (+ s near) at))
			(setq near (n2d d))
			(push out (sight-clip (* k +sight_k)) (sight-clip (/ (race-wrap (- (race-angle race at) way)) +sight_turn))
				(sight-clip (/ (- (* v v) (* (defq top (race-top k)) top)) (* +double_2 (max +double_1 (- k_at s)) +car_brake)))))
		+sight_ahead)
	(each (lambda (o)
			(defq by (- (elem-get o +car_s) s))
			(and (nql o car) (< (abs by) +sight_reach)
				(push (if (> by +double_0) ahead behind) (list (abs by) o))))
		(elem-get race +race_cars))
	(each (lambda (near way)
			(setq near (sort near (# (if (< (first %0) (first %1)) -1 1))))
			(times +sight_cars
				(if (< (!) (length near))
					(bind '(by o) (elem-get near (!)))
					(defq by +sight_reach o :nil))
				(push out (* way (/ by +sight_reach))
					(if o (sight-clip (/ (- (elem-get o +car_across) (elem-get car +car_across)) edge)) +double_0)
					(if o (sight-clip (/ (- (elem-get o +car_v) v) +sight_speed)) +double_0))))
		(list ahead behind) (list +double_1 +double_-1))
	out)

(defq
	;what a network's brain gives, lib/nn/rl.inc: its lane and its foot,
	;each a bell's number, and its value
	+race_heads ''((:gauss 2)) +race_outs 3)

(defun race-brain (model params &optional seed spreads keep rate)
	; (race-brain model params [seed spreads keep rate]) -> brain
	;a network of a model, (nn-model), of +sight_size inputs and
	;+race_outs outputs, as a brain, an agent of +race_heads, (rl-agent),
	;its numbers at random of the seed, its spreads' logs given or the
	;agent's own, how much of a try it keeps act to act, none if not
	;given, and its rate of learning, the library's if not; :nil of one of
	;another kind
	(and (= (nn-ins model) +sight_size) (= (nn-outs model) +race_outs)
		(rl-agent model params +race_heads (ifn seed 1) spreads keep rate)))

(defun race-xy (action)
	; (race-xy action) -> (x y)
	;the lane and foot of a brain's act, x and y, each held to -1 to 1
	(bind '(xy) action)
	(list (sight-clip (first xy)) (sight-clip (second xy))))

(defun race-nn (brain race car)
	; (race-nn brain race car) -> (x y)
	;what a network's brain asks of a car, its likeliest, from what the car
	;sees, (car-sight): its two settings, its steering wheel, x, and its
	;foot, y, each held to -1 to 1, (race-steer), asked again each
	;+race_hold steps, as a
	;driver learning acts, held between; none, asks nothing, still on the
	;grid
	(cond
		(brain
			(defq ask (elem-get car +car_ask))
			(if (= ask 0) (elem-set car +car_asked (race-xy (rl-best brain (car-sight race car)))))
			(elem-set car +car_ask (% (inc ask) +race_hold))
			(elem-get car +car_asked))
		((list +double_0 +double_0))))
