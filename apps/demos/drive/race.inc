;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a race: the cars on a circuit and how each is driven, the same in the app
; and in a race run with nothing drawn, to train a driver on
;
; Every car is driven the one way, the auto pilot with a hand on it: its
; path planned from where it is, a curve to where it is committed to be,
; then a curve to its line pulled across the road as far as its lane asks,
; (car-route), and driven along exactly, never sliding, (car-advance), no
; faster than it can take each bend of its path and slow in time, nor up
; to the car in its way. What drives it, a brain, gives only its lane and
; its pace, x and y, each -1 to 1, as a pointer over the picture gives
; them, from where that car is and what it sees, never the view's: x the
; side of the road it pulls its line to, y how fast, faster above a band
; in the middle, its speed held in it, slower below. The rule here,
; (race-rule), its line at its plan's speed by its skill, kept behind the
; car in front; the user's pointer, scaled to the picture; or a network.
; Only the user's car driven by hand is steered by its wheels, and that is
; the app's, handling.inc.
;
; A race is (circuit line line_ks plan cars), each of the circuit's
; samples: how far across its line is, how sharp, and how fast its plan.
; A car is a list of its fields, +car_ below. so far round, s, is metres
; round the circuit from its start, on and on past a lap.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./line.inc")
(import "lib/nn/model.inc")

(enums +race 0
	(enum circuit line line_ks plan cars))

;a car: so far round, its speed, how far it has gone since the grid, how
;far its wheels have turned, how quick it is of the plan, the side it
;stood on the grid, its paint and second colour, floats, the least gap it
;keeps to the car in front, how fast it breathes and where in its breath
;it is, how much faster than its plan it may go up to the car in its way;
;how far across the road it is, how fast across a metre round it goes,
;its way from the world's x, the path it planned last, how far it pulls
;its line to the right, -1 to 1, how sharp its path bends here, and
;whether it is braking; how many times it has touched another car, and
;whether it is touching one now; and how many steps it has made, so one
;moved before another in a step knows if that one has moved yet
(enums +car 0
	(enum s v gone spin skill side colours gap rate breath catch
		across slope angle route lane k braking held clutch touch touching steps))

(defq
	;how far a car is committed ahead, seconds of its speed and at least;
	;how far ahead its path meets its line, at least past that, at most,
	;and seconds of its speed; how far inside the road's edge it aims;
	;half its width; how far apart the places its path is checked for
	;bends are, at least and seconds of its speed, and how many
	+commit_time +double_1/2 +commit_least +double_4
	+path_least (n2d 25) +path_most (n2d 180) +path_time +double_2
	+aim_inside +double_1/2 +car_half (n2d 1.05)
	+safe_least +double_8 +safe_time (n2d 0.25) +safe_places 14
	;how fast a car's lane goes to the one wanted, a second, and how
	;eased; how wide the band of y is in the middle that holds the speed; how wide a car is to another, how long; how far it takes up
	;its line and lane from the grid; the gap it never comes
	;inside, and how hard it closes up to the car in front
	+lane_rate +double_2 +lane_ease +double_3 +pace_band (n2d 0.25)
	;how much y the rule gives a metre a second under the speed it wants
	+rule_gain +double_1
	+car_wide (n2d 1.9) +car_long (n2d 5.4) +line_merge (n2d 300)
	+gap_floor (n2d 0.3) +gap_pull +double_1 +gap_time (n2d 0.05) +gap_breath (n2d 0.6)
	;how far its wheels are, and the most they turn in a step, under
	;half a spoke's, so they are seen to turn on
	+race_wheel_r (n2d 0.36) +spin_step (n2d 0.28)
	;the grid: how far behind the start line its front slot is, and how
	;far apart its slots are, F1's 8 m, more than a car and the least gap
	;it keeps, so when its two columns close into one line no car is on
	;another
	+grid_front (n2d 6.5) +grid_gap (n2d 8)
	;how far a car may be into the side of another before it is pushed
	;off, and how much of how far past that it is pushed off a second
	+touch_give (n2d 0.2) +touch_spring (n2d 5)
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

;the colours of the cars as the app paints them, black, the user's, then
;its liveries in its order, each as one colour: a driver's colour wherever
;it is shown, and of a colour said, the livery the app paints its car; and
;a car of each named by its colour
(defq +livery_argbs ''(0xff101010 0xffb81010 0xff1030a0 0xffff6a05 0xff008478 0xffbdbfc6 0xfff2c705 0xff00471f)
	+livery_names ''("Black" "Red" "Blue" "Orange" "Teal" "Silver" "Yellow" "Green"))

(defun race-make (circuit)
	; (race-make circuit) -> race
	;a race on a circuit with its line, (line-of), and no cars yet
	(list circuit (. circuit :find :line) (. circuit :find :line_ks) (. circuit :find :plan) (list)))

(defun car-make (s skill side colours gap rate catch)
	; (car-make s skill side colours gap rate catch) -> car
	;a car still on the grid so far round, on its slot's side
	(list s +double_0 +double_0 +double_0 skill side colours gap rate +double_0 catch
		side +double_0 +double_0 :nil +double_0 +double_0 :nil +double_0 +double_0 0 :nil 0))

;;;;;;;;;;;;;;;;
; the road
;;;;;;;;;;;;;;;;

(defun race-mix (race vs s)
	; (race-mix race vs s) -> double
	;a value of each sample, vs, so far round, s, between the samples on a
	;curve through them, not a line from each to the next
	(defq c (elem-get race +race_circuit) n (. c :find :n) at (/ s (. c :find :step)) i (n2i (floor at)) f (- at (n2d i))
		p0 (elem-get vs (% (+ (% (dec i) n) n) n)) p1 (elem-get vs (% (+ (% i n) n) n))
		p2 (elem-get vs (% (+ (% (inc i) n) n) n)) p3 (elem-get vs (% (+ (% (+ i 2) n) n) n))
		f2 (* f f) f3 (* f2 f))
	(+ (* p1 (+ (- (* +double_2 f3) (* +double_3 f2)) +double_1)) (* p2 (- (* +double_3 f2) (* +double_2 f3)))
		(* (- p2 p0) +double_1/2 (+ (- f3 (* +double_2 f2)) f)) (* (- p3 p1) +double_1/2 (- f3 f2))))

(defun race-at (race s across)
	; (race-at race s across) -> doubles
	;where on the road so far round, so far across from its middle, on the
	;road's bank there, no further out than its edge
	(defq c (elem-get race +race_circuit))
	(bind '(xs zs hs txs tzs banks) (map (# (. c :find %0)) '(:xs :zs :hs :txs :tzs :banks)))
	(defq tx (race-mix race txs s) tz (race-mix race tzs s) hw (* (. c :find :width) +double_1/2))
	(doubles (- (race-mix race xs s) (* tz across)) (+ (race-mix race hs s) (* (race-mix race banks s) (max (neg hw) (min hw across))))
		(+ (race-mix race zs s) (* tx across))))

(defun race-angle (race s)
	; (race-angle race s) -> double
	;the way the road goes so far round, from the world's x, turning to the
	;right as it grows
	(defq c (elem-get race +race_circuit))
	(atan2 (race-mix race (. c :find :tzs) s) (race-mix race (. c :find :txs) s)))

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
	(max (* (. (elem-get race +race_circuit) :find :width) +double_1/4) (* (+ +car_wide +touch_near) +double_1/2)))

(defun race-up (race s across forward)
	; (race-up race s across forward) -> doubles
	;up from the road so far round and across, banked with it, of a way
	;along it
	(defq up (vector-norm (apply (const doubles) (vector-cross-3d
		(nums-sub (race-at race s (+ across +double_1/2)) (race-at race s (- across +double_1/2))) forward))))
	(if (< (second up) +double_0) (nums-scale up +double_-1) up))

(defun race-edge (race)
	; (race-edge race) -> double
	;how far out from the road's middle a car's middle may go
	(- (* (. (elem-get race +race_circuit) :find :width) +double_1/2) +car_half))

;;;;;;;;;;;;;;;;
; a car's line
;;;;;;;;;;;;;;;;

(defun car-line (race car s)
	; (car-line race car s) -> double
	;how far across the road from its middle a car's line is so far round:
	;the circuit's line as it has taken it up since the grid, and still that
	;much to the side it stood on the grid
	(defq gone (elem-get car +car_gone) f (min +double_1 (/ gone +line_merge)))
	(+ (* (race-mix race (elem-get race +race_line) s) f) (* (elem-get car +car_side) (- +double_1 f))))

(defun car-bent (race car s edge)
	; (car-bent race car s edge) -> double
	;how far across the road a car's line is so far round, pulled towards
	;the side its lane asks, all the way to edge; the lane taken up as the
	;line is, from the grid, so the field keeps its columns as it goes
	;away and does not cross into itself
	(defq line_at (max (neg edge) (min edge (car-line race car s)))
		lane (* (elem-get car +car_lane) (min +double_1 (/ (elem-get car +car_gone) +line_merge))))
	(+ line_at (* (abs lane) (- (if (> lane +double_0) edge (neg edge)) line_at))))

(defun path-curve (a0 m0 a1 m1 len d)
	; (path-curve a0 m0 a1 m1 len d) -> (at way)
	;a Hermite curve across the road, from a0 going across m0 a metre round
	;to a1 going across m1, len round: how far across it is d along it, and
	;how fast it goes across there
	(defq f (/ d len) f2 (* f f) f3 (* f2 f) m0 (* m0 len) m1 (* m1 len))
	(list (+ (* a0 (+ (- (* +double_2 f3) (* +double_3 f2)) +double_1)) (* m0 (+ (- f3 (* +double_2 f2)) f))
			(* a1 (- (* +double_3 f2) (* +double_2 f3))) (* m1 (- f3 f2)))
		(/ (+ (* (- a0 a1) (- (* +double_6 f2) (* +double_6 f))) (* m0 (+ (- (* +double_3 f2) (* +double_4 f)) +double_1))
			(* m1 (- (* +double_3 f2) (* +double_2 f)))) len)))

(defun car-path-across (race car plan d)
	; (car-path-across race car plan d) -> (across slope)
	;how far across the road a car's path is so far ahead of where it was
	;planned from, and how fast it goes across: the committed curve, then
	;the curve to the end of its planned part, its pulled line past it
	(bind '(s0 a0 m0 cut ac mc len a1 m1 edge) plan)
	(bind '(at way) (cond
		((< d cut) (path-curve a0 m0 ac mc cut d))
		((< d len) (path-curve ac mc a1 m1 (- len cut) (- d cut)))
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

(defun car-safe (race car plan)
	; (car-safe race car plan) -> (most k)
	;the fastest a car may go now along its path and still slow in time for
	;each bend of it ahead, at its grip, as hard as it brakes; and how sharp
	;it bends here
	(defq v (elem-get car +car_v) step (max +safe_least (* v +safe_time)) most +car_top k0 :nil
		p0 (race-at race (- (first plan) step) (- (elem-get car +car_across) (* (elem-get car +car_slope) step)))
		p1 (car-path-point race car plan +double_0))
	(times +safe_places
		(defq d (* (n2d (inc (!))) step) p2 (car-path-point race car plan d) k (path-k p0 p1 p2)
			bend (sqrt (/ +car_grip (max +k_least (abs k)))))
		(setq most (min most (sqrt (+ (* bend bend) (* +double_2 +car_brake (- d step))))) p0 p1 p1 p2)
		(unless k0 (setq k0 k)))
	(list most k0))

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
			(and (not (eql o car)) (> by +double_0)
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
			(and (not (eql o car)) (> (elem-get o +car_s) s)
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
	; (car-route race car want dt) -> (safe k)
	;a car's lane eased to the one wanted, -1 to 1, and its path planned
	;from where it is, (car-plan): the fastest it may go along it, (car-safe),
	;and no faster than it can follow the car in its way, and how sharp it
	;bends here
	(defq lane (elem-get car +car_lane))
	(elem-set car +car_lane (+ lane (max (neg (* dt +lane_rate)) (min (* dt +lane_rate)
		(* (- want lane) (min +double_1 (* dt +lane_ease)))))))
	(defq plan (car-plan race car))
	(elem-set car +car_route plan)
	(bind '(safe k) (car-safe race car plan))
	(elem-set car +car_k k)
	(list (car-follow (elem-get car +car_s) safe (car-in-way race car) (car-least car) +gap_time) k))

(defun touch-side (from a theirs dt was_touching)
	; (touch-side from a theirs dt was_touching) -> (a hit)
	;how far across a car goes in a step from across, wanting a, beside
	;another at theirs: never nearer it than a car's width and +side_room,
	;or than it was if it was nearer, so it does not steer into one beside
	;it, nor further into one it touches, and it never goes through it; past the give, pushed off by how far, so
	;much a second, never more than that; hit if it touches, within a car's
	;width, or +touch_near more if it was touching, so a touch held is one
	(defq side (if (> from theirs) +double_1 +double_-1) was (* (- from theirs) side) want (* (- a theirs) side)
		rel (max want (min was (+ +car_wide +side_room))) into (- +car_wide +touch_give rel))
	(if (> into +double_0) (setq rel (+ rel (min into (* into +touch_spring dt)))))
	(list (if (= rel want) a (+ theirs (* side rel)))
		(< (min want rel) (if was_touching (+ +car_wide +touch_near) +car_wide))))

(defun car-s-then (o steps dt)
	; (car-s-then o steps dt) -> double
	;how far round another car is at the end of a step of a car that has
	;made steps: where it is if it has moved in this step already, more
	;steps than that, else where it will be at its speed, so cars moved one
	;after another in a step are seen as at one time
	(if (> (elem-get o +car_steps) steps) (elem-get o +car_s) (+ (elem-get o +car_s) (* (elem-get o +car_v) dt))))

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
		d (/ (* v dt) (max +double_1/10 (sqrt (nums-dot one one)))))
	(bind '(a m) (car-path-across race car plan (+ (- s (first plan)) d)))
	(setq s (+ s d))
	(when (and (defq block (car-in-way race car)) (> s (- (defq sb (elem-get block +car_s)) (car-least car))))
		(defq vb (elem-get block +car_v))
		(when (> v vb)
			(defq braked (max vb (- v (* dt +car_brake))))
			(setq s (+ from_s (* d (/ braked v))) v braked)
			(elem-set car +car_braking :t))
		;in its lane now, not only on its path, never through it
		(if (< (abs (- (elem-get block +car_across) from_a)) (- +car_wide +touch_give))
			(setq s (max from_s (min s (- sb +car_long))))))
	(defq hit :nil)
	(each (lambda (o)
			(defq theirs (elem-get o +car_across))
			(when (and (not (eql o car)) (< (abs (- (car-s-then o steps dt) s)) +car_long)
					(or (< (abs (- theirs a)) (+ +car_wide +side_room)) (< (abs (- theirs from_a)) (+ +car_wide +side_room))))
				(bind '(to touch) (touch-side from_a a theirs dt (elem-get car +car_touching)))
				(unless (= to a) (setq a to m +double_0))
				(if touch (setq hit :t))))
		(elem-get race +race_cars))
	(if hit (elem-set car +car_route :nil))
	;a touch counted as it begins, not each step it lasts
	(and hit (not (elem-get car +car_touching)) (elem-set car +car_touch (inc (elem-get car +car_touch))))
	(elem-set car +car_touching hit)
	(setq a (max (neg (race-edge race)) (min (race-edge race) a)))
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

(defun race-drive (race car x y dt)
	; (race-drive race car x y dt)
	;a car driven a step by a pointer's x and y, -1 to 1: its lane eased to
	;x, its path planned, (car-route), its speed by y: above +pace_band up
	;as fast as it pulls, the more the further up, in the band held where
	;it was, below it down, the more the further down, :nil as fast as it
	;may; never faster than its path and the car in its way let it, nor
	;changing with its clutch out; and on along its path, (car-advance)
	(bind '(safe &ignore) (car-route race car x dt))
	(defq speed (elem-get car +car_v) clutch (elem-get car +car_clutch) held (elem-get car +car_held)
		band (- +double_1 +pace_band) pull (max +double_1/2 (car-pull speed)) sy (ifn y +double_0))
	(unless (and y (< (abs sy) +pace_band)) (setq held speed))
	(defq v (cond
		((> speed safe) (max safe (- speed (* dt +car_brake))))
		((> clutch +double_0) speed)
		((or (not y) (> sy +pace_band))
			(min safe (+ speed (* dt pull (if y (min +double_1 (/ (- sy +pace_band) band)) +double_1)))))
		((< sy (neg +pace_band)) (max +double_0 (- speed (* dt +car_brake (min +double_1 (/ (- (neg sy) +pace_band) band))))))
		((< speed held) (min safe held (+ speed (* dt pull))))
		((max held (- speed (* dt +car_brake))))))
	(elem-set car +car_held held)
	(elem-set car +car_braking (< v speed))
	(elem-set car +car_v v)
	(car-advance race car dt))

(defun race-rule (race car)
	; (race-rule race car) -> (x y)
	;the rule that drives a car with no other brain, as a pointer would: x
	;0, its line, and y how far its speed is under the one it wants, its
	;plan's by its skill, faster by its catch up to the car in front of it,
	;held back by it wherever it is across the road, so it never passes
	;one, +rule_gain of y a metre a second, so it is in the band that holds
	;its speed only within a quarter of a metre a second of it, and closes up
	(defq s (elem-get car +car_s) block (car-ahead race car)
		want (car-follow s (* (elem-get car +car_skill) (if block (elem-get car +car_catch) +double_1)
			(race-mix race (elem-get race +race_plan) s)) block (car-least car) +gap_time))
	(list +double_0 (max +double_-1 (min +double_1 (* (- want (elem-get car +car_v)) +rule_gain)))))

(defun race-frame (race car)
	; (race-frame race car) -> (at forward up right)
	;a car's place on the road and its three ways: forward its way laid on
	;the road's bank, up from the road and to its right
	(defq s (elem-get car +car_s) across (elem-get car +car_across) at (race-at race s across)
		a (elem-get car +car_angle) way (doubles (cos a) +double_0 (sin a))
		up (race-up race s across way) forward (vector-norm (nums-sub way (nums-scale up (nums-dot way up)))))
	(list at forward up (vector-norm (apply (const doubles) (vector-cross-3d forward up)))))

;;;;;;;;;;;;;;;;
; a network's brain
;;;;;;;;;;;;;;;;

(defq
	;how far ahead a car looks at its line, metres; how far round and how
	;fast the cars it sees about it are taken as all of their range, and
	;how many it sees ahead and behind; how sharp a bend is all of its
	;range, 1 over the least radius of a bend
	+sight_ahead ''(10 20 40 80 160) +sight_reach (n2d 100) +sight_speed (n2d 30) +sight_cars 2
	+sight_k (n2d 15)
	;how many numbers a car sees, (car-sight)
	+sight_size 31)

(defun sight-clip (v)
	; (sight-clip v) -> double
	(max +double_-1 (min +double_1 v)))

(defun car-sight (race car)
	; (car-sight race car) -> doubles
	;what a car sees from where it is, its own, never the view's, each of
	;-1 to 1 or near: its speed of its top, how far across the road of its
	;edge, its lane, and how far it heads across the road's way; at each
	;of +sight_ahead, its line across of the edge, how sharp the line bends
	;there, and its plan's speed there over its own, of its top; and the
	;nearest +sight_cars cars ahead of it and behind, each how far, how far
	;across of the edge and how much faster, one it does not see far and
	;as it is
	(defq s (elem-get car +car_s) v (elem-get car +car_v) edge (race-edge race) out (cap +sight_size (doubles))
		ks (elem-get race +race_line_ks) plan (elem-get race +race_plan) ahead (list) behind (list))
	(push out (/ v +car_top) (sight-clip (/ (elem-get car +car_across) edge)) (elem-get car +car_lane)
		(sight-clip (elem-get car +car_slope)))
	(each (lambda (d)
			(defq at (+ s (n2d d)))
			(push out (sight-clip (/ (car-line race car at) edge))
				(sight-clip (* (race-mix race ks at) +sight_k))
				(sight-clip (/ (- (race-mix race plan at) v) +car_top))))
		+sight_ahead)
	(each (lambda (o)
			(defq by (- (elem-get o +car_s) s))
			(and (not (eql o car)) (< (abs by) +sight_reach)
				(push (if (> by +double_0) ahead behind) (list (abs by) o))))
		(elem-get race +race_cars))
	(each (lambda (near way)
			(setq near (sort near (lambda (a b) (if (< (first a) (first b)) -1 1))))
			(times +sight_cars
				(if (< (!) (length near))
					(bind '(by o) (elem-get near (!)))
					(defq by +sight_reach o :nil))
				(push out (* way (/ by +sight_reach))
					(if o (sight-clip (/ (- (elem-get o +car_across) (elem-get car +car_across)) edge)) +double_0)
					(if o (sight-clip (/ (- (elem-get o +car_v) v) +sight_speed)) +double_0))))
		(list ahead behind) (list +double_1 +double_-1))
	out)

(defun race-brain (model params)
	; (race-brain model params) -> brain
	;a network of a model, (nn-model), of +sight_size inputs and 2 outputs,
	;as a brain: its net and what its sums are worked in
	(list model (nn-net model params) (nn-scratch model)))

(defun race-nn (brain race car)
	; (race-nn brain race car) -> (x y)
	;what a network's brain asks of a car, from what the car sees,
	;(car-sight): x and y, each held to -1 to 1
	(bind '(model net scratch) brain)
	(defq out (nn-forward model net (car-sight race car) scratch))
	(list (sight-clip (n2d (first out))) (sight-clip (n2d (second out)))))

