;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Runner, a robot on a course: one of ./crew.inc's, that goes along it by its
; mind, ./mind.inc's, and is put back on its feet where it falls, and helped to
; the next square where it gets no further; and that takes so many hits, goes
; limp as it burns, blows up, and is back at the start, whole. One that goes over
; the edge comes down on the ground and ends so too.
; Squad, some of them on the one
; course, that see and meet each other.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/view.inc")
(import "./mind.inc")
(import "./droid.inc")

;what a robot is told to do
(enums +told 0
	(enum walk stand limp))
;what is counted of one in a fight, from the start of a race: the shots it has
;fired, those that hit a drone, the drones it brought down, the shots that hit it,
;and how often it was done for
(enums +tally 0
	(enum shots landed downs struck wrecks))
;a place one stood well: where, which way it looked, round from north, and how far
;along its course that is
(enums +spot 0
	(enum at round far))
;where one was in trouble: which square, by a number, and how often
(enums +trouble 0
	(enum square many))

;module
(env-push)

;how long its motors take to come up, seconds; how far under the course it may be
;off the edge of it, and how near the ground any part of it then is, that is down
;there; how long one that fell lies; how long it may get no further, before it is
;helped, (:recover); and how often that is at one square of a course before it is put
;over it, on the next
(defq +firm_rate +double_1 +firm_least (n2d 0.08)
	;how quickly one that stood goes over to its trot, so it steps off and does not leap
	+going_rate +double_2
	;and in how much of a second it slows to a halt, which its net does
	+halt_rate +double_1
	;where there is room for one at a time, on a beam and over or under a bridge, one
	;waits for a mate ahead of it: how near that is, middle to middle, and how far to
	;a side it is not in the way; and how far on it looks for such a place
	+wait_far (n2d 2.2) +wait_side +double_1 +wait_on (n2d 3) +wait_kinds `'(,+kind_beam ,+kind_tunnel)
	+off_deep (n2d 0.3) +off_near +double_1/3 +fallen_most (n2d 1.2) +stuck_most (n2d 7) +tries_most 3
	;where one stood well: how far apart those places are, how many are kept, how
	;long it had been getting on there, seconds, and how far from where it is in
	;trouble one is to be that it is put back at
	+spot_apart +double_1 +spots_most 12 +spot_sure (n2d 0.5) +back_least (n2d 1.5)
	;from how far over where one lies, and how far down from there, there is to be a
	;floor for it to stand on, and how level that is, 1 flat
	+rise_from (n2d 0.1) +rise_down (n2d 2.5) +rise_level (n2d 0.75)
	;those of a squad are put so many abreast: how far to a side each is of the next, and
	;how far apart along the course those one behind another are, each a little behind
	;the one beside it, so that all are clear of each other
	+squad_side (n2d 1.25) +squad_abreast 3 +squad_apart (n2d 1.7)
	;how far from its middle one is to be pointed at
	+robot_big (n2d 0.7)
	;and how near its middle a shot is to come to hit it
	+robot_struck (n2d 0.35)
	;how long one that has taken all it can burns before it blows up, and how
	;long there is none of it then, before it is back at the start
	+wreck_long (n2d 1.8) +gone_long (n2d 2.2)
	;where one is put back, off the middle, the first of them that is clear of its
	;mates, or that which is furthest from them; and how far off they are then
	+put_sides ''(0.0 -1.1 1.1) +put_clear (n2d 1.3)
	;and those of one that is to go over a bridge, not under it
	+put_overs ''(2.4 -2.4)
	;how far its head turns and how quickly, radians, how much it nods and how
	;often, and how far it hangs; and how fast its beacon goes round
	+look_rate (n2d 5) +nod_most (n2d 0.05) +nod_rate (n2d 11.3) +nod_down (n2d 0.55) +beacon_rate (n2d 3.6))

(defun tally-new ()
	; (tally-new) -> (num ...)
	(map! (const (lambda () 0)) '() 0 +tally_size))

(defclass Runner (course kind &optional weapons side solids) :nil
	; (Runner course kind [weapons side solids]) -> runner
	;one of the crew, a +crew, with a +weapon in each of its places, or its own,
	;(crew-fitted), for a course, a list of ./course.inc's pieces, to be put on it; of
	;a +side, the crew's if not said, among some solids, those of the course if not
	(defq fitted (crew-fitted kind weapons))
	(def this :course course :kind kind :side (ifn side +side_ours) :rig (droid-rig kind fitted) :gunners (map (const Gunner) (crew-batteries kind fitted)) :full (elem-get +crew_armour kind) :away +gone_long :armour (elem-get +crew_armour kind) :wreck +double_0 :blown :nil :off :nil :crashed :nil :world (. (Jointed) :solids (ifn solids (cat (course-solids course) (list +ground_box)))) :mind (mind-make kind course (robot-net kind)) :robot :nil :told +told_walk
		:far +double_0 :best +double_0 :clock +double_0 :firm +double_1 :going +double_0 :pace +double_1 :waits :nil :down +double_0 :stuck +double_0 :falls 0 :troubles (list) :spots (list) :helped 0 :look +double_0 :nod +double_0 :tally (tally-new)
		;how many steps its body has had, and one more each time it is put down, so who
		;does that knows if it did the last, and which of them it is, (Bodies)
		:beat 0 :kept :nil :order :nil
		;how often it has been round, how long it has been on this one, and what the
		;last and the best took, seconds, 0 for none yet
		:laps 0 :lap_time +double_0 :lap_last +double_0 :lap_best +double_0)

	(defmethod :put (far &optional side mates)
		; (. runner :put far [side mates]) -> runner
		;set on its feet so far along the course, the way it goes, in its middle
		;or so far to its left, or where it is clear of mates, their places; before
		;a bridge it is too tall for, at the foot of one of the ramps
		(raise :course :mind)
		(defq over (mind-over? mind far) sides (if over +put_overs +put_sides) at (course-at course far) ahead (nums-sub (course-at course (+ far +double_1/10)) at)
			round (atan2 (first ahead) (third ahead)))
		(if mates (setq side (last (reduce (lambda (best side)
				(defq side (n2d side) to (nums-add at (doubles (* side (cos round)) +double_0 (neg (* side (sin round)))))
					off (reduce (# (min %0 (vec-dist to %1))) mates +put_clear))
				(if (> off (first best)) (list off side) best)) sides (list +double_-1 +double_0)))))
		(and over (not side) (setq side (n2d (first sides))))
		(if side (setq at (nums-add at (doubles (* side (cos round)) +double_0 (neg (* side (sin round)))))))
		(def this :spots (list))
		(. this :set at round far (if over side)))

	(defmethod :set (at round far &optional lane)
		; (. runner :set at round far [lane]) -> runner
		;set on its feet at a place on the floor, turned round from north, so far along
		;its course by that, to go on in a lane
		(raise :kind :world :mind)
		(mind-put mind far lane)
		(. world :clear)
		(def this :robot (robot-make world kind (nums-add at (const (doubles +double_0 (n2d +put_up) +double_0)))
				(quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) round))
			:far far :best far :down +double_0 :stuck +double_0 :firm +double_1 :off :nil :going +double_0 :pace +double_1)
		(robot-mate world)
		(def this :beat (inc (get :beat this)))
		this)

	(defmethod :stand (place round far)
		; (. runner :stand place round far) -> :t | :nil
		;set on its feet on what floor there is by a place, if there is one, and it is
		;not too steep to stand on, to go on in the lane it was in
		(bind '(x y z) place)
		(defq hit (. (get :world this) :under (doubles x (+ y +rise_from) z) +rise_down))
		(when (and hit (> (first hit) +double_0) (> (second (second hit)) +rise_level))
			(. this :set (doubles x (- (+ y +rise_from) (first hit)) z) round far (mind-keep (get :mind this) +keep_lane))
			:t))

	(defmethod :looks ()
		; (. runner :looks) -> double
		;which way it looks over the ground, round from north, the way of its course if
		;it looks up or down
		(defq on (third (quat-axes (. (get :world this) :turn 0))))
		(if (> (abs (second on)) (const (n2d 0.9))) (setq on (. this :ahead)))
		(atan2 (first on) (third on)))

	(defmethod :note ()
		; (. runner :note) -> runner
		;it stands well and gets on: where it is is kept, as a place it can be put back at
		(raise :spots :far)
		(defq at (. this :place))
		(when (or (empty? spots) (> (vec-dist at (first (last spots))) +spot_apart))
			(push spots (list at (. this :looks) far))
			(if (> (length spots) +spots_most) (def this :spots (slice spots 1 -1))))
		this)

	(defmethod :gains? (spot)
		; (. runner :gains? spot) -> :t | :nil
		;is one of the places it stood at further on than where it is
		(> (elem-get spot +spot_far) (get :far this)))

	(defmethod :back ()
		; (. runner :back) -> :t | :nil
		;set on its feet at the last place it stood well, some way from here, and one that
		;is no gain to it: help is never to bring one on
		(defq spots (get :spots this) here (. this :place) put :nil)
		(while (and (not put) (nempty? spots))
			(defq spot (pop spots))
			(enum-bind +spot spot at round far)
			(setq put (and (> (vec-dist at here) +back_least) (not (. this :gains? spot)) (. this :stand at round far))))
		put)

	(defmethod :recover (fell square)
		; (. runner :recover fell square) -> num
		;one that fell, or gets no further, at a square, a number, helped to go on: the
		;first time it fell there it gets up where it lies, and else it is put back
		;where it last stood well. How often it has been in trouble there
		(raise :troubles :far)
		(defq had (some (# (and (= (first %0) square) %0)) troubles))
		(unless had (push troubles (setq had (list square 0))))
		(defq many (inc (elem-get had +trouble_many)) rise (# (. this :stand (. this :place) (. this :looks) far)))
		(elem-set had +trouble_many many)
		(unless (or (and fell (= many 1) (rise)) (. this :back) (rise))
			;nowhere it stood, and no floor: the start of the square it is on
			(. this :put (+ (* +piece_long (n2d (n2i (/ far +piece_long)))) +double_1/4)))
		many)

	(defmethod :tell (told)
		; (. runner :tell told) -> runner
		(def this :told told :stuck +double_0)
		this)

	(defmethod :shove (push)
		; (. runner :shove push) -> runner
		;its body hit, newton seconds, in the world
		(. (get :world this) :kick 0 push)
		this)

	(defmethod :place () (. (get :world this) :place 0))

	(defmethod :pose ()
		; (. runner :pose) -> rig
		;its bones as it is now: its head to where it is steered, and nodding
		;as it goes, or hung as it lies or is limp, and its beacon going
		;round, each of a squad at a place of its own
		(raise :rig :world :robot :look :nod :clock :kind)
		(droid-pose rig world robot look nod (+ (* clock +beacon_rate) (n2d kind)) (map (# (get :battery %0)) (get :gunners this))))

	(defmethod :target ()
		; (. runner :target) -> :nil | (at vel radius)
		;as what shoots at it has it, and nothing does at one that is done for
		(defq world (get :world this))
		(if (= (get :wreck this) +double_0) (list (. world :place 0) (. world :vel 0) +robot_struck)))

	(defmethod :hit (at push harm)
		; (. runner :hit at push harm) -> :t | :nil
		;hit at a place, newton seconds, by so much harm, 1 a light gun's shot, and
		;is that the end of it: it goes limp, burns, and blows up, (:step)
		(raise :armour :wreck)
		(. (get :world this) :kick 0 push at)
		(defq ends (and (= wreck +double_0) (<= (setq armour (max +double_0 (- armour harm))) +double_0)))
		(if ends (setq wreck (+ +wreck_long (get :away this))))
		(lower :armour :wreck)
		ends)

	(defmethod :mend ()
		; (. runner :mend) -> :t | :nil
		;whole again, one that burns as well, and was it hurt; none of it is there
		;to be mended once it has blown up. One down on the ground is put back on the
		;course, the next step the end of its wreck
		(when (and (not (. this :gone?)) (> (. this :hurt) +double_0))
			(def this :armour (get :full this) :wreck (if (get :off this) (const (n2d 0.0001)) +double_0))
			:t))

	(defmethod :packs (spots)
		; (. runner :packs spots) -> runner
		;where the charge packs are, and how hurt it is, for it to sense
		(mind-hurt (get :mind this) (. this :hurt) spots)
		this)

	(defmethod :charge (part)
		; (. runner :charge part) -> runner
		;so much of all it can take given back
		(def this :armour (min (get :full this) (+ (get :armour this) (* part (get :full this)))))
		this)

	(defmethod :count (what)
		; (. runner :count what) -> runner
		;one more of a +tally
		(defq tally (get :tally this))
		(elem-set tally what (inc (elem-get tally what)))
		this)

	(defmethod :aground? ()
		; (. runner :aground?) -> :t | :nil
		;is it off the course, and down on the ground: any part of it near that, for
		;one may land on its feet, and none of one in a pit is so low. Its own parts
		;are the first of its world, those of the mate it may meet come after them
		(raise :world :course :far :robot)
		(and (< (second (. world :place 0)) (- (second (course-at course far)) +off_deep))
			(some! (# (< (second %0) (const (- +off_near +ground_down)))) (list (get :places world)) :nil 0 (inc (* +leg_part_size (length (elem-get robot +robot_uppers)))))))

	(defmethod :fresh ()
		; (. runner :fresh) -> runner
		;whole, as for a new race: all it had done forgotten. It is still to be put
		(def this :armour (get :full this) :wreck +double_0 :blown :nil :falls 0 :troubles (list) :helped 0 :tally (tally-new)
			:laps 0 :lap_time +double_0 :lap_last +double_0 :lap_best +double_0)
		this)

	(defmethod :gone? ()
		; (. runner :gone?) -> :t | :nil
		;has it blown up, and is not back yet: it is not to be seen or met, and its
		;place is where it did
		(< +double_0 (get :wreck this) (get :away this)))

	(defmethod :hurt ()
		; (. runner :hurt) -> double
		;how much of what it can take it has, 0 whole to 1 done for
		(- +double_1 (/ (get :armour this) (get :full this))))

	(defmethod :shoot (dt targets world)
		; (. runner :shoot dt targets world) -> ((weapon ((at way mark) ...)) ...)
		;its guns on by dt, and the shots each fires, each of which kicks it; none
		;while it is limp, or done for
		(defq own (get :world this))
		(if (or (= (get :told this) +told_limp) (/= (get :wreck this) +double_0)) (list)
			(map (lambda (gunner)
					(defq weapon (get :weapon gunner) kick (elem-get (elem-get +weapons weapon) +gun_kick)
						fired (. gunner :step dt (. own :place 0) (. own :turn 0) targets world))
					(each (# (. own :kick 0 (nums-scale (second %0) (neg kick)) (first %0))) fired)
					(list weapon fired))
				(get :gunners this))))

	(defmethod :step (dt &optional mates)
		; (. runner :step dt [mates]) -> runner
		;on by dt, among mates, runners it may be in. It is three parts, for a squad to do
		;the first of all of them, then the bodies of all, wherever they are done, and
		;then the last, (squad-on)
		(. (. (. this :before dt) :body dt) :after dt mates))

	(defmethod :before (dt)
		; (. runner :before dt) -> runner
		;what is asked of its body in a step; :blown is where it blew up in this
		;step, or :nil, and :crashed where it came down on the ground
		(defq away (get :away this) was (get :wreck this) wreck (max +double_0 (- was dt)))
		(def this :lap_time (+ (get :lap_time this) dt) :wreck wreck :crashed :nil :blown (and (>= was away) (< wreck away) (. this :place)))
		(def this :order :nil)
		(unless (. this :gone?) (. this :bid dt (and (> was +double_0) (= wreck +double_0))))
		this)

	(defmethod :body (dt)
		; (. runner :body dt) -> runner
		;its body on by dt, here, as it was bid
		(raise :mind :world :robot)
		(when (defq order (get :order this))
			(. this :rests :nil)
			(bind '(go firm &ignore) order)
			(. world :took (robot-on mind world robot dt go firm)))
		this)

	(defmethod :rests (who)
		; (. runner :rests who) -> num
		;its body is done by another now, a child's key, or here, :nil, that has nothing of
		;what it met; how many it has had
		(raise :beat :kept)
		(and kept (not who) (. (get :world this) :forget))
		(def this :kept who :beat (inc beat)))

	(defmethod :after (dt &optional mates)
		; (. runner :after dt [mates]) -> runner
		;what comes of what its body did
		(if (defq order (get :order this)) (. this :on dt mates (third order)))
		this)

	(defmethod :others (mates)
		; (. runner :others mates) -> :nil | (place ...)
		;where its mates are, less itself
		(if mates (map (# (. %0 :place)) (filter (# (nql %0 this)) mates))))

	(defmethod :wait (mates)
		; (. runner :wait mates) -> runner
		;is it to wait for one of its mates, a list of runners it may be in: that goes
		;the way it does and is just ahead of it, where there is room for one at a time
		(raise :course :far :side)
		(defq at (. this :place) last (dec (length course)) kind_at (# (first (elem-get course (min last (n2i (/ %0 +piece_long)))))))
		(def this :waits (and (or (find (kind_at far) +wait_kinds) (find (kind_at (+ far +wait_on)) +wait_kinds))
			(bind '(x & z) (. this :ahead))
			(some (lambda (mate)
				(defq off (nums-sub (. mate :place) at) on (+ (* x (first off)) (* z (third off))))
				(and (nql mate this) (= (get :side mate) side) (= (get :told mate) +told_walk) (< +double_0 on +wait_far)
					(< (abs (- (* z (first off)) (* x (third off)))) +wait_side)
					(> (nums-dot (. mate :ahead) (doubles x +double_0 z)) +double_0))) mates)))
		this)

	(defmethod :ahead ()
		; (. runner :ahead) -> doubles
		;the way its course goes where it is
		(raise :course :far)
		(vec-norm (nums-sub (course-at course (+ far +double_1/2)) (course-at course far))))

	(defmethod :bid (dt ends)
		; (. runner :bid dt ends) -> runner
		;its :order for a step: how much it goes, how firm its motors are, :nil for limp,
		;as it is if it burns or that ends, what it is told by that, a +told, how long it
		;had yet to burn, and was it mended as it did
		(raise :wreck :world :mind :told :clock :firm :going :pace :waits)
		(setq clock (+ clock dt))
		(if (or ends (> wreck +double_0)) (setq told +told_limp))
		(setq firm (if (= told +told_limp) +double_0 (min +double_1 (+ firm (* dt +firm_rate)))))
		;one that has been going and is to stand is asked to slow and hold where it is,
		;the way it looks: it keeps its feet by its net, that has learnt to. One that is
		;put down to stand has not begun, and only stands. One that waits does as well
		(defq was pace)
		(if (= told +told_walk) (setq going (min +double_1 (+ going (* dt +going_rate)))))
		(cond
			((= told +told_limp) (setq going +double_0 pace +double_1))
			((or waits (= told +told_stand)) (setq pace (max +double_0 (- pace (* dt +halt_rate)))))
			((setq pace +double_1)))
		(when (/= pace was)
			(defq on (third (quat-axes (. world :turn 0))))
			(mind-ask mind pace (if (= was +double_1) (atan2 (first on) (third on)))))
		(lower :clock :firm :going :pace)
		(def this :order (list going (if (/= told +told_limp) (max +firm_least firm)) ends told wreck (and ends (get :off this) (= (. this :hurt) +double_0))))
		this)

	(defmethod :moved (dt)
		; (. runner :moved dt) -> runner
		;what its body did in dt: how :far along its way it is and :down so long, and, down
		;on the ground, that is the end of it
		(raise :kind :world :mind :robot :clock :down :falls :look :nod)
		(bind '(& & ends told wreck &ignore) (get :order this))
		;where it is on the course, and how far off its way it looks, by its mind
		(defq far (mind-keep mind +keep_far) at (. world :place 0) axes (quat-axes (. world :turn 0)) astray (mind-keep mind +keep_astray))
		(setq look (+ look (* (- (max (neg +look_most) (min +look_most astray)) look) (min +double_1 (* dt +look_rate))))
			nod (+ nod (* (- (if (or (> down +double_0) (= told +told_limp)) +nod_down (* +nod_most (sin (* clock +nod_rate)))) nod) (min +double_1 (* dt +look_rate)))))
		(droid-roll (get :rig this) world robot dt)
		;down on the ground, that is the end of it
		(def this :far far)
		(when (and (= wreck +double_0) (not ends) (. this :aground?))
			(++ falls)
			(def this :off :t :crashed at :armour +double_0 :wreck (+ +wreck_long (get :away this))))
		(defq fallen (< (second (second axes)) (crew-upright kind)))
		(setq down (if (and fallen (/= told +told_limp)) (+ down dt) +double_0))
		(lower :down :falls :look :nod)
		this)

	(defmethod :on (dt mates ends)
		; (. runner :on dt mates ends) -> runner
		;what comes of a step of dt, for one that is there: limp if it burns, and if that ends it has blown
		;up and been gone, and is back at the start, whole. One that went over the edge
		;and was mended before it did is at the start of its square. One in trouble too
		;often at a square is put over it, as there is no way round on a course
		(bind '(& & & told wreck mended) (get :order this))
		(. this :moved dt)
		(raise :laps :lap_time :lap_last :lap_best :course :far :best :waits :down :stuck :falls :troubles :helped)
		;fallen, or no further on
		(defq long (course-long course)
			stuck (if (or waits (/= told +told_walk) (> far (+ best +double_1/4))) +double_0 (+ stuck dt)) best (if (= stuck +double_0) far best) to :nil
			;where the square it is on starts
			on (n2i (/ far +piece_long)) square (* +piece_long (n2d on)) fell (> down +fallen_most) again :nil)
		(cond
			(mended (setq to square))
			;over the line, and round again, but not one that burns
			((and (= wreck +double_0) (>= (+ far +double_1) long)) (setq to long ends :t))
			((or fell (> stuck +stuck_most))
				(if fell (++ falls))
				(if (some (lambda ((square many)) (and (= square on) (>= many +tries_most))) troubles)
					(setq helped (inc helped) to (+ square +piece_long))
					(setq again :t))))
		(if to (setq to (+ to +double_1/4)))
		;over the line, or helped over it, that is once round
		(when (and to (>= to (- long +double_1)))
			(setq lap_last lap_time lap_best (if (= laps 0) lap_time (min lap_best lap_time)) lap_time +double_0 troubles (list))
			(++ laps))
		;back to the start, whole again, as it blew up or came to the end
		(when ends
			(unless mended (setq to +double_1))
			(def this :off :nil)
			(. this :mend))
		(lower :laps :lap_time :lap_last :lap_best :best :stuck :falls :troubles :helped)
		(cond
			(to (. this :put (if (< to (- long +double_1)) to +double_1) :nil (. this :others mates)))
			(again (. this :recover fell on))
			((and (= down +double_0) (< stuck +spot_sure) (= told +told_walk) (= wreck +double_0)) (. this :note)))
		this)
)

(defun squad-under (runners eye way slack)
	; (squad-under runners eye way slack) -> :nil | num
	;which of some runners a line from an eye goes to, (view-nearest)
	(view-nearest (map (# (. %0 :place)) runners) eye way +robot_big slack))

(defun squad-ask (squad runners there dt)
	; (squad-ask squad runners there dt)
	;all of a squad's runners to go on by dt, among those of them that are there: their
	;bodies by its :bodies, a (Bodies), that others are at till (squad-take), or here if
	;that is :nil, the other tasks of the node, the GUI is one, given a turn between them,
	;(task-slice)
	(each (# (. %0 :before dt)) runners)
	(if (defq bodies (get :bodies squad)) (. bodies :ask runners dt) (each (# (task-slice) (. %0 :body dt)) runners))
	(def squad :asked (list there dt)))

(defun squad-take (squad runners)
	; (squad-take squad runners) -> :nil | dt
	;what came of that, and by how much it was, :nil if nothing was asked
	(when (defq asked (get :asked squad))
		(bind '(there dt) asked)
		(if (defq bodies (get :bodies squad)) (. bodies :take runners dt))
		(each (# (. %0 :after dt there)) runners)
		(def squad :asked :nil)
		dt))

(defclass Squad (course members) :nil
	; (Squad course members) -> squad
	;one of each of those, a list, each a (kind [weapons]), at the start of a course,
	;the first of them at the front; the other tasks of the node have a turn between
	;them, (task-slice)
	(def this :runners (map (lambda ((kind &optional weapons)) (task-slice) (Runner course kind weapons)) members))
	(. this :grid (map! (const !) '() 0 (length members)))

	(defmethod :grid (order)
		; (. squad :grid order) -> squad
		;all of them at the start, fresh, (. runner :fresh), three abreast, in an
		;order by their numbers, the first of it at the front
		(defq runners (get :runners this))
		(each (# (defq back (- (length order) (!) 1))
				(. (. (elem-get runners %0) :fresh) :put (+ +double_1 (/ (* +squad_apart (n2d back)) (const (n2d +squad_abreast)))) (* +squad_side (n2d (- (% back +squad_abreast) (/ +squad_abreast 2))))))
			order)
		this)

	(defmethod :tell (told)
		; (. squad :tell told) -> squad
		(each (# (. %0 :tell told)) (get :runners this))
		this)

	(defmethod :under (eye way slack)
		; (. squad :under eye way slack) -> :nil | num
		(squad-under (get :runners this) eye way slack))

	(defmethod :step (dt)
		; (. squad :step dt) -> squad
		(. (. this :ask dt) :take)
		this)

	(defmethod :ask (dt)
		; (. squad :ask dt) -> squad
		;each met by the nearest of its mates, then all of them on by dt, but for what comes
		;of it: a step is this and (:take), and between them the bodies may be worked out
		;elsewhere, (squad-ask), and are not to be changed
		(defq runners (get :runners this) there (filter (# (not (. %0 :gone?))) runners))
		(if (nempty? there) (squad-meet (map (# (get :mind %0)) there) (map (# (get :world %0)) there)))
		(each (# (. %0 :wait there)) there)
		(squad-ask this runners there dt)
		this)

	(defmethod :take ()
		; (. squad :take) -> :nil | dt
		(squad-take this (get :runners this)))
)

;module
(export-symbols '(+spot_sure +fallen_most +stuck_most squad-under squad-ask squad-take))
(export-classes '(Runner Squad))
(env-pop)
