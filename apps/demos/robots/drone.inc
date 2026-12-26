;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The drones: fliers on four fans that keep about the squad, what a gunner is
; to learn to shoot at, and the other side's in a game. Each goes by how it
; flies, a +flight: it comes in from far off, holds, drifts from place to
; place, or goes round the squad; and one that is hit falls, a box of
; lib/physics/jointed.inc's, tumbling down over the course, till another comes
; in for it.
;
; One flies as its fans can push it: it is told where to go, goes no faster and
; is pushed no harder than it can be, leans the way it is pushed, and keeps
; clear of the others and of the robots. How it looks is ./looks.inc's, drawn as
; a droid is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/quaternion.inc")
(import "lib/math/random.inc")
(import "lib/math/view.inc")
(import "lib/physics/jointed.inc")
(import "service/audio/app.inc")
(import "./course.inc")
(import "./looks.inc")

;how one flies
(enums +flight 0
	(enum enter hold drift circle fall))
;one: where it is, how fast it goes and how it is pushed, how it is turned, the
;way its eye looks; how it flies, how long yet, and where to; how far round its
;fans and its beacon are; how far its gun is turned and tilted down; and what it falls in, once it is hit
(enums +flier 0
	(enum at vel push turn look flight left to fans beacon yaw lift world))
;the most there may be
(defq +drones_most 8)

;module
(env-push)

;how fast it may go and come in, metres a second, how hard it may be pushed,
;metres a second a second, and how much of how far it has to go it goes in one;
;how near another may be, how near a robot, and how hard it keeps from them
(defq +fly_fast (n2d 4) +fly_enter (n2d 11) +fly_push (n2d 9) +fly_ease (n2d 1.3) +fly_apart (n2d 1.8) +fly_shy (n2d 2.2) +fly_away (n2d 14)
	;how much of its speed it leans to hold, against the air, a second
	+fly_drag (n2d 0.7)
	;how loud its fans are by the eye, and half as loud how far off; how much
	;the pitch of one is from that of the next, so they are not one sound
	+buzz_loud (n2d 0.16) +buzz_half (n2d 4) +buzz_apart (n2d 0.035)
	;how far off it comes in from, how high over the course, and how near where
	;it is to go it has come
	+enter_far (n2d 38) +enter_high (n2d 12) +enter_near (n2d 2)
	;where it goes to: so far ahead of the squad or behind, to its side, and up,
	;the least and the most; and how far from the squad it goes round it, and
	;how fast
	+to_ahead ''(-3.0 9.0) +to_side ''(2.5 6.0) +to_high ''(1.6 3.6) +circle_far (n2d 5.5) +circle_rate (n2d 0.55)
	;how long it flies one way, seconds, and how long one that is down lies there
	+fly_long ''(3.0 7.0) +down_long +double_5
	;how fast its fans go round and its beacon, how it bobs and how often, and
	;how fast it turns to what it looks at
	+fan_rate (n2d 37) +blink_rate (n2d 5) +bob_high (n2d 0.05) +bob_rate (n2d 2.1) +look_ease (n2d 3)
	;how fast its gun turns and tilts, radians a second, and how far that is up
	;and down
	+gun_rate (n2d 2.5) +gun_up (n2d -0.1) +gun_down (n2d 1.45)
	;how far from its middle one is to be pointed at; what it falls as: half its sizes, its weight and how hard it is hit
	+drone_big (n2d 0.4) +drone_half (doubles (n2d 0.34) (n2d 0.07) (n2d 0.28)) +drone_weight (n2d 5) +drone_spin (n2d 7)
	+drone_up (doubles +double_0 +double_1 +double_0) +drone_still (doubles +double_0 +double_0 +double_0) +pull_down (n2d 9.81))

(defq ;the ground under the course, for one that falls past it
	+ground_box `',(list (doubles +double_0 (- +double_-1/2 +ground_down) +double_0) (doubles (n2d 900) +double_1/2 (n2d 900)) :nil))

(defun limit-to (v most)
	; (limit-to v most) -> doubles
	(defq long (vec-length v))
	(if (> long most) (nums-scale v (/ most long)) v))

(defun fans-run (left)
	; (fans-run left) -> double
	;how fast the fans of one that falls still go, so long before another comes
	;for it: they stop well before that
	(max +double_0 (- (/ left +down_long) (const (n2d 0.7)))))

(defun lean-turn (push look)
	; (lean-turn push look) -> quat
	;turned as it is pushed, up along that and what holds it up, and ahead as
	;near the way it looks as that lets it
	(defq up (vec-norm (nums-add push (doubles +double_0 +pull_down +double_0))) across (vec-norm (vec-cross-3d up look)))
	(quat-axes-turn across up (vec-cross-3d across up)))
;module

(defclass Drones (course seed &optional side) :nil
	; (Drones course seed [side]) -> drones
	;those over a course, a list of pieces, none till (:many) says, that come in
	;by the numbers of a seed; a +side's, theirs if not said
	(def this :course course :state seed :side (ifn side +side_theirs) :fliers (list) :clock +double_0
		;what a fallen one meets: the course, and the ground under it
		:stands (push (course-solids course) +ground_box))

	(defmethod :chance (range)
		; (. drones :chance range) -> double
		;a number at random between the two of a range
		(bind '(r state) (rnd-next (get :state this)))
		(def this :state state)
		(bind '(least most) (map (const n2d) range))
		(+ least (* r (- most least))))

	(defmethod :many (many far)
		; (. drones :many many far) -> drones
		;more of them come in, over so far along the course, or some leave off
		(defq fliers (get :fliers this))
		(def this :fliers (slice fliers 0 (min many (length fliers))))
		(times (max 0 (- many (length fliers))) (push (get :fliers this) (. this :new far)))
		this)

	(defmethod :new (far)
		; (. drones :new far) -> flier
		;one that comes in from far off, from any side
		(defq round (. this :chance '(0.0 6.2832)) to (. this :somewhere far)
			at (nums-add to (doubles (* +enter_far (sin round)) +enter_high (* +enter_far (cos round)))) way (vec-norm (nums-sub to at)))
		(list at (nums-scale way +fly_enter) +drone_still (quat-unity) way +flight_enter +double_0 to (. this :chance '(0.0 6.2832)) (. this :chance '(0.0 6.2832)) +double_0 +double_0 :nil))

	(defmethod :somewhere (far)
		; (. drones :somewhere far) -> doubles
		;a place over the course near so far along it, to the one side or the
		;other
		(defq course (get :course this) at (course-at course (max +double_0 (+ far (. this :chance +to_ahead)))) round (. this :chance '(0.0 6.2832)) off (. this :chance +to_side))
		(nums-add at (doubles (* off (sin round)) (. this :chance +to_high) (* off (cos round)))))

	(defmethod :hit (which push)
		; (. drones :hit which push) -> drones
		;one of them shot down, pushed by so many newton seconds: it falls
		(defq flier (elem-get (get :fliers this) which))
		(enum-bind +flier flier at vel turn)
		(when (/= (elem-get flier +flier_flight) +flight_fall)
			(defq world (. (Jointed) :solids (get :stands this)) spin (map! (# (. this :chance '(-1.0 1.0))) '() 0 3))
			(. world :part at +drone_half +drone_weight turn)
			(. world :send 0 at turn (nums-add vel (nums-scale push (recip +drone_weight))) (nums-scale (apply (const doubles) spin) +drone_spin))
			(elem-set flier +flier_flight +flight_fall)
			(elem-set flier +flier_left +down_long)
			(elem-set flier +flier_world world))
		this)

	(defmethod :flying? (which)
		; (. drones :flying? which) -> :t | :nil
		(/= (elem-get (elem-get (get :fliers this) which) +flier_flight) +flight_fall))

	(defmethod :under (eye way slack)
		; (. drones :under eye way slack) -> :nil | num
		;which of them a line from an eye goes to, (view-nearest)
		(view-nearest (map (const first) (get :fliers this)) eye way +drone_big slack))

	(defmethod :step (dt far mates)
		; (. drones :step dt far mates) -> drones
		;all of them on by dt, about a squad so far along the course, its robots
		;at some places
		(raise :fliers :clock)
		(setq clock (+ clock dt))
		(defq middle (nums-scale (reduce (const nums-add) mates +drone_still) (recip (n2d (max 1 (length mates))))))
		(each (lambda (flier)
				(if (= (elem-get flier +flier_flight) +flight_fall)
					(. this :falls flier (!) dt far)
					(. this :flies flier (!) dt far middle mates))) fliers)
		(lower :clock)
		this)

	(defmethod :falls (flier which dt far)
		; (. drones :falls flier which dt far)
		;one that is hit, down by dt, its fans running down
		(enum-bind +flier flier at vel push turn look flight left to fans beacon yaw lift world)
		(. world :step dt)
		(elem-set flier +flier_at (. world :place 0))
		(elem-set flier +flier_turn (. world :turn 0))
		(elem-set flier +flier_vel (. world :vel 0))
		(elem-set flier +flier_left (- left dt))
		(elem-set flier +flier_fans (+ fans (* dt +fan_rate (fans-run left))))
		;another for it, once it has lain there
		(if (<= left +double_0) (elem-set (get :fliers this) which (. this :new far))))

	(defmethod :flies (flier which dt far middle mates)
		; (. drones :flies flier which dt far middle mates)
		;one in the air on by dt: to where it is to go, off from what is near,
		;looking at the nearest of the robots
		(enum-bind +flier flier at vel push turn look flight left to fans beacon yaw lift)
		(setq left (- left dt))
		(cond
			((= flight +flight_enter) (if (< (vec-dist at to) +enter_near) (setq flight +flight_hold left (. this :chance +fly_long))))
			((<= left +double_0)
				(setq flight (elem-get (const (nums +flight_hold +flight_drift +flight_drift +flight_circle)) (n2i (. this :chance '(0.0 3.999))))
					left (. this :chance +fly_long) to (. this :somewhere far))))
		(when (= flight +flight_circle)
			(defq a (+ (* clock +circle_rate) (/ (* +double_2pi (n2d which)) (n2d (length fliers)))))
			(setq to (nums-add middle (doubles (* +circle_far (sin a)) (const (n2d 2.2)) (* +circle_far (cos a))))))
		(defq fast (if (= flight +flight_enter) +fly_enter +fly_fast) wants (limit-to (nums-scale (nums-sub to at) +fly_ease) fast)
			off (lambda (out other near)
				(defq way (nums-sub at other) long (max (const (n2d 0.01)) (vec-length way)))
				(if (< long near) (nums-add out (nums-scale way (/ (* +fly_away (- +double_1 (/ long near))) long))) out))
			asks (nums-scale (nums-sub wants vel) +double_3))
		(each (lambda (other) (if (/= (!) which) (setq asks (off asks (first other) +fly_apart)))) fliers)
		(each (lambda (mate) (setq asks (off asks mate +fly_shy))) mates)
		;never down on to the course
		(defq floor_at (+ (second middle) +double_1))
		(if (< (second at) floor_at) (setq asks (nums-add asks (doubles +double_0 (* +fly_away (- floor_at (second at))) +double_0))))
		(setq push (vec-lerp push (limit-to asks +fly_push) (min +double_1 (* dt +double_8))) vel (nums-add vel (nums-scale push dt)) at (nums-add at (nums-scale vel dt)))
		;it looks at the robot nearest it, level, its lean its own
		(defq near (reduce (lambda (best mate) (if (< (vec-dist mate at) (vec-dist best at)) mate best)) mates middle) way (nums-sub near at))
		(if (> (vec-length (doubles (first way) +double_0 (third way))) +double_1/2)
			(setq look (vec-norm (vec-lerp look (vec-norm way) (min +double_1 (* dt +look_ease))))))
		(setq turn (lean-turn (nums-add-scaled push vel +fly_drag) (doubles (first look) +double_0 (third look))))
		;its gun to the same one, as quick as it turns and as far as it tilts
		(bind '(x y z) (quat-vec3-rot (quat-conj turn) way))
		(defq most (* dt +gun_rate) by (lambda (now to) (+ now (max (neg most) (min most to)))) off_yaw (- (atan2 x z) yaw)
			off_yaw (- off_yaw (* +double_2pi (floor (+ (/ off_yaw +double_2pi) +double_1/2)))))
		(setq yaw (by yaw off_yaw) lift (by lift (- (max +gun_up (min +gun_down (atan2 (neg y) (sqrt (+ (* x x) (* z z)))))) lift)))
		(each (# (elem-set flier %0 %1)) (const (nums +flier_at +flier_vel +flier_push +flier_turn +flier_look +flier_flight +flier_left +flier_to +flier_fans +flier_beacon +flier_yaw +flier_lift))
			(list at vel push turn look flight left to (+ fans (* dt +fan_rate)) (+ beacon (* dt +blink_rate)) yaw lift)))

	(defmethod :heard (eye right)
		; (. drones :heard eye right) -> ((loud side pitch) ...)
		;how each is heard from an eye, right the way to its right: the quieter
		;the further off, higher the harder its fans push, the turns of a fan as
		;the root of what it holds up, and running down in one that falls
		(map (lambda (flier)
				(enum-bind +flier flier at vel push turn look flight left)
				(bind '(near side) (sfx-heard (nums-sub at eye) right +buzz_half))
				(defq runs (if (= flight +flight_fall) (fans-run left) +double_1)
					pitch (* (+ +double_1 (* +buzz_apart (n2d (- (% (* (!) 3) 8) 3)))) (sqrt (/ (vec-length (nums-add push (const (doubles +double_0 (n2d 9.81) +double_0)))) +pull_down))))
				(if (= flight +flight_fall) (setq pitch (+ +double_1/4 (* +double_2 runs))))
				(list (* +buzz_loud near near (min +double_1 (* +double_4 runs))) side (max +double_1/4 pitch)))
			(get :fliers this)))

	(defmethod :instances ()
		; (. drones :instances) -> ((shape floats) ...)
		;all of them as droid_vertex.shader has them, a +drone each: where each
		;part is, 1, and its turn
		(raise :fliers :clock)
		(defq all (lists +drone_size))
		(each (lambda (flier)
				(enum-bind +flier flier at vel push turn look flight left to fans beacon yaw lift)
				(unless (= flight +flight_fall)
					(setq at (nums-add at (doubles +double_0 (* +bob_high (sin (+ (* clock +bob_rate) (n2d (!))))) +double_0))))
				(defq put (lambda (shape own own_turn)
					(defq place (nums-add at (quat-vec3-rot turn own)) way (quat-mul turn own_turn))
					(push (elem-get all shape) (doubles (first place) (second place) (third place) +double_1 (second way) (third way) (last way) (first way)))))
				(put +drone_pod +drone_still (quat-unity))
				;its eye nods to what it looks at, or hangs
				(defq own (quat-vec3-rot (quat-conj turn) look))
				(put +drone_eye (doubles-of +drone_eye_at) (quat-axis-angle (const (doubles +double_1 +double_0 +double_0))
					(if (= flight +flight_fall) (const (n2d 0.7)) (max (const (n2d -0.6)) (min (const (n2d 1.2)) (atan2 (neg (second own)) (max +double_1/10 (third own))))))))
				(each (lambda (fan) (put +drone_fan (doubles-of fan) (quat-axis-angle +drone_up (if (even? (!)) fans (neg fans))))) +drone_fans)
				(defq round (quat-axis-angle +drone_up yaw))
				(put +drone_house (doubles-of +drone_house_at) round)
				(put +drone_gun (nums-add (doubles-of +drone_house_at) (quat-vec3-rot round (doubles-of +drone_gun_at))) (quat-mul round (quat-axis-angle (const (doubles +double_1 +double_0 +double_0)) lift)))
				(put +drone_beacon (doubles-of +drone_beacon_at) (quat-axis-angle +drone_up beacon)))
			fliers)
		(filter (# (nempty? (second %0))) (map (# (list (!) (nums-convert (reduce (const cat) %0 (doubles)) (floats)))) all)))
)

;module
(export-symbols '())
(export-classes '(Drones))
(env-pop)
