;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The drones: fliers on four fans that keep about the squad, what a gunner is
; to learn to shoot at, and the other side's in a game. Each goes by how it
; flies, a +flight: it comes in from far off, holds, drifts from place to
; place, or goes round the squad; and one that is hit falls, a box of
; lib/physics/jointed.inc's, tumbling down over the course, burning and
; then blowing up, and another comes in for it.
;
; One flies as its fans can push it: it is told where to go, goes no faster and
; is pushed no harder than it can be, leans the way it is pushed, and keeps
; clear of the others, of the robots, and of the course and its lamp posts, a
; world of lib/physics/world.inc's it asks what is near and what is in the way,
; (course-world). How it looks is ./looks.inc's, drawn as
; a droid is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/quaternion.inc")
(import "lib/math/random.inc")
(import "lib/math/view.inc")
(import "lib/physics/jointed.inc")
(import "lib/physics/world.inc")
(import "service/audio/app.inc")
(import "./course.inc")
(import "./arms.inc")

;how one flies
(enums +flight 0
	(enum enter hold drift circle fall))
;one: where it is, how fast it goes and how it is pushed, how it is turned, the
;way its eye looks; how it flies, how long yet, and where to; how far round its
;fans and its beacon are; its gunner; what it has left before
;it falls, 1 a light gun's shot; is it burning, down on the course; and what it falls in, once it is hit
(enums +flier 0
	(enum at vel push turn look flight left to fans beacon gunner armour burning world))
;what has become of one, for who shows it, (what flier) each: it lies where it
;fell, and burns, and it blows up
(enums +fate 0
	(enum lies blows))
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
	+buzz_loud (n2d 0.26) +buzz_half (n2d 4) +buzz_apart (n2d 0.035)
	;how far off it comes in from, how high over the course, and how near where
	;it is to go it has come
	+enter_far (n2d 38) +enter_high (n2d 12) +enter_near (n2d 2)
	;where it goes to: so far ahead of the squad or behind, to its side, and up,
	;the least and the most; and how far from the squad it goes round it, and
	;how fast
	+to_ahead ''(-3.0 9.0) +to_side ''(2.5 6.0) +to_high ''(1.6 3.6) +circle_far (n2d 5.5) +circle_rate (n2d 0.55)
	;how long it flies one way, seconds, how long one that is
	;shot down has at most, and how long it burns, once it lies still
	+fly_long ''(3.0 7.0) +down_long +double_5 +down_burns (n2d 2.4)
	;how fast its fans go round and its beacon, how it bobs and how often, and
	;how fast it turns to what it looks at
	+fan_rate (n2d 37) +blink_rate (n2d 5) +bob_high (n2d 0.05) +bob_rate (n2d 2.1) +look_ease (n2d 3)
	;where its gun tilts, under what that turns on, and how many shots of a light
	;gun it takes to bring it down; and how long one falls before it can be said
	;to lie there, of what is left of its time
	+gun_hangs (doubles +double_0 (neg (first (elem-get +weapons +weapon_sting))) +double_0) +drone_armour +double_6 +drone_falls (n2d 4.3)
	;how far from its middle one is to be pointed at; what it falls as: half its sizes, its weight and how hard it is hit
	+drone_big (n2d 0.4) +drone_half (doubles (n2d 0.34) (n2d 0.07) (n2d 0.28)) +drone_weight (n2d 5) +drone_spin (n2d 7)
	;a lamp post's arm, from its top, and how it is turned
	+arm_at (doubles (n2d 0.6) (n2d -0.07) +double_0) +arm_half (doubles (n2d 0.7) (n2d 0.12) (n2d 0.2))
	;how near what stands may be, how hard it keeps from that, how far ahead of
	;itself it looks for it, seconds, how wide the way it takes is to be, and how
	;many places it thinks of to find one that is clear, with a clear way to it
	+fly_clear (n2d 1.1) +fly_off (n2d 26) +fly_ahead (n2d 0.45) +fly_wide (n2d 0.5) +fly_tries 5
	+drone_up (doubles +double_0 +double_1 +double_0) +drone_still (doubles +double_0 +double_0 +double_0) +pull_down (n2d 9.81))

(defq ;the ground under the course, for one that falls past it
	+ground_box `',(list (doubles +double_0 (- +double_-1/2 +ground_down) +double_0) (doubles (n2d 900) +double_1/2 (n2d 900)) :nil))

(defun course-posts (pieces)
	; (course-posts pieces) -> ((at half turn) ...)
	;the boxes of the lamp posts of a course, each its post and its arm, over it
	(reduce (lambda (out (& post))
			(when post
				(bind '(foot high turn) post)
				(defq turn (quat-axis-angle +drone_up turn))
				(push out (list (nums-add foot (doubles +double_0 (* high +double_1/2) +double_0)) (doubles +double_1/10 (* high +double_1/2) +double_1/10) turn)
					(list (nums-add (nums-add foot (doubles +double_0 high +double_0)) (quat-vec3-rot turn +arm_at)) +arm_half turn)))
			out) (course-lamps pieces) (list)))

(defun course-world (boxes)
	; (course-world boxes) -> physics
	;what is not to be flown into, some boxes, (at half turn) each, that never
	;move, to be asked of: what is near a place, and what a way meets
	(defq world (Physics (doubles +double_0 +double_0 +double_0) +double_8))
	(each (lambda ((at half turn))
			(. world :fix :course :box at (list :box (first half) (second half) (third half)) :type 1 :turn (ifn turn (quat-unity)))) boxes)
	world)

(defun bobbed (at clock which)
	; (bobbed at clock which) -> doubles
	;where one of them is seen, and shoots from: a little up and down
	(nums-add at (doubles +double_0 (* +bob_high (sin (+ (* clock +bob_rate) (n2d which)))) +double_0)))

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
	(defq stands (cat (course-solids course) (course-posts course) (list +ground_box)))
	(def this :course course :state seed :world (course-world stands) :side (ifn side +side_theirs) :wanted 0 :fates (list) :fliers (list) :clock +double_0
		;what a fallen one meets
		:stands stands)

	(defmethod :chance (range)
		; (. drones :chance range) -> double
		;a number at random between the two of a range
		(bind '(r state) (rnd-next (get :state this)))
		(def this :state state)
		(bind '(least most) (map (const n2d) range))
		(+ least (* r (- most least))))

	(defmethod :many (many far)
		; (. drones :many many far) -> whiches
		;how many of them there are to be: more come in, over so far along the
		;course; or which of them, picked at random, are to be brought down, that
		;none comes in for, (:falls)
		(def this :wanted many)
		(raise :fliers)
		(times (max 0 (- many (length fliers))) (push fliers (. this :new far)))
		(defq flying (list) out (list))
		(each (lambda (&ignore) (if (. this :flying? (!)) (push flying (!)))) fliers)
		(times (max 0 (- (length flying) many))
			(defq at (n2i (. this :chance (list 0 (length flying)))))
			(push out (elem-get flying at))
			(setq flying (erase flying at (inc at))))
		out)

	(defmethod :new (far)
		; (. drones :new far) -> flier
		;one that comes in from far off, from any side
		(defq round (. this :chance '(0.0 6.2832)) to (. this :somewhere far)
			at (nums-add to (doubles (* +enter_far (sin round)) +enter_high (* +enter_far (cos round)))) way (vec-norm (nums-sub to at)))
		(list at (nums-scale way +fly_enter) +drone_still (quat-unity) way +flight_enter +double_0 to (. this :chance '(0.0 6.2832)) (. this :chance '(0.0 6.2832)) (Gunner (drone-battery)) +drone_armour :nil :nil))

	(defmethod :somewhere (far &optional from)
		; (. drones :somewhere far [from]) -> doubles
		;a place over the course near so far along it, clear of what stands, and
		;the way to it clear, from from; or the last it thought of
		(defq tries +fly_tries at :nil world (get :world this))
		(until (or (< (-- tries) 0)
				(progn
					(setq at (. this :place far))
					(and (empty? (. world :near at +fly_clear))
						(or (not from) (progn
							(defq way (nums-sub at from) long (max +double_1/10 (vec-length way)))
							(not (. world :cast from (nums-scale way (recip long)) long +fly_wide))))))))
		at)

	(defmethod :place (far)
		; (. drones :place far) -> doubles
		;a place over the course near so far along it, to the one side or the
		;other
		(defq course (get :course this) at (course-at course (max +double_0 (+ far (. this :chance +to_ahead)))) round (. this :chance '(0.0 6.2832)) off (. this :chance +to_side))
		(nums-add at (doubles (* off (sin round)) (. this :chance +to_high) (* off (cos round)))))

	(defmethod :hit (which push &optional harm)
		; (. drones :hit which push [harm]) -> :t | :nil
		;one of them hit, pushed by so many newton seconds, and does it fall: by
		;so much harm, 1 a light gun's shot, all it can take if not said
		(defq flier (elem-get (get :fliers this) which))
		(enum-bind +flier flier at vel turn armour)
		(elem-set flier +flier_armour (- armour (ifn harm armour)))
		(elem-set flier +flier_vel (nums-add vel (nums-scale push (recip +drone_weight))))
		(defq falls (and (. this :flying? which) (<= (elem-get flier +flier_armour) +double_0)))
		(when falls
			(defq world (. (Jointed) :solids (get :stands this)) spin (map! (# (. this :chance '(-1.0 1.0))) '() 0 3))
			(. world :part at +drone_half +drone_weight turn)
			(. world :send 0 at turn (nums-add vel (nums-scale push (recip +drone_weight))) (nums-scale (apply (const doubles) spin) +drone_spin))
			(elem-set flier +flier_flight +flight_fall)
			(elem-set flier +flier_left +down_long)
			(elem-set flier +flier_world world))
		falls)

	(defmethod :flying? (which)
		; (. drones :flying? which) -> :t | :nil
		(/= (elem-get (elem-get (get :fliers this) which) +flier_flight) +flight_fall))

	(defmethod :under (eye way slack)
		; (. drones :under eye way slack) -> :nil | num
		;which of them a line from an eye goes to, (view-nearest)
		(view-nearest (map (const first) (get :fliers this)) eye way +drone_big slack))

	(defmethod :targets ()
		; (. drones :targets) -> ((at vel radius) | :nil ...)
		;as what shoots at them has them, those that fly
		(map (# (if (/= (elem-get %0 +flier_flight) +flight_fall) (list (first %0) (second %0) +drone_big))) (get :fliers this)))

	(defmethod :shoot (dt targets &optional favoured)
		; (. drones :shoot dt targets [favoured]) -> ((at way mark) ...)
		;the guns of those that are about the squad on by dt, and the shots they
		;fire, one of what they shoot at favoured a little
		(reduce (lambda (out flier)
				(enum-bind +flier flier at vel push turn look flight left to fans beacon gunner)
				(if (or (= flight +flight_fall) (= flight +flight_enter)) out
					(cat out (. gunner :step dt (bobbed at (get :clock this) (!)) turn targets (get :world this) favoured)))) (get :fliers this) (list)))

	(defmethod :step (dt far mates)
		; (. drones :step dt far mates) -> drones
		;all of them on by dt, about a squad so far along the course, its robots
		;at some places, and what has become of any, :fates, a +fate each
		(def this :fates (list))
		(raise :fliers :clock)
		(setq clock (+ clock dt))
		(defq middle (nums-scale (reduce (const nums-add) mates +drone_still) (recip (n2d (max 1 (length mates))))))
		(each (lambda (flier)
				(if (= (elem-get flier +flier_flight) +flight_fall)
					(. this :falls flier (!) dt far)
					(. this :flies flier (!) dt far middle mates))) fliers)
		(setq fliers (filter (# %0) fliers))
		(lower :clock :fliers)
		this)

	(defmethod :falls (flier which dt far)
		; (. drones :falls flier which dt far)
		;one that is hit, down by dt, its fans running down
		(enum-bind +flier flier at vel push turn look flight left to fans beacon gunner armour burning world)
		(. world :step dt)
		(elem-set flier +flier_at (. world :place 0))
		(elem-set flier +flier_turn (. world :turn 0))
		(elem-set flier +flier_vel (. world :vel 0))
		(elem-set flier +flier_left (- left dt))
		(elem-set flier +flier_fans (+ fans (* dt +fan_rate (fans-run left))))
		;down and still, it burns, and then blows up, and there is another for it,
		;if there are to be as many
		(when (and (not burning) (< left +drone_falls) (< (vec-length vel) +double_1/2))
			(elem-set flier +flier_burning :t)
			(elem-set flier +flier_left (min left +down_burns))
			(push (get :fates this) (list +fate_lies flier)))
		(when (<= left +double_0)
			(push (get :fates this) (list +fate_blows flier))
			(defq fliers (get :fliers this))
			(elem-set fliers which (if (<= (length (filter (# %0) fliers)) (get :wanted this)) (. this :new far)))))

	(defmethod :flies (flier which dt far middle mates)
		; (. drones :flies flier which dt far middle mates)
		;one in the air on by dt: to where it is to go, off from what is near,
		;looking at the nearest of the robots
		(enum-bind +flier flier at vel push turn look flight left to fans beacon)
		(setq left (- left dt))
		(cond
			((= flight +flight_enter) (if (< (vec-dist at to) +enter_near) (setq flight +flight_hold left (. this :chance +fly_long))))
			((<= left +double_0)
				(setq flight (elem-get (const (nums +flight_hold +flight_drift +flight_drift +flight_circle)) (n2i (. this :chance '(0.0 3.999))))
					left (. this :chance +fly_long) to (. this :somewhere far at))))
		(when (= flight +flight_circle)
			(defq a (+ (* clock +circle_rate) (/ (* +double_2pi (n2d which)) (n2d (length fliers)))))
			(setq to (nums-add middle (doubles (* +circle_far (sin a)) (const (n2d 2.2)) (* +circle_far (cos a))))))
		(defq fast (if (= flight +flight_enter) +fly_enter +fly_fast) wants (limit-to (nums-scale (nums-sub to at) +fly_ease) fast)
			off (lambda (out other near)
				(defq way (nums-sub at other) long (max (const (n2d 0.01)) (vec-length way)))
				(if (< long near) (nums-add out (nums-scale way (/ (* +fly_away (- +double_1 (/ long near))) long))) out))
			asks (nums-scale (nums-sub wants vel) +double_3))
		(each (lambda (other) (and other (/= (!) which) (setq asks (off asks (first other) +fly_apart)))) fliers)
		(each (lambda (mate) (setq asks (off asks mate +fly_shy))) mates)
		;off what stands where it is, and where it will be soon
		(each (lambda (from)
				;the way given is to what is near
				(each (lambda ((& deep way)) (setq asks (nums-sub asks (nums-scale way (* +fly_off (/ deep +fly_clear))))))
					(. (get :world this) :near from +fly_clear))) (list at (nums-add at (nums-scale vel +fly_ahead))))
		;never down on to the course
		(defq floor_at (+ (second middle) +double_1))
		(if (< (second at) floor_at) (setq asks (nums-add asks (doubles +double_0 (* +fly_away (- floor_at (second at))) +double_0))))
		(setq push (vec-lerp push (limit-to asks +fly_push) (min +double_1 (* dt +double_8))) vel (nums-add vel (nums-scale push dt)) at (nums-add at (nums-scale vel dt)))
		;it looks at the robot nearest it, level, its lean its own
		(defq near (reduce (lambda (best mate) (if (< (vec-dist mate at) (vec-dist best at)) mate best)) mates middle) way (nums-sub near at))
		(if (> (vec-length (doubles (first way) +double_0 (third way))) +double_1/2)
			(setq look (vec-norm (vec-lerp look (vec-norm way) (min +double_1 (* dt +look_ease))))))
		(setq turn (lean-turn (nums-add-scaled push vel +fly_drag) (doubles (first look) +double_0 (third look))))
		(each (# (elem-set flier %0 %1)) (const (nums +flier_at +flier_vel +flier_push +flier_turn +flier_look +flier_flight +flier_left +flier_to +flier_fans +flier_beacon))
			(list at vel push turn look flight left to (+ fans (* dt +fan_rate)) (+ beacon (* dt +blink_rate)))))

	(defmethod :heard (eye right)
		; (. drones :heard eye right) -> ((loud side pitch) ...)
		;how each is heard from an eye, right the way to its right: the quieter
		;the further off, higher and louder the harder its fans push, the turns of a fan as
		;the root of what it holds up, and running down in one that falls
		(map (lambda (flier)
				(enum-bind +flier flier at vel push turn look flight left)
				(bind '(near side) (sfx-heard (nums-sub at eye) right +buzz_half))
				(defq runs (if (= flight +flight_fall) (fans-run left) +double_1)
					power (sqrt (/ (vec-length (nums-add push (doubles +double_0 +pull_down +double_0))) +pull_down))
					pitch (* (+ +double_1 (* +buzz_apart (n2d (- (% (* (!) 3) 8) 3)))) power))
				(if (= flight +flight_fall) (setq power +double_1 pitch (+ +double_1/4 (* +double_2 runs))))
				(list (* +buzz_loud near near power power (min +double_1 (* +double_4 runs))) side (max +double_1/4 pitch)))
			(get :fliers this)))

	(defmethod :instances ()
		; (. drones :instances) -> ((shape floats) ...)
		;all of them as droid_vertex.shader has them, a +drone each: where each
		;part is, 1, and its turn
		(raise :fliers :clock)
		(defq all (lists +drone_size))
		(each (lambda (flier)
				(enum-bind +flier flier at vel push turn look flight left to fans beacon gunner)
				(unless (= flight +flight_fall)
					(setq at (bobbed at clock (!))))
				(defq put (lambda (shape own own_turn)
					(defq place (nums-add at (quat-vec3-rot turn own)) way (quat-mul turn own_turn))
					(push (elem-get all shape) (doubles (first place) (second place) (third place) +double_1 (second way) (third way) (last way) (first way)))))
				(put +drone_pod +drone_still (quat-unity))
				;its eye nods to what it looks at, or hangs
				(defq own (quat-vec3-rot (quat-conj turn) look))
				(put +drone_eye (doubles-of +drone_eye_at) (quat-axis-angle (const (doubles +double_1 +double_0 +double_0))
					(if (= flight +flight_fall) (const (n2d 0.7)) (max (const (n2d -0.6)) (min (const (n2d 1.2)) (atan2 (neg (second own)) (max +double_1/10 (third own))))))))
				(each (lambda (fan) (put +drone_fan (doubles-of fan) (quat-axis-angle +drone_up (if (even? (!)) fans (neg fans))))) +drone_fans)
				(bind '(house gun) (battery-turns (get :battery gunner)))
				(defq stands (doubles-of (second +drone_arm)))
				(put +drone_house stands house)
				(put +drone_gun (nums-add stands (quat-vec3-rot house +gun_hangs)) (quat-mul house gun))
				(put +drone_beacon (doubles-of +drone_beacon_at) (quat-axis-angle +drone_up beacon)))
			fliers)
		(filter (# (nempty? (second %0))) (map (# (list (!) (nums-convert (reduce (const cat) %0 (doubles)) (floats)))) all)))
)

;module
(export-symbols '(course-world))
(export-classes '(Drones))
(env-pop)
