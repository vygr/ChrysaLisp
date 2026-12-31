;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Mover, the one way things move: each body a place and a velocity, a
; kick and a shove still to take up and, if it tumbles, a spin and a turn;
; each with its own numbers, as a Nav has its own: how heavy, how damped,
; how fast at most, how fast it takes up a kick and a shove, how it follows
; another, how it bounces, grinds and grips. Not a physics engine: no
; forces summed, no solver. Kicks, shoves and hits change it, and a step
; moves all of it:
;
;	(defq m (Mover (doubles 1000.0 1000.0 1000.0)))
;	(defq rock (. m :add at vel spin))
;	(. m :set rock :mass (* bulk bulk bulk) :spin_top (/ +rim bulk))
;	(. m :impulse rock dv)	a kick, by its mass
;	(. m :push rock dv)	a change of velocity, mass or not
;	(. m :shove rock d)	a change of place, eased in, never a jump
;	(. m :hit a b way depth ra rb)	two meeting, bounced and shoved apart
;	(. m :step dt)
;
; Its places, velocities, shoves and spins are the app's own doubles, given
; to :add, so what reads them reads them moved; a spin is (wx wy wz qw qx
; qy qz), how fast it turns about which way and how it is turned. A body
; may follow another, its velocity that one's, as a buoy keeps by a rock;
; align its velocity to a way it faces, as a ship; or be kinematic, moved
; by the app alone and moving others as if it were too heavy to move.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "./consts.inc")

;the step, in VP, lib/physics/lisp.vp
(ffi (path-to-absolute "./step") move-step)
;the pulls of a step, all in one go, in VP, lib/physics/lisp.vp
(ffi (path-to-absolute "./attract") move-attract)
; (move-attract pairs places vels kicks takes kin pulls both wrap reach soft k) -> :nil
;two bodies meeting, the bounce, grind, grip and shove of it, in VP
(ffi (path-to-absolute "./flock") move-flock)
; (move-flock kept thing near places vels middle velocity push) -> num
;what a flock steers by, (. physics :flock), in VP: of the things kept,
;thing not one of them, how many, and to the three doubles given their
;middle, their mean velocity and the push away from those nearer than near
(ffi (path-to-absolute "./hit") move-hit)
; (move-hit block a b way depth ra rb ease arm_a arm_b) -> closing
(ffi (path-to-absolute "./boxes") move-boxes)
; (move-boxes block places a b way depth ha hb bounce grind) -> :nil

;module
(env-push)

(defq +move_none (doubles +double_0 +double_0 +double_0)
	;a body's numbers when not said: as heavy as 1, no drag, no top speed,
	;a shove eased in at 10 a second, a little bounce, no grind nor grip,
	;no top spin
	+move_rate (n2d 10) +move_bounce +double_1/10)

(defun move-add-to (v dv k)
	; (move-add-to v dv k)
	;v made more by k of dv, in place
	(elem-set v 0 (+ (first v) (* (first dv) k)))
	(elem-set v 1 (+ (second v) (* (second dv) k)))
	(elem-set v 2 (+ (third v) (* (third dv) k))))

(defclass Mover (&optional wrap) :nil
	; (Mover [wrap]) -> mover
	;bodies in a box that goes on every way, wrap its size each way, a place
	;out of one side in at the other; or in all of space. Its :flow_fn,
	;(flow_fn place) -> :nil | velocity, the velocity of what a body is in
	;there, a river's, a current's, the wind's, that drag takes it to
	(def this :wrap wrap :flow_fn :nil :places (list) :vels (list) :shoves (list) :kicks (list) :spins (list)
		:faces (list) :accels (list) :flows (list)
		:inv_mass (doubles) :drag (doubles) :top (doubles) :cruise (doubles) :rate (doubles) :take (doubles) :bounce (doubles)
		:grind (doubles) :grip (doubles) :spin_top (doubles) :gyre (doubles) :align (doubles) :follows (nums)
		:follow_rate (doubles) :kinematic (nums) :live (nums) :pull (doubles) :pulls_back (nums)
		:settle (doubles) :lift (doubles) :free (list))
	;what a hit reads and changes, as the native of it takes them, move-hit,
	;and a world's sweep, to bounce what meets with no handler, (:block)
	(def this :block (list (get :vels this) (get :shoves this) (get :spins this) (get :inv_mass this) (get :kinematic this)
		(get :bounce this) (get :grind this) (get :grip this) (get :spin_top this) (get :gyre this)
		(get :lift this)))

	(defmethod :add (place &optional vel spin shove)
		; (. mover :add place [vel spin shove]) -> id
		;a body at a place, going at a velocity, tumbling by a spin, a shove
		;to go, each the app's own doubles, or new; its numbers as not said
		(defq vel (ifn vel (cat +move_none)) shove (ifn shove (cat +move_none))
			id (if (nempty? (get :free this)) (pop (get :free this)) (length (get :places this))))
		(each (lambda (key v)
				(defq vs (get key this))
				(if (< id (length vs)) (elem-set vs id v) (push vs v)))
			'(:places :vels :shoves :kicks :spins :faces :accels :flows :inv_mass :drag :top :cruise :rate :take :bounce
				:grind :grip :spin_top :gyre :align :follows :follow_rate :kinematic :live :pull :pulls_back :settle :lift)
			(list place vel shove (cat +move_none) spin :nil :nil :nil +double_1 +double_0 +double_0 +double_0 +move_rate +double_0
				+move_bounce +double_0 +double_0 +double_0 +double_0 +double_0 -1 +double_0 0 1 +double_0 0 +double_0 +double_0))
		id)

	(defmethod :remove (id)
		; (. mover :remove id) -> mover
		;a body gone, its number used again
		(elem-set (get :live this) id 0)
		(elem-set (get :follows this) id -1)
		;and none follow it now
		(defq follows (get :follows this))
		(while (defq i (find id follows)) (elem-set follows i -1))
		(push (get :free this) id)
		this)

	(defmethod :set (id &rest pairs)
		; (. mover :set id key val ...) -> mover
		;a body's numbers: :mass; :drag, its damping, a share a second of how
		;much faster it goes than what it is in, still, or its :flow, a
		;velocity of its own, or the mover's :flow_fn of where it is; :accel,
		;a steady acceleration, gravity or a thrust held, :nil none; :top its
		;most speed, 0 none; :cruise a speed its drag takes it down to and no
		;further, 0 none, so only what is over it is damped, a flow not used; :take how fast it takes up a kick, a share a
		;second, 0 at once; :rate how fast a shove eases in, a share a second;
		;:bounce; :grind the share of a sideways slide a hit takes; :grip how
		;hard that slide spins it; :spin_top; :gyre how far out its mass is, on
		;average, so how hard a hit off its middle spins it, 0 not at all; :align how fast its velocity
		;turns to the way it faces, a share a second; :follows the body whose
		;velocity it has, -1 none, and :follow_rate how fast it comes to it, a
		;share a second, 0 at once; :kinematic :t or :nil; :pull how hard it
		;pulls what is near it, (:attract), its pull's mass, 0 not at all, and
		;:pulls_back :t if what it pulls will be told of the same pair the
		;other way, so of two such the pair is pulled the once; :settle a speed
		;under which its shove holds it up, or puts it up out of a fixed box,
		;(:boxes), but no higher, so things in each other as they come to rest
		;are not all put up out of that, a heap that grows, 0 never
		(each (lambda ((key val))
				(case key
					(:mass (elem-set (get :inv_mass this) id (if (> val +double_0) (recip val) +double_0)))
					(:kinematic (elem-set (get :kinematic this) id (if val 1 0)))
					(:pulls_back (elem-set (get :pulls_back this) id (if val 1 0)))
					(:accel (elem-set (get :accels this) id val))
					(:flow (elem-set (get :flows this) id val))
					(:t (elem-set (get key this) id val))))
			(partition pairs 2))
		this)

	(defmethod :place (id)
		; (. mover :place id) -> doubles
		(elem-get (get :places this) id))

	(defmethod :vel (id)
		; (. mover :vel id) -> doubles
		(elem-get (get :vels this) id))

	(defmethod :turned (id)
		; (. mover :turned id) -> doubles
		;how one that spins is turned now, a quaternion
		(slice (elem-get (get :spins this) id) +whirl_turn_first +whirl_size))

	(defmethod :mass (id)
		; (. mover :mass id) -> double
		;0 for a kinematic body, as heavy as can be
		(defq im (elem-get (get :inv_mass this) id))
		(if (or (= im +double_0) (= (elem-get (get :kinematic this) id) 1)) +double_0 (recip im)))

	(defmethod :face (id way)
		; (. mover :face id way) -> mover
		;the way a body faces, its velocity turned to it as fast as :align
		(elem-set (get :faces this) id way)
		this)

	(defmethod :impulse (id dv)
		; (. mover :impulse id dv) -> mover
		;a kick, its velocity to change by dv over its mass, taken up as
		;fast as its :take
		(. this :push id dv (elem-get (get :inv_mass this) id)))

	(defmethod :push (id dv &optional k)
		; (. mover :push id dv [k]) -> mover
		;its velocity to change by k of dv, 1 if not said, whatever its
		;mass: at once, or as a kick taken up as fast as its :take
		(when (= (elem-get (get :kinematic this) id) 0)
			(move-add-to (elem-get (get (if (> (elem-get (get :take this) id) +double_0) :kicks :vels) this) id)
				dv (ifn k +double_1)))
		this)

	(defmethod :shove (id d &optional as_now)
		; (. mover :shove id d [as_now]) -> mover
		;its place to change by d more, eased in over its steps, never a jump;
		;or as_now, d all it is still to change, a correction measured afresh
		;each step, so it does not add up while it is easing in
		(defq s (elem-get (get :shoves this) id))
		(if as_now (nums-scale d +double_1 s) (move-add-to s d +double_1))
		this)

	(defmethod :spin (id dw)
		; (. mover :spin id dw) -> mover
		;its spin made faster about a way, no faster than its :spin_top, if
		;it has one
		(when (defq spin (elem-get (get :spins this) id))
			(defq wx (+ (first spin) (first dw)) wy (+ (second spin) (second dw))
				wz (+ (third spin) (third dw)) w (sqrt (+ (* wx wx) (* wy wy) (* wz wz)))
				most (elem-get (get :spin_top this) id) k (if (and (> most +double_0) (> w most)) (/ most w) +double_1))
			(elem-set spin +whirl_x (* wx k))
			(elem-set spin +whirl_y (* wy k))
			(elem-set spin +whirl_z (* wz k)))
		this)

	(defmethod :block ()
		; (. mover :block) -> list
		;what a hit reads and changes of the bodies, for the native of it
		(get :block this))

	(defmethod :hit (a b way depth ra rb &optional ease arm_a arm_b)
		; (. mover :hit a b way depth ra rb [ease arm_a arm_b]) -> closing
		;two bodies meeting, way of length 1 from a to b, depth how far one is
		;in the other, ra and rb how far each reaches to where they meet: if
		;coming together, bounced apart along the way, the lighter the more,
		;as little as the less of their :bounce; the slide across taken down
		;by their :grind and spinning each by their :grip, the smaller the
		;faster, as a wheel rolls; and shoved apart, the lighter the more,
		;ease of the shove if not all, eased in by their steps; and if arm_a
		;or arm_b, the way from the middle of a or b to where they meet, a hit
		;off its middle spins it, by its :gyre. How fast they were closing,
		;under 0, or 0. All of it in VP, move-hit, lib/physics/lisp.vp, as a
		;world's sweep has it of what meets with no handler
		(move-hit (get :block this) a b way depth ra rb ease arm_a arm_b))

	(defmethod :boxes (a b way depth ha hb bounce grind)
		; (. mover :boxes a b way depth ha hb bounce grind) -> mover
		;two boxes meeting, a and b, b :nil for a fixed thing, way of length
		;1 from a to b, depth how far one is in the other, ha and hb their
		;half sizes: kicked apart at the corners of each in the other, those
		;as deep as the deepest less depth, a few rounds over them, as a
		;solver does, each point closing kicked to part, the more by bounce
		;if it came in faster than 0.5, and its slide taken by grind as far
		;as the kick allows, each turned as hard as a box its size, a
		;kinematic one not at all, as heavy as can be; then shoved apart by
		;all the shove still owed, the lighter the more, off a fixed thing
		;all of it. All of it in VP, move-boxes, lib/physics/lisp.vp
		(move-boxes (get :block this) (get :places this) a (ifn b -1) way depth ha (ifn hb ha) bounce grind)
		this)

	(defmethod :attract (pairs reach soft k)
		; (. mover :attract pairs reach soft k) -> mover
		;the pulls of a step, all in one go: pairs a nums, three numbers a
		;pair, two bodies and how many steps the pair stands for, as a world
		;gathers them, (. physics :gather). Each two no further apart than
		;reach, round the box, are pulled each toward the other: its velocity,
		;or its kick if it takes one up, made more along the way between them
		;by k times the steps, times the other's :pull, over the square of how
		;far and soft more, and over how far. A softened pull of mass, a
		;gravity, the further the less. Done in VP, move-attract
		(move-attract pairs (get :places this) (get :vels this) (get :kicks this) (get :take this) (get :kinematic this)
			(get :pull this) (get :pulls_back this) (ifn (get :wrap this) (const (doubles))) reach soft k)
		this)

	(defmethod :step (dt &optional caller)
		; (. mover :step dt [caller]) -> mover
		;each body moved on dt seconds: as much of its kick taken up as it
		;takes in the time; its velocity come to its leader's if it follows
		;one, turned to the way it faces, damped by its drag, no faster than
		;its top; its place on by it and by as much of its shove as eases in,
		;kept in the box; turned on as fast as it tumbles. A kinematic body
		;moved only by its shove. Done in VP, move-step, the flows of the
		;mover's :flow_fn found first, for the bodies it moves with drag and
		;no flow of their own, all in the one (callback), in the env of who
		;asked, so it sees its own names, not these
		(defq flows (get :flows this) flow_fn (get :flow_fn this))
		(when flow_fn
			(defq ids (list) places (list))
			(each (lambda (at flow drag alive moved)
					(when (and (not flow) (= alive 1) (= moved 0) (> drag +double_0)) (push ids (!)) (push places at)))
				(get :places this) flows (get :drag this) (get :live this) (get :kinematic this))
			(setd caller (penv))
			(defq asked (list places))
			(setq flows (cat flows))
			(each (# (elem-set flows %0 %1)) ids (callback map! caller flow_fn asked)))
		(move-step dt (ifn (get :wrap this) (const (doubles)))
			(get :places this) (get :vels this) (get :shoves this) (get :kicks this) (get :spins this)
			(get :faces this) (get :accels this) flows (get :drag this) (get :top this) (get :cruise this) (get :rate this)
			(get :take this) (get :align this) (get :follow_rate this) (get :follows this) (get :kinematic this)
			(get :live this) (get :settle this) (get :lift this))
		this)
	)

;module
(export-classes '(Mover))
(export-symbols '(move-add-to))
(env-pop)
