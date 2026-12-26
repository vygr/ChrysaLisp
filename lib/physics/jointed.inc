;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Jointed, things made of parts held together by hinges, and motors to
; turn them: a robot, a crane, a trailer, a door. Where a Mover, ./move.inc,
; has bodies that go each its own way and bounce, here is a solver: a part
; is a box with a mass, that falls, and is held up by what it stands on.
;
;	(defq world (Jointed))
;	(. world :solids (list (list at half turn) ...))
;	(defq body (. world :part place half mass) leg (. world :part ...))
;	(defq hip (. world :hinge body leg at axis low high))
;	(. world :drive hip angle most)
;	(. world :step dt)
;
; A step is cut into many small ones. In each every part goes on alone as it
; was going, then each joint pulls its two together again by moving them, the
; lighter the more, then what has gone into the ground is moved out of it, and
; how fast a part goes is how far it was moved in all. So a joint can not wind
; itself up and burst, however it is pulled: at worst it is a little open.
; After Muller and others, "Detailed Rigid Body Simulation with Extended
; Position Based Dynamics", 2020.
;
; The places and turns are the parts' own doubles for as long as a step, new
; ones after it. Parts do not meet each other, only the solids.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././class/struct.inc")
(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/quaternion.inc")

;a joint: its two parts; where it is on each and the way of its axis, in
;each's own space, and a way across the axis, the two the one way as the
;angle is 0; the least and the most it turns; the angle its motor is to
;bring it to, :nil for none, how hard it may turn at most, newton metres, how
;stiff it is, newton metres a radian, and how much it is slowed
(enums +joint 0
	(enum a b arm_a arm_b axis_a axis_b ref_a ref_b low high aim most stiff damp))
;what a part stands on: its middle, half its sizes, and its turn, :nil if
;square to the world
(enums +solid 0
	(enum at half turn))

;a solid as it is kept: with the box square to the world it is in
(enums +near 0
	(enum at half turn low top))

;module
(env-push)

;how many small steps a second, and how many a step at most; what is as none
;at all; how far from what the parts are over the solids are looked for,
;and how much further so it need not be done each step; how well a part grips;
;and a motor's numbers if not said
(defq +small_steps (n2d 960) +small_most 64 +joint_tiny (/ +double_1 (n2d 1000000000))
	+near_reach (n2d 0.1) +near_spare +double_1 +part_grip (n2d 0.9) +motor_stiff (n2d 400) +motor_damp (n2d 4)
	+earth_pull ''(0.0 -9.81 0.0))

(defun part-ease (i v)
	; (part-ease i v) -> vec3
	;how much a part is turned by a twist v, its inertia turned as it is
	(defq q (elem-get turns i))
	(quat-vec3-rot q (nums-mul (quat-vec3-rot (quat-conj q) v) (elem-get inerts i))))

(defun part-spun (i v)
	; (part-spun i v)
	;a part turned by v, the axis as long as the angle, small
	(bind '(x y z) v)
	(defq q (elem-get turns i))
	(elem-set turns i (quat-unit (nums-add-scaled q (quat-mul (doubles +double_0 x y z) q) +double_1/2))))

(defun part-moved (i arm push)
	; (part-moved i arm push)
	;a part pushed at arm from its middle: moved, by its mass, and turned
	(elem-set places i (nums-add-scaled (elem-get places i) push (elem-get lights i)))
	(part-spun i (part-ease i (nums-cross arm push))))

(defun part-light (i arm way)
	; (part-light i arm way) -> double
	;how easily a part is moved that way at arm from its middle
	(defq twist (nums-cross arm way))
	(+ (elem-get lights i) (nums-dot twist (part-ease i twist))))

(defun joint-close (a b arm_a arm_b)
	; (joint-close a b arm_a arm_b)
	;the two places of a joint brought to one
	(defq arm_a (quat-vec3-rot (elem-get turns a) arm_a) arm_b (quat-vec3-rot (elem-get turns b) arm_b)
		off (nums-sub (nums-add (elem-get places b) arm_b) (nums-add (elem-get places a) arm_a)) long (sqrt (nums-dot off off)))
	(when (> long +joint_tiny)
		(defq way (nums-scale off (recip long)) push (nums-scale way (/ long (+ (part-light a arm_a way) (part-light b arm_b way)))))
		(part-moved a arm_a push)
		(part-moved b arm_b (nums-scale push +double_-1))))

(defun joint-turn (a b way angle soft most)
	; (joint-turn a b way angle soft most)
	;the first part turned from the second, by angle about way, each by how
	;easily it is; soft how much it gives, and most the most it may be turned
	;by, :nil for as much as it takes
	(defq ease_a (part-ease a way) ease_b (part-ease b way)
		push (/ angle (+ (nums-dot way ease_a) (nums-dot way ease_b) soft)))
	(if most (setq push (max (neg most) (min most push))))
	(part-spun a (nums-scale ease_a push))
	(part-spun b (nums-scale ease_b (neg push))))

(defun joint-angle (joint)
	; (joint-angle joint) -> angle
	;how far its second part is turned from its first
	(defq qa (elem-get turns (first joint)) qb (elem-get turns (second joint)) axis (quat-vec3-rot qa (elem-get joint +joint_axis_a))
		ra (quat-vec3-rot qa (elem-get joint +joint_ref_a)) rb (quat-vec3-rot qb (elem-get joint +joint_ref_b)))
	(atan2 (nums-dot (nums-cross ra rb) axis) (nums-dot ra rb)))

(defun joint-hold (joint)
	; (joint-hold joint)
	;a joint for one small step: its motor, its ends, its axis and its place
	(enum-bind +joint joint a b arm_a arm_b axis_a axis_b ref_a ref_b low high aim most stiff damp)
	(defq angle (joint-angle joint) way (quat-vec3-rot (elem-get turns a) axis_a))
	(if aim (joint-turn a b way (- angle aim) (/ +double_1 (* stiff h h)) (* most h h)))
	(cond
		((< angle low) (joint-turn a b way (- angle low) +double_0 :nil))
		((> angle high) (joint-turn a b way (- angle high) +double_0 :nil)))
	(defq off (nums-cross (quat-vec3-rot (elem-get turns a) axis_a) (quat-vec3-rot (elem-get turns b) axis_b)) long (sqrt (nums-dot off off)))
	(if (> long +joint_tiny) (joint-turn a b (nums-scale off (recip long)) long +double_0 :nil))
	(joint-close a b arm_a arm_b))

(defun solid-near? (solid at reach)
	; (solid-near? solid at reach) -> :t | :nil
	;is a solid, a +near, within reach of a place, each way
	(defq r (doubles reach reach reach))
	(and (every (const <=) (elem-get solid +near_low) (nums-add at r)) (every (const >=) (elem-get solid +near_top) (nums-sub at r))))

(defun solid-out (solid at)
	; (solid-out solid at) -> :nil | (depth way)
	;how far in a solid a place is, and the shortest way out of it
	(bind '(mid half turn &ignore) solid)
	(defq off (nums-sub at mid) off (if turn (quat-vec3-rot (quat-conj turn) off) off) deep (nums-sub half (nums-abs off)))
	(bind '(dx dy dz) deep)
	(when (and (> dy +double_0) (> dx +double_0) (> dz +double_0))
		(bind '(x y z) off)
		(defq side (# (if (< %0 +double_0) +double_-1 +double_1))
			way (cond
				((<= dy (min dx dz)) (doubles +double_0 (side y) +double_0))
				((<= dx dz) (doubles (side x) +double_0 +double_0))
				((doubles +double_0 +double_0 (side z)))))
		(list (min dx dy dz) (if turn (quat-vec3-rot turn way) way))))

(defun part-stand (i near)
	; (part-stand i near)
	;the corners of a part that are in a solid brought out, and held from
	;sliding by as much as they were pressed
	(defq own (elem-get corners i) low (- (second (elem-get places i)) (elem-get reaches i)))
	(when (some (# (> (second (elem-get %0 +near_top)) low)) near)
		(defq spots (partition (quat-vec3-rot (elem-get turns i) own) 3))
		(each (lambda (arm)
				(defq k (!) at (nums-add (elem-get places i) arm))
				(when (defq hit (some (# (solid-out %0 at)) near))
					(bind '(depth way) hit)
					(defq press (/ depth (part-light i arm way)))
					(part-moved i arm (nums-scale way press))
					;where it was as the small step began, and how far along it
					;has gone since
					(defq arm (quat-vec3-rot (elem-get turns i) (slice own (* k 3) (* (inc k) 3)))
						was (nums-add (elem-get places_was i) (quat-vec3-rot (elem-get turns_was i) (slice own (* k 3) (* (inc k) 3))))
						slid (nums-sub (nums-add (elem-get places i) arm) was) slid (nums-add-scaled slid way (neg (nums-dot slid way))) long (sqrt (nums-dot slid slid)))
					(when (> long +joint_tiny)
						(defq along (nums-scale slid (recip long)) hold (min (/ long (part-light i arm along)) (* press grip)))
						(part-moved i arm (nums-scale along (neg hold))))
					(push touched (list i arm way))))
			spots)))

(defun part-rates (i)
	; (part-rates i)
	;how fast a part goes and turns, by how far it was moved
	(elem-set vels i (nums-scale (nums-sub (elem-get places i) (elem-get places_was i)) rate))
	(bind '(w x y z) (quat-mul (elem-get turns i) (quat-conj (elem-get turns_was i))))
	(elem-set spins i (nums-scale (doubles x y z) (if (< w +double_0) (* +double_-2 rate) (* +double_2 rate)))))

(defun part-rest (i arm way)
	; (part-rest i arm way)
	;one that was brought out of a solid is not to fly off from it
	(defq away (nums-dot (nums-add (elem-get vels i) (nums-cross (elem-get spins i) arm)) way))
	(when (> away +double_0)
		(defq push (nums-scale way (neg (/ away (part-light i arm way)))))
		(elem-set vels i (nums-add-scaled (elem-get vels i) push (elem-get lights i)))
		(elem-set spins i (nums-add (elem-get spins i) (part-ease i (nums-cross arm push))))))

(defun joint-slow (joint)
	; (joint-slow joint)
	;the turning of a joint slowed, never turned round
	(when (> (elem-get joint +joint_damp) +double_0)
		(defq a (first joint) b (second joint) way (quat-vec3-rot (elem-get turns a) (elem-get joint +joint_axis_a))
			ease_a (part-ease a way) ease_b (part-ease b way) light (+ (nums-dot way ease_a) (nums-dot way ease_b))
			push (/ (* (nums-dot (nums-sub (elem-get spins b) (elem-get spins a)) way) (min +double_1 (* (elem-get joint +joint_damp) h light))) light))
		(elem-set spins a (nums-add-scaled (elem-get spins a) ease_a push))
		(elem-set spins b (nums-add-scaled (elem-get spins b) ease_b (neg push)))))

(defun small-step ()
	; (small-step)
	(defq places_was (cat places) turns_was (cat turns) touched (list) fall (nums-scale pull h))
	(each! (lambda ()
			(defq i (!))
			(when (> (elem-get lights i) +double_0)
				(elem-set vels i (nums-add (elem-get vels i) fall))
				(elem-set places i (nums-add-scaled (elem-get places i) (elem-get vels i) h))
				(part-spun i (nums-scale (elem-get spins i) h))))
		'() 0 many)
	(each (const joint-hold) joints)
	(each (lambda (near) (if (nempty? near) (part-stand (!) near))) nears)
	(each! (lambda () (part-rates (!))) '() 0 many)
	(each (lambda ((i arm way)) (part-rest i arm way)) touched)
	(each (const joint-slow) joints))

;module
(defclass Jointed (&optional pull) :nil
	; (Jointed [pull]) -> jointed
	;nothing yet; pull how fast what is let go falls faster, a vec3, the
	;earth's if not said
	(def this :pull (ifn pull (apply (const doubles) (map (const n2d) +earth_pull))) :grip +part_grip
		:places (list) :turns (list) :vels (list) :spins (list) :lights (doubles) :inerts (list) :corners (list) :reaches (doubles)
		:joints (list) :solids (list) :found :nil :about :nil)

	(defmethod :part (place half mass &optional turn)
		; (. jointed :part place half mass [turn]) -> id
		;a box, half its sizes, of so many kilograms, 0 one that is never
		;moved
		(bind '(hx hy hz) half)
		(defq third_of (/ mass +double_3) inert (# (if (> mass +double_0) (recip (* third_of (+ (* %0 %0) (* %1 %1)))) +double_0)))
		(push (get :places this) (cat place))
		(push (get :turns this) (if turn (cat turn) (quat-unity)))
		(push (get :vels this) (doubles +double_0 +double_0 +double_0))
		(push (get :spins this) (doubles +double_0 +double_0 +double_0))
		(push (get :lights this) (if (> mass +double_0) (recip mass) +double_0))
		(push (get :inerts this) (doubles (inert hy hz) (inert hx hz) (inert hx hy)))
		(push (get :corners this) (reduce (lambda (out (x y z)) (push out (* hx (n2d x)) (* hy (n2d y)) (* hz (n2d z))))
			'((-1 -1 -1) (1 -1 -1) (-1 -1 1) (1 -1 1) (-1 1 -1) (1 1 -1) (-1 1 1) (1 1 1)) (doubles)))
		(push (get :reaches this) (vec-length half))
		(dec (length (get :places this))))

	(defmethod :hinge (a b at axis &optional low high)
		; (. jointed :hinge a b at axis [low high]) -> id
		;two parts held together at a place, turning about axis, a vec3 of
		;length 1, both in the world as the parts are now, and that its angle
		;0; from low to high if said
		(bind '(x y z) axis)
		(defq qa (quat-conj (. this :turn a)) qb (quat-conj (. this :turn b))
			ref (vec-norm (nums-cross axis (if (< (abs x) (const (n2d 0.7))) (doubles +double_1 +double_0 +double_0) (doubles +double_0 +double_1 +double_0)))))
		(push (get :joints this) (list a b (quat-vec3-rot qa (nums-sub at (. this :place a))) (quat-vec3-rot qb (nums-sub at (. this :place b)))
			(quat-vec3-rot qa axis) (quat-vec3-rot qb axis) (quat-vec3-rot qa ref) (quat-vec3-rot qb ref)
			(ifn low (neg +double_pi)) (ifn high +double_pi) :nil +double_0 +double_0 +double_0))
		(dec (length (get :joints this))))

	(defmethod :drive (joint aim &optional most stiff damp)
		; (. jointed :drive joint aim [most stiff damp]) -> jointed
		;the motor of a joint to bring it to an angle, turning no harder than
		;most; :nil to let go of it, and then damp is the drag of the joint,
		;none if not said. The rest is as it was, if not said
		(defq joint (elem-get (get :joints this) joint) new? (= (elem-get joint +joint_stiff) +double_0))
		(elem-set joint +joint_aim aim)
		(if most (elem-set joint +joint_most most))
		(if (or stiff new?) (elem-set joint +joint_stiff (ifn stiff +motor_stiff)))
		(if (or damp new? (not aim)) (elem-set joint +joint_damp (ifn damp (if aim +motor_damp +double_0))))
		this)

	(defmethod :angle (joint)
		; (. jointed :angle joint) -> angle
		(defq turns (get :turns this))
		(joint-angle (elem-get (get :joints this) joint)))

	(defmethod :open (joint)
		; (. jointed :open joint) -> double
		;how far apart its two places are, metres
		(defq joint (elem-get (get :joints this) joint)
			at (lambda (i arm) (nums-add (. this :place i) (quat-vec3-rot (. this :turn i) arm))))
		(vec-dist (at (first joint) (elem-get joint +joint_arm_a)) (at (second joint) (elem-get joint +joint_arm_b))))

	(defmethod :solids (solids)
		; (. jointed :solids solids) -> jointed
		;what the parts stand on, a list of +solid
		(def this :found :nil :solids (map (lambda ((at half turn))
				(defq reach (if turn (reduce! (lambda (out axis along) (nums-add-scaled out (nums-abs axis) along)) (list (quat-axes turn) half) (doubles +double_0 +double_0 +double_0)) half))
				(list at half turn (nums-sub at reach) (nums-add at reach))) solids))
		this)

	(defmethod :clear ()
		; (. jointed :clear) -> jointed
		;all its parts and joints gone, the solids kept
		(each (# (def this %0 (list))) '(:places :turns :vels :spins :inerts :corners :joints))
		(def this :lights (doubles) :reaches (doubles) :found :nil)
		this)

	(defmethod :place (part) (elem-get (get :places this) part))
	(defmethod :turn (part) (elem-get (get :turns this) part))
	(defmethod :vel (part) (elem-get (get :vels this) part))
	(defmethod :spin (part) (elem-get (get :spins this) part))

	(defmethod :kick (part push &optional at)
		; (. jointed :kick part push [at]) -> jointed
		;a part hit, by so many newton seconds, at a place in the world, its
		;middle if not said
		(raise :places :turns :vels :spins :lights :inerts)
		(elem-set vels part (nums-add-scaled (elem-get vels part) push (elem-get lights part)))
		(if at (elem-set spins part (nums-add (elem-get spins part) (part-ease part (nums-cross (nums-sub at (elem-get places part)) push)))))
		this)

	(defmethod :near ()
		; (. jointed :near) -> ((near ...) ...)
		;the solids each part may come to in a step. All of them are gone
		;through only as the parts have gone some way since the last time
		(raise :places :reaches :found :about :solids)
		(unless (and found (every (# (< (vec-dist %0 %1) +near_spare)) places about))
			;of those in the box all the parts are in
			(defq spare (const (+ +near_reach +near_spare)) wide (reduce (const max) reaches +double_0)
				low (nums-sub (reduce (const nums-min) places) (doubles wide wide wide)) top (nums-add (reduce (const nums-max) places) (doubles wide wide wide))
				middle (nums-scale (nums-add low top) +double_1/2) about_all (nums-add (nums-sub top middle) (doubles spare spare spare))
				lo (nums-sub middle about_all) hi (nums-add middle about_all)
				found (filter (lambda (solid) (some (# (solid-near? solid %0 (+ %1 (const (+ +near_reach +near_spare))))) places reaches))
					(filter (# (and (every (const <=) (elem-get %0 +near_low) hi) (every (const >=) (elem-get %0 +near_top) lo))) solids))
				about (cat places))
			(lower :found :about))
		(map (lambda (at reach) (filter (# (solid-near? %0 at (+ reach +near_reach))) found)) places reaches))

	(defmethod :step (dt)
		; (. jointed :step dt) -> jointed
		;all of it on by dt, seconds
		(raise :pull :grip :places :turns :vels :spins :lights :inerts :corners :reaches :joints)
		(defq many (length places) nears (. this :near) steps (max 1 (min +small_most (n2i (+ (* dt +small_steps) (const (n2d 0.99)))))) h (/ dt (n2d steps)) rate (recip h))
		(times steps (small-step))
		this)
)

;module
(export-symbols '())
(export-classes '(Jointed))
(env-pop)
