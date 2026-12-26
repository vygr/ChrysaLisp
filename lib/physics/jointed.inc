;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Jointed, things made of parts held together by hinges and ball joints, and
; motors to turn them: a robot, a crane, a trailer, a door. Where a Mover, ./move.inc,
; has bodies that go each its own way and bounce, here is a solver: a part
; is a box with a mass, that falls, and is held up by what it stands on.
;
;	(defq world (Jointed))
;	(. world :solids (list (list at half turn) ...))
;	(defq body (. world :part place half mass) leg (. world :part ...))
;	(defq hip (. world :hinge body leg at axis low high))
;	(. world :drive hip angle most)
;	(defq ankle (. world :ball leg foot at axis across lean))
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
; All of that is a kernel, ./jointed.shader, run on the CPU here, some eleven
; times as fast as the same in Lisp was. An index of it is one thing, so many
; made alike, each among the same solids and on its own, are one run of it,
; and on a GPU sixteen thousand robots are.
;
; The places and turns are the parts' own doubles for as long as a step, new
; ones after it. Parts do not meet each other, only the solids.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././class/struct.inc")
(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/quaternion.inc")
(import "././gpu/vp.inc")

;a joint: its two parts; where it is on each and the way of its axis, in
;each's own space, and a way across the axis, the two the one way as the
;angle is 0; the least and the most it turns; the angle its motor is to
;bring it to, :nil for none, how hard it may turn at most, newton metres, how
;stiff it is, newton metres a radian, and how much it is slowed; and is it a
;ball joint, its axis then the way that is straight, high how far it leans off
;that, and aim two angles, about the way across and about the way ahead
(enums +joint 0
	(enum a b arm_a arm_b axis_a axis_b ref_a ref_b low high aim most stiff damp ball))
;what a part stands on: its middle, half its sizes, and its turn, :nil if
;square to the world
(enums +solid 0
	(enum at half turn))

;module
(env-push)

;how many numbers of the kernel's a part is, as it is and as it is made, and
;where in the first are how far it has gone on, its turn, velocity and spin; how
;many a solid is; how much room a thing has for the solids near
;it and near each part, and a part for the ways out of them; and the most
;parts, joints and solids there may be
(defq +jointed_state_size 20 +jointed_state_on 3 +jointed_state_turn 6 +jointed_state_vel 10 +jointed_state_spin 13 +jointed_state_was 16 +jointed_ground_size 16 +jointed_about_size 65 +jointed_beside_size 9 +jointed_way_size 32
	+jointed_parts_most 32 +jointed_joints_most 32 +jointed_solids_most 8192)

;how many small steps a second, and how many a step at most; how well a part
;grips; and a motor's numbers if not said
(defq +small_steps (n2d 960) +small_most 64 +part_grip (n2d 0.9) +motor_stiff (n2d 400) +motor_damp (n2d 4) +earth_pull ''(0.0 -9.81 0.0))

(defun jointed-kernel ()
	; (jointed-kernel) -> (program native)
	;made for this CPU the first time it is met, and kept
	(memoize 'jointed (progn
		(defq program (shader-load "lib/physics/jointed.shader"))
		(list program (shader-vp-kernel program))) 11))

(defun part-ease (i v)
	; (part-ease i v) -> vec3
	;how much a part is turned by a twist v, its inertia turned as it is
	(defq q (elem-get turns i))
	(quat-vec3-rot q (nums-mul (quat-vec3-rot (quat-conj q) v) (elem-get inerts i))))

(defun joint-angle (joint)
	; (joint-angle joint) -> angle
	;how far its second part is turned from its first, or a ball joint leans
	(defq qa (elem-get turns (first joint)) qb (elem-get turns (second joint)) axis (quat-vec3-rot qa (elem-get joint +joint_axis_a))
		ra (quat-vec3-rot qa (elem-get joint +joint_ref_a)) rb (quat-vec3-rot qb (elem-get joint +joint_ref_b)))
	(if (elem-get joint +joint_ball)
		(defq along (quat-vec3-rot qb (elem-get joint +joint_axis_b)) angle (atan2 (vec-length (nums-cross axis along)) (nums-dot axis along)))
		(atan2 (nums-dot (nums-cross ra rb) axis) (nums-dot ra rb))))

(defun joint-aim (joint)
	; (joint-aim joint) -> doubles
	;what the kernel is told of a joint's motor, no strength for none
	(enum-bind +joint joint a b arm_a arm_b axis_a axis_b ref_a ref_b low high aim most stiff damp ball)
	(if aim (cat (if ball aim (doubles aim +double_0)) (doubles most stiff damp)) (doubles +double_0 +double_0 +double_0 +double_1 damp)))

(defun joint-add (world a b at axis ref low high ball)
	; (joint-add world a b at axis ref low high ball) -> id
	;two parts held together at a place, as they are now
	(defq joints (get :joints world) qa (quat-conj (. world :turn a)) qb (quat-conj (. world :turn b)))
	(def world :design :nil)
	(push joints (list a b (quat-vec3-rot qa (nums-sub at (. world :place a))) (quat-vec3-rot qb (nums-sub at (. world :place b)))
		(quat-vec3-rot qa axis) (quat-vec3-rot qb axis) (quat-vec3-rot qa ref) (quat-vec3-rot qb ref) low high :nil +double_0 +double_0 +double_0 ball))
	(dec (length joints)))

(defun floats-of (parts)
	; (floats-of (doubles ...)) -> floats
	(nums-convert (reduce (const cat) parts (doubles)) (floats)))

;module
(defclass Jointed (&optional pull) :nil
	; (Jointed [pull]) -> jointed
	;nothing yet; pull how fast what is let go falls faster, a vec3, the
	;earth's if not said
	(def this :pull (ifn pull (apply (const doubles) (map (const n2d) +earth_pull))) :grip +part_grip
		:places (list) :turns (list) :vels (list) :spins (list) :lights (doubles) :inerts (list) :halves (list)
		:joints (list) :solids (floats) :stands (list) :design :nil :near :nil :ways :nil)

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
		(push (get :halves this) (cat half))
		(def this :design :nil)
		(dec (length (get :places this))))

	(defmethod :hinge (a b at axis &optional low high)
		; (. jointed :hinge a b at axis [low high]) -> id
		;two parts held together at a place, turning about axis, a vec3 of
		;length 1, both in the world as the parts are now, and that its angle
		;0; from low to high if said
		(bind '(x y z) axis)
		(joint-add this a b at axis (vec-norm (nums-cross axis (if (< (abs x) (const (n2d 0.7))) (doubles +double_1 +double_0 +double_0) (doubles +double_0 +double_1 +double_0))))
			(ifn low (neg +double_pi)) (ifn high +double_pi) :nil))

	(defmethod :ball (a b at axis across &optional lean)
		; (. jointed :ball a b at axis across [lean]) -> id
		;two parts held together at a place, turning every way about it, an
		;ankle, a shoulder: axis is the way that is straight, across one square
		;to it, as they are now, and it leans off straight no further than
		;lean, all the way if not said. Its angle is how far it leans
		(joint-add this a b at axis across +double_0 (ifn lean +double_pi) :t))

	(defmethod :drive (joint aim &optional most stiff damp)
		; (. jointed :drive joint aim [most stiff damp]) -> jointed
		;the motor of a joint to bring it to an angle, turning no harder than
		;most; :nil to let go of it, and then damp is the drag of the joint,
		;none if not said. The rest is as it was, if not said. The aim of a
		;ball joint is two angles, a doubles: its second part leant about the
		;way across, and about the way ahead, that is across x axis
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
		(if (> (length solids) +jointed_solids_most) (throw "Jointed, too many solids !" (length solids)))
		(def this :stands (defq stands (list)) :solids (floats-of (map (lambda ((at half turn))
				(defq turn (ifn turn (quat-unity))
					reach (reduce! (lambda (out axis along) (nums-add-scaled out (nums-abs axis) along)) (list (quat-axes turn) half) (doubles +double_0 +double_0 +double_0)))
				(push stands (list (nums-sub at reach) (nums-add at reach) at half turn))
				(cat at half turn (nums-sub at reach) (nums-add at reach))) solids)))
		this)

	(defmethod :under (place most)
		; (. jointed :under place most) -> :nil | (far way)
		;how far straight under a place the first of the solids is, 0 if it
		;is in one, no further than most, and the way out of its face there
		(bind '(x y z) place)
		(defq best :nil least (- y most))
		(each (lambda (((x0 & z0) (x1 y1 z1) at half turn))
				(when (and (<= x0 x x1) (<= z0 z z1) (<= least y1))
					(defq axes (quat-axes turn) off (nums-sub place at) in (# (apply (const doubles) (map (lambda (axis) (nums-dot axis %0)) axes)))
						from (in off) way (in (const (doubles +double_0 +double_-1 +double_0))) far (ray-box from way (nums-scale half +double_-1) half most))
					(when (and far (or (not best) (< far (first best))))
						;the face it is on, or that it is the least way in by
						(defq hit (nums-add-scaled from way far) deep (nums-sub (nums-abs hit) half) face 0)
						(each! (# (if (> %0 (elem-get deep face)) (setq face (!)))) (list deep) 1)
						(setq best (list far (nums-scale (elem-get axes face) (if (< (elem-get hit face) +double_0) +double_-1 +double_1)))))))
			(get :stands this))
		best)

	(defmethod :clear ()
		; (. jointed :clear) -> jointed
		;all its parts and joints gone, the solids kept
		(each (# (def this %0 (list))) '(:places :turns :vels :spins :inerts :halves :joints))
		(def this :lights (doubles) :design :nil)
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

	(defmethod :design ()
		; (. jointed :design) -> floats
		;how it is made, as the kernel has it, its parts and then its joints,
		;made again only as one is added; and room for the kernel to work in
		(raise :design :lights :inerts :halves :joints)
		(unless design
			(defq many (length lights))
			(if (> many +jointed_parts_most) (throw "Jointed, too many parts !" many))
			(if (> (length joints) +jointed_joints_most) (throw "Jointed, too many joints !" (length joints)))
			(def this :near (str-alloc (* +int_size (+ +jointed_about_size (* many +jointed_beside_size)))) :ways (str-alloc (* +int_size many +jointed_way_size))
				:design (setq design (floats-of (cat (map (lambda (light inert half) (cat (doubles light) inert half)) lights inerts halves)
					(map (lambda (joint)
						(cat (reduce! (const cat) (list joint) (doubles (n2d (first joint)) (n2d (second joint))) +joint_arm_a +joint_low)
							(doubles (elem-get joint +joint_low) (elem-get joint +joint_high) (if (elem-get joint +joint_ball) +double_1 +double_0)))) joints))))))
		design)

	(defmethod :step (dt)
		; (. jointed :step dt) -> jointed
		;all of it on by dt, seconds
		(raise :pull :grip :places :turns :vels :spins :lights :joints :solids)
		(defq many (length places) design (. this :design))
		(when (> many 0)
			(bind '(program native) (jointed-kernel))
			;places are from the first part's, as near as a single is, so they are
			;small and exact
			(defq steps (max 1 (min +small_most (n2i (+ (* dt +small_steps) (const (n2d 0.99)))))) middles (floats-of (list (first places))) middle (nums-convert middles (doubles))
				none (const (doubles +double_0 +double_0 +double_0))
				state (floats-of (map (lambda (place turn vel spin) (cat (nums-sub place middle) none turn vel spin turn)) places turns vels spins)))
			(shader-vp-run program native (shader-vp-frame program native
					(list (list 'parts many) (list 'joints (length joints)) (list 'solid_count (/ (length solids) +jointed_ground_size)) (list 'steps steps)
						(list 'h (/ dt (n2d steps))) (list 'grip grip) (list 'pull pull)))
				0 1 (list state middles (get :near this) (get :ways this) design (floats-of (map (const joint-aim) joints)) solids))
			(defq now (nums-convert state (doubles)) middle (nums-convert middles (doubles)))
			;one that is never moved is where it was put, to the bit
			(each (lambda (light)
				(when (> light +double_0)
					(defq i (!) at (* i +jointed_state_size) some-of (# (slice now (+ at %0) (+ at %1))))
					(elem-set places i (nums-add middle (nums-add (some-of 0 +jointed_state_on) (some-of +jointed_state_on +jointed_state_turn))))
					(elem-set turns i (some-of +jointed_state_turn +jointed_state_vel))
					(elem-set vels i (some-of +jointed_state_vel +jointed_state_spin))
					(elem-set spins i (some-of +jointed_state_spin +jointed_state_was)))) lights))
		this)
)

;module
(export-symbols '())
(export-classes '(Jointed))
(env-pop)
