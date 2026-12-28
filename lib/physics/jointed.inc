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
; lighter the more, then what has gone into another thing is moved out of it,
; and how fast a part goes is how far it was moved in all. So a joint can not wind
; itself up and burst, however it is pulled: at worst it is a little open.
; After Muller and others, "Detailed Rigid Body Simulation with Extended
; Position Based Dynamics", 2020.
;
; All of that is a kernel, ./jointed.shader, run on the CPU here, some eleven
; times as fast as the same in Lisp was. An index of it is one thing, so many
; made alike, each on its own among solids of its own or the same ones, are
; one run of it, and on a GPU thousands of robots are. What is in each of its
; buffers, and where, is ./jointed_rows.inc.
;
; The places and turns are the parts' own doubles for as long as a step, new
; ones after it.
;
; A part meets the world by its shapes, (:shapes), boxes, each with a grip of
; its own. Looked for from the whole down, so what is not near costs nothing:
; the solids near the thing, those near each part, those near each shape, and
; the pairs of its own parts that no joint holds together. Two boxes meet by
; the way they are least in each other, a face of either, cut to the sides of
; the other, or an edge of each. Where they meet is kept from step to step,
; with the place each took its grip, so what stands is held there and does not
; creep, till it is pushed harder than it grips. The things of one world are
; one thing to it, so two robots in one meet too.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././class/struct.inc")
(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/quaternion.inc")
(import "././gpu/vp.inc")
(import "./jointed_rows.inc")

;a joint: its two parts; where it is on each and the way of its axis, in
;each's own space, and a way across the axis, the two the one way as the
;angle is 0; the least and the most it turns; the angle its motor is to
;bring it to, :nil for none, how hard it may turn at most, newton metres, how
;stiff it is, newton metres a radian, and how much it is slowed; and is it a
;ball joint, its axis then the way that is straight, high how far it leans off
;that, low how far it twists about it either way, and aim two angles, about the
;way across and about the way ahead, and a third, its twist, if it has one
(enums +joint 0
	(enum a b arm_a arm_b axis_a axis_b ref_a ref_b low high aim most stiff damp ball))
;what a part stands on: its middle, half its sizes, and its turn, :nil if
;square to the world
(enums +solid 0
	(enum at half turn))

;module
(env-push)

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
	(if aim (cat (slice (cat (if ball aim (doubles aim)) (const (doubles +double_0 +double_0))) 0 +aim_row_most) (doubles most stiff damp))
		(doubles +double_0 +double_0 +double_0 +double_0 +double_1 damp)))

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

(defun solid-stand (solid)
	; (solid-stand solid) -> (low high at half turn)
	;a solid, and the box square to the world that it is in
	(bind '(at half turn) solid)
	(defq turn (ifn turn (quat-unity))
		reach (reduce! (lambda (out axis along) (nums-add-scaled out (nums-abs axis) along)) (list (quat-axes turn) half) (doubles +double_0 +double_0 +double_0)))
	(list (nums-sub at reach) (nums-add at reach) at half turn))

(defun stands-floats (stands)
	; (stands-floats (stand ...)) -> floats
	;as the kernel has them
	(floats-of (map (lambda ((low high at half turn)) (cat at half turn low high)) stands)))

;module
(defclass Jointed (&optional pull) :nil
	; (Jointed [pull]) -> jointed
	;nothing yet; pull how fast what is let go falls faster, a vec3, the
	;earth's if not said
	(def this :pull (ifn pull (apply (const doubles) (map (const n2d) +earth_pull))) :grip +part_grip
		:places (list) :turns (list) :vels (list) :spins (list) :lights (doubles) :inerts (list) :stands_on (doubles) :shapes (list) :presses (doubles)
		:joints (list) :solids (floats) :stands (list) :design :nil :near :nil :meets :nil)

	(defmethod :part (place half mass &optional turn)
		; (. jointed :part place half mass [turn]) -> id
		;a box, half its sizes, of so many kilograms, 0 one that nothing
		;moves: it stands, or goes as (:send) says, and what it meets gives way
		(bind '(hx hy hz) half)
		(defq third_of (/ mass +double_3) inert (# (if (> mass +double_0) (recip (* third_of (+ (* %0 %0) (* %1 %1)))) +double_0)))
		(push (get :places this) (cat place))
		(push (get :turns this) (if turn (cat turn) (quat-unity)))
		(push (get :vels this) (doubles +double_0 +double_0 +double_0))
		(push (get :spins this) (doubles +double_0 +double_0 +double_0))
		(push (get :lights this) (if (> mass +double_0) (recip mass) +double_0))
		(push (get :stands_on this) (if (> mass +double_0) +double_1 +double_0))
		(push (get :inerts this) (doubles (inert hy hz) (inert hx hz) (inert hx hy)))
		(push (get :shapes this) (list (list (doubles +double_0 +double_0 +double_0) (cat half) :nil :nil)))
		(push (get :presses this) +double_0)
		(def this :design :nil)
		(dec (length (get :places this))))

	(defmethod :away (part mass)
		; (. jointed :away part mass) -> jointed
		;a part that is of another world, where a thing of so many kilograms
		;has it, all of that behind it: it goes on as (:send) says, falls for
		;nothing and stands on nothing, but what meets it is met as by the
		;whole thing, and gives way as that would. 0 for one that gives none
		(def this :design :nil)
		(elem-set (get :lights this) part (if (> mass +double_0) (recip mass) +double_0))
		(elem-set (get :inerts this) part (doubles +double_0 +double_0 +double_0))
		(elem-set (get :stands_on this) part +double_0)
		this)

	(defmethod :shapes (part shapes)
		; (. jointed :shapes part ((at half [turn grip]) ...)) -> jointed
		;what a part meets the world by, boxes, each its middle and turn in
		;the part's own space, half its sizes and how well it grips, the
		;world's grip if not said: the one box it was made as, till this
		(def this :design :nil)
		(elem-set (get :shapes this) part shapes)
		this)

	(defmethod :hinge (a b at axis &optional low high)
		; (. jointed :hinge a b at axis [low high]) -> id
		;two parts held together at a place, turning about axis, a vec3 of
		;length 1, both in the world as the parts are now, and that its angle
		;0; from low to high if said
		(bind '(x y z) axis)
		(joint-add this a b at axis (vec-norm (nums-cross axis (if (< (abs x) (const (n2d 0.7))) (doubles +double_1 +double_0 +double_0) (doubles +double_0 +double_1 +double_0))))
			(ifn low (neg +double_pi)) (ifn high +double_pi) :nil))

	(defmethod :ball (a b at axis across &optional lean twist)
		; (. jointed :ball a b at axis across [lean twist]) -> id
		;two parts held together at a place, turning every way about it, an
		;ankle, a shoulder: axis is the way that is straight, across one square
		;to it, as they are now, and it leans off straight no further than
		;lean, all the way if not said. It twists about its own length as it
		;will, round and round, unless twist says how far either way: a foot that
		;is longer than it is wide is to have one. Its angle is how far it leans
		(joint-add this a b at axis across (ifn twist +double_pi) (ifn lean +double_pi) :t))

	(defmethod :drive (joint aim &optional most stiff damp)
		; (. jointed :drive joint aim [most stiff damp]) -> jointed
		;the motor of a joint to bring it to an angle, turning no harder than
		;most; :nil to let go of it, and then damp is the drag of the joint,
		;none if not said. The rest is as it was, if not said. The aim of a
		;ball joint is two angles, a doubles: its second part leant about the
		;way across, and about the way ahead, that is across x axis; and a third
		;if it is one that does not twist all the way, how far, 0 if not said
		(defq joint (elem-get (get :joints this) joint) new? (= (elem-get joint +joint_stiff) +double_0))
		(elem-set joint +joint_aim aim)
		(if most (elem-set joint +joint_most most))
		(if (or stiff new?) (elem-set joint +joint_stiff (ifn stiff +motor_stiff)))
		(if (or damp new? (not aim)) (elem-set joint +joint_damp (ifn damp (if aim +motor_damp +double_0))))
		this)

	(defmethod :roll (joint speed most)
		; (. jointed :roll joint speed most) -> jointed
		;the motor of a wheel, a hinge with no ends: to turn so fast, radians
		;a second, turning no harder than most
		(defq joint (elem-get (get :joints this) joint))
		(elem-set joint +joint_aim speed)
		(elem-set joint +joint_most most)
		(elem-set joint +joint_stiff +double_0)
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
		(def this :stands (defq stands (map (const solid-stand) solids)) :solids (stands-floats stands))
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
		(each (# (def this %0 (list))) '(:places :turns :vels :spins :inerts :shapes :joints))
		(def this :lights (doubles) :stands_on (doubles) :presses (doubles) :design :nil)
		this)

	(defmethod :place (part) (elem-get (get :places this) part))
	(defmethod :turn (part) (elem-get (get :turns this) part))
	(defmethod :vel (part) (elem-get (get :vels this) part))
	(defmethod :spin (part) (elem-get (get :spins this) part))
	(defmethod :press (part)
		; (. jointed :press part) -> double
		;how hard it was pressed on in the last step, newtons, by all it met
		(elem-get (get :presses this) part))

	(defmethod :send (part place turn vel spin)
		; (. jointed :send part place turn vel spin) -> jointed
		;a part put at a place, turned, going so fast and spinning so: one of
		;0 kilograms goes on so whatever it meets, a lift, a hammer
		(elem-set (get :places this) part (cat place))
		(elem-set (get :turns this) part (cat turn))
		(elem-set (get :vels this) part (cat vel))
		(elem-set (get :spins this) part (cat spin))
		this)

	(defmethod :kick (part push &optional at)
		; (. jointed :kick part push [at]) -> jointed
		;a part hit, by so many newton seconds, at a place in the world, its
		;middle if not said
		(raise :places :turns :vels :spins :lights :inerts)
		(elem-set vels part (nums-add-scaled (elem-get vels part) push (elem-get lights part)))
		(if at (elem-set spins part (nums-add (elem-get spins part) (part-ease part (nums-cross (nums-sub at (elem-get places part)) push)))))
		this)

	(defmethod :forget ()
		; (. jointed :forget) -> jointed
		;what it was near and what it met are as nothing, so it takes its grips anew
		(def this :near (cat (apply (const cat) (map! (# (char 0 +int_size)) '() 0 +near_row_keys)) (str-alloc (* +int_size (- (+ +near_row_size (* (length (get :lights this)) +beside_row_size)) +near_row_keys))))
			:meets (cat (str-alloc (* +int_size +meets_row_motor)) (apply (const cat) (map! (# (char 0 +int_size)) '() 0 +jointed_joints_most))))
		this)

	(defmethod :design ()
		; (. jointed :design) -> floats
		;how it is made, as the kernel has it, its parts, its joints, the shapes
		;of its parts and the pairs of parts that may meet, all but those a
		;joint holds together, two that stand on nothing, or one of no shape; made again only as one is added, and what it
		;meets then is as nothing
		(raise :design :lights :inerts :stands_on :shapes :joints :grip)
		(unless design
			(defq many (length lights) none (doubles +double_0 +double_0 +double_0) flat (list) firsts (list) pairs (list)
				;each two that a joint holds, both ways round, as the one number
				held (reduce (lambda (held (a b &ignore)) (. (. held :insert (+ (* a many) b)) :insert (+ (* b many) a))) joints (Fset 101)))
			(if (> many +jointed_parts_most) (throw "Jointed, too many parts !" many))
			(if (> (length joints) +jointed_joints_most) (throw "Jointed, too many joints !" (length joints)))
			(each (lambda (own)
					(defq part (!))
					(push firsts (length flat))
					(each (lambda ((at half &optional turn own_grip))
						(push flat (cat (doubles (n2d part)) at (ifn turn (quat-unity)) half (doubles (ifn own_grip grip) (vec-length half))))) own))
				shapes)
			(if (> (length flat) +jointed_shapes_most) (throw "Jointed, too many shapes !" (length flat)))
			;one of no shape meets nothing
			(defq solid (filter (lambda (part) (nempty? (elem-get shapes part))) (map! (const !) '() 0 many)))
			(each (lambda (a)
				(defq stands (elem-get stands_on a))
				(each! (lambda (b)
					(and (> (+ stands (elem-get stands_on b)) +double_0) (not (. held :find (+ (* a many) b)))
						(push pairs (doubles (n2d a) (n2d b))))) (list solid) (inc (!)))) solid)
			;any past those would go through each other, and nothing say so
			(if (> (length pairs) +jointed_pairs_most) (throw "Jointed, too many pairs of parts !" (length pairs)))
			(. this :forget)
			(def this :design (setq design (floats-of (cat (list (doubles (n2d many) (n2d (length joints)) (n2d (length flat)) (n2d (length pairs)))) (map (lambda (light inert stands own from)
						(cat (doubles light) inert (doubles stands (n2d from) (n2d (length own))
							(reduce (lambda (far (at half &ignore)) (max far (+ (vec-length at) (vec-length half)))) own +double_0)))) lights inerts stands_on shapes firsts)
					(map (lambda (joint)
						(cat (reduce! (const cat) (list joint) (doubles (n2d (first joint)) (n2d (second joint))) +joint_arm_a +joint_low)
							(doubles (elem-get joint +joint_low) (elem-get joint +joint_high) (if (elem-get joint +joint_ball) +double_1 +double_0)))) joints)
					flat pairs)))))
		design)

	(defmethod :state ()
		; (. jointed :state) -> (state middles)
		;how its parts are, as the kernel has it, floats: places are from the
		;first part's, as near as a single is, so they are small and exact
		(raise :places :turns :vels :spins :presses)
		(defq middles (floats-of (list (first places))) middle (nums-convert middles (doubles)) none (const (doubles +double_0 +double_0 +double_0)))
		(list (floats-of (map (lambda (place turn vel spin press) (cat (nums-sub place middle) none turn vel spin turn (doubles press))) places turns vels spins
				presses)) middles))

	(defmethod :step (dt)
		; (. jointed :step dt) -> jointed
		;all of it on by dt, seconds
		(if (nempty? (get :places this)) (. this :took (. this :run (. this :state) dt)))
		this)

	(defmethod :run (state_of dt)
		; (. jointed :run state_of dt) -> state_of
		;a state, (:state), on by dt, as this is made and driven, and nothing of this
		;but what it is near and meets is changed: a step is (:state), this, and (:took),
		;and this may be done by another made alike, on another node
		(raise :pull :joints :solids)
		(defq many (length (get :lights this)) design (. this :design))
		(bind '(program native) (jointed-kernel))
		(defq steps (max 1 (min +small_most (n2i (+ (* dt +small_steps) (const (n2d 0.99)))))))
		(bind '(state middles) state_of)
		(shader-vp-run program native (shader-vp-frame program native
				(list (list 'parts many) (list 'joints (length joints)) (list 'steps steps)
					(list 'h (/ dt (n2d steps))) (list 'pull pull)))
			0 1 (list state middles (get :near this) (get :meets this) design (floats-of (map (const joint-aim) joints)) solids
				(cat (char 0 +int_size) (char (/ (length solids) +solid_row_size) +int_size) (char 0 +int_size))))
		state_of)

	(defmethod :took (state_of)
		; (. jointed :took state_of) -> jointed
		;its parts are as a state that was run, (:run)
		(raise :places :turns :vels :spins :lights :presses)
		(bind '(state middles) state_of)
		(defq now (nums-convert state (doubles)) middle (nums-convert middles (doubles)) still (const (doubles +double_0 +double_0 +double_0)))
		;one that is never moved is where it was put, to the bit
		(each (lambda (light vel spin)
			(elem-set presses (!) (elem-get now (+ (* (!) +state_row_size) +state_row_press)))
			(when (or (> light +double_0) (nql vel still) (nql spin still))
				(defq i (!) at (* i +state_row_size) some-of (# (slice now (+ at %0) (+ at %1))))
				(elem-set places i (nums-add middle (nums-add (some-of +state_row_at +state_row_on) (some-of +state_row_on +state_row_turn))))
				(elem-set turns i (some-of +state_row_turn +state_row_vel))
				(elem-set vels i (some-of +state_row_vel +state_row_spin))
				(elem-set spins i (some-of +state_row_spin +state_row_was)))) lights vels spins)
		this)
)

;module
(export-symbols '(solid-stand stands-floats))
(export-classes '(Jointed))
(env-pop)
