;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The droid, how one of the crew, ./crew.inc, is drawn: its meshes are
; ./looks.inc's, a bearing at each joint and a piston at each knee.
;
; It is bones, a Rig of lib/rig/bones.inc, as a mech of Armour is: those of its
; parts held where the physics has them, (droid-pose), and what moves of itself,
; its head, its beacon and its pistons, joined on to those. Each bone is an instance of its
; mesh, (droid-instances), so all the robots there are, are a draw a mesh.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/quaternion.inc")
(import "lib/rig/bones.inc")
(import "lib/mesh/track.inc")
(import "./arms.inc")

;its bones by their names, numbers: the body, the head, the beacon on its back,
;what its gun turns on and the gun, and those of each leg in turn, as many as +leg_size
(enums +bone 0
	(enum body head beacon house gun leg))
;the lights of one, (droid-lights): that in its head, and its beacon
(enums +shine 0
	(enum head beacon))
(enums +leg 0
	(enum upper lower barrel rod foot))

;module
(env-push)

;which mesh each bone of one is seen as, of as many legs as there may be
(defq +droid_shapes `',(cat (list +droid_body +droid_head +droid_beacon +droid_house +droid_gun) (apply (const cat) (map! (lambda () (list +droid_upper +droid_lower +droid_barrel +droid_rod +droid_foot)) '() 0 +legs_most)))
	;where the light in a head is, by its neck, and in a beacon, by its foot; and
	;how far down that looks, of how far ahead
	+head_shine (doubles +double_0 +double_0 +double_1/5) +beacon_shine (doubles +double_0 (n2d 0.036) (n2d 0.024)) +beacon_down (doubles +double_0 (n2d -0.45) +double_0))

(defun foot-drop (kind)
	; (foot-drop kind) -> doubles
	;from the middle of a foot to the ball in it, or to its axle
	(defq frame (elem-get +crew_frames kind))
	(doubles +double_0 (- (n2d (first (elem-get frame +frame_lengths))) (n2d (last (elem-get frame +frame_highs)))) +double_0))

(defun track-side (rig world robot side)
	; (track-side rig world robot side) -> doubles
	;each link of the track of one side, as an instance is: round its wheels as
	;they are now, gone on as far as they have rolled
	(bind '(many out) (elem-get (elem-get +crew_looks (get :kind rig)) +look_track))
	(defq body (first robot) at (. world :place body) turn (. world :turn body) back (quat-conj turn)
		wheels (map (# (quat-vec3-rot back (nums-sub (. world :place %0) at))) (filter (lambda (&ignore) (= (% (!) 2) side)) (elem-get robot +robot_feet)))
		x (/ (nums-sum (apply (const doubles) (map (const first) wheels))) (n2d (length wheels))) insts (doubles))
	(each (lambda ((z y az ay))
			(defq place (nums-add at (quat-vec3-rot turn (doubles x y z))) way (quat-mul turn (quat-axis-angle +rig_right (atan2 (neg ay) az))))
			(push insts (first place) (second place) (third place) +double_1 (second way) (third way) (last way) (first way)))
		(track-links (track-path (map (# (slice (reverse %0) 0 2)) wheels) (n2d out)) many (elem-get (get :rolled rig) side)))
	insts)
;module

(defun droid-rig (kind)
	; (droid-rig kind) -> rig
	;the bones of one of the crew
	(bind '(& neck piston_top piston_foot & beacon &ignore) (map (const doubles-of) (elem-get +crew_looks kind)))
	(defq none (doubles +double_0 +double_0 +double_0) arm (elem-get +crew_arms kind))
	;and how far the track of each side has gone, if it has them
	(def (defq rig (Rig (bones-make (cat (list (list +bone_body :nil none) (list +bone_head +bone_body neck) (list +bone_beacon +bone_body beacon)
				(list +bone_house +bone_body (doubles-of (second arm))) (list +bone_gun +bone_house (doubles +double_0 (elem-get (elem-get +weapons (first arm)) +gun_high) +double_0)))
			(apply (const cat) (map! (lambda ()
				(defq leg (+ +bone_leg (* (!) +leg_size)) upper (+ leg +leg_upper) lower (+ leg +leg_lower))
				(list (list upper +bone_body none) (list lower upper none)
					(list (+ leg +leg_barrel) upper piston_top) (list (+ leg +leg_rod) lower piston_foot) (list (+ leg +leg_foot) lower none))) '() 0 (crew-legs kind))))))) :foot_drop (foot-drop kind) :kind kind :rolled (doubles +double_0 +double_0) :links (doubles))
	rig)

(defun droid-roll (rig world robot dt)
	; (droid-roll rig world robot dt) -> rig
	;its tracks on by dt seconds, each as its wheels turn on its body
	(when (nempty? (elem-get (elem-get +crew_looks (get :kind rig)) +look_track))
		(defq body (first robot) across (first (quat-axes (. world :turn body))) own (nums-dot (. world :spin body) across) gone (get :rolled rig)
			;how far a wheel goes for a radian, all it stands off the ground by
			round (n2d (first (elem-get (elem-get +crew_frames (get :kind rig)) +frame_lengths))))
		(each (lambda (wheel) (defq side (% (!) 2))
				(elem-set gone side (+ (elem-get gone side) (/ (* dt (- (nums-dot (. world :spin wheel) across) own) round) (n2d (/ (length (elem-get robot +robot_feet)) 2))))))
			(elem-get robot +robot_feet)))
	rig)

(defun droid-pose (rig world robot look nod spin &optional battery)
	; (droid-pose rig world robot look nod spin [battery]) -> rig
	;its bones as the parts of a robot, (robot-make), are in its world, its
	;head turned by look, more for left, and down by nod, its
	;beacon round by spin, its gun as its battery is, its pistons each from the one part of a leg to the other
	(defq held (# (list (. world :place %0) (. world :turn %0))) body (held (first robot)) drop (get :foot_drop rig))
	(. rig :turn +bone_head (quat-mul (quat-axis-angle +rig_up look) (quat-axis-angle +rig_right nod)))
	(. rig :turn +bone_beacon (quat-axis-angle +rig_up spin))
	(when battery
		(bind '(house gun) (battery-turns battery))
		(.-> rig (:turn +bone_house house) (:turn +bone_gun gun)))
	(. rig :pose (first body) (second body) (cat (list body :nil :nil :nil :nil)
		(apply (const cat) (map (lambda (upper lower foot)
				;a cup is about the ball in it
				(bind '(at turn) (held foot))
				(list (held upper) (held lower) :nil :nil (list (nums-add at (quat-vec3-rot turn drop)) turn)))
			(elem-get robot +robot_uppers) (elem-get robot +robot_lowers) (elem-get robot +robot_feet)))))
	(times (length (elem-get robot +robot_feet))
		(defq leg (+ +bone_leg (* (!) +leg_size)) barrel (+ leg +leg_barrel) rod (+ leg +leg_rod)
			way (vec-norm (nums-sub (. rig :place rod) (. rig :place barrel))) side (. rig :way (+ leg +leg_upper))
			across (vec-norm (vec-cross-3d side way)) up (vec-cross-3d way across))
		(. rig :put barrel (quat-axes-turn across up way))
		(. rig :put rod (quat-axes-turn across (nums-scale up +double_-1) (nums-scale way +double_-1))))
	(if (nempty? (elem-get (elem-get +crew_looks (get :kind rig)) +look_track))
		(def rig :links (cat (track-side rig world robot 0) (track-side rig world robot 1))))
	rig)

(defun droid-lights (rig)
	; (droid-lights rig) -> ((at way) ...)
	;where each of its lights is, in the order of +shine, and the way it shines
	(list (list (. rig :place +bone_head +head_shine) (nums-scale (. rig :way +bone_head) +double_-1))
		(list (. rig :place +bone_beacon +beacon_shine) (vec-norm (nums-sub +beacon_down (. rig :way +bone_beacon))))))

(defun droid-instances (rigs)
	; (droid-instances rigs) -> ((shape floats) ...)
	;every bone still on of all of them, by its mesh, a +droid, and the links of
	;their tracks:
	;where it is, how long it is made along its z, and its turn, as
	;droid_vertex.shader has them
	(defq all (list))
	(times +droid_size (push all (doubles)))
	(each (lambda (rig)
			(. rig :each (lambda (bone at turn)
				(defq shape (elem-get +droid_shapes bone) out (elem-get all shape))
				(push out (first at) (second at) (third at)
					;a rod is as long as is left over the barrel
					(if (= shape +droid_rod) (max +piston_least (- (vec-dist at (. rig :place (dec bone))) +piston_long)) +double_1)
					;x y z w, as a shader has it, lib/gpu/shaders/quat.shader
					(second turn) (third turn) (last turn) (first turn))))
			(elem-set all +droid_link (cat (last all) (get :links rig))))
		rigs)
	(filter (# (nempty? (second %0))) (map (# (list (!) (nums-convert %0 (floats)))) all)))

;module
(export-symbols '(droid-rig droid-roll droid-pose droid-lights droid-instances))
(env-pop)
