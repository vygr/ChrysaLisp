;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the plain robot: a body with a head and an eye, and four legs of two parts
; each and a foot, a motor at every hip and knee, and a ball joint at every ankle. Its parts are lib/physics/jointed.inc's,
; and what is drawn of it is ./droid.inc's.
;
; What it does with them is its mind's, ./mind.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/jointed.inc")
(import "./rows.inc")

;a robot: its body, its legs' upper and lower parts and its feet, and its hips,
;knees and ankles, each four, left and right at the back, then at the front
(enums +plain 0
	(enum body uppers lowers feet hips knees ankles))

;module
(env-push)

(defun shapes-of (grip boxes)
	; (shapes-of grip ((at half) ...)) -> ((at half turn grip) ...)
	;what a part meets the world by, as (. jointed :shapes) has it, all of
	;the one stuff
	(map (lambda ((at half)) (list (apply (const doubles) (map (const n2d) at)) (apply (const doubles) (map (const n2d) half)) :nil (n2d grip))) boxes))

;the shapes of each part, about its middle, steel that slides and rubber that
;grips: of the body its hull, the frame under it, the drum on its back, its
;head, its jaw and the bearings of its hips, before and behind; of a leg its
;upper part, its lower and its sole. Its aerial bends, and meets nothing
(defq +body_shapes `',(shapes-of 0.3 '(((0.0 -0.005 -0.01) (0.17 0.1 0.41)) ((0.0 -0.115 -0.01) (0.11 0.02 0.35)) ((0.0 0.155 -0.24) (0.15 0.08 0.08))
		((0.0 0.085 0.58) (0.12 0.12 0.13)) ((0.0 -0.05 0.59) (0.08 0.035 0.12))
		((0.0 -0.04 0.3) (0.195 0.05 0.07)) ((0.0 -0.04 -0.3) (0.195 0.05 0.07))))
	+upper_shapes `',(shapes-of 0.3 '(((0.0 0.0 -0.01) (0.048 0.17 0.065))))
	+lower_shapes `',(shapes-of 0.3 '(((0.0 0.0 0.0) (0.034 0.115 0.05))))
	+foot_shapes `',(shapes-of 0.7 '(((0.0 0.0 0.0) (0.048 0.02 0.048)))))

(defq +plain_legs ''((-0.26 -0.32) (0.26 -0.32) (-0.26 0.32) (0.26 0.32))
	;how high the body, an ankle, a knee and a hip are as it stands straight
	+body_up (n2d +robot_up) +ankle_up (n2d 0.055) +knee_up (+ +ankle_up (n2d +robot_lower)) +hip_up (+ +knee_up (n2d +robot_upper))
	;the middle of a foot, how high
	+foot_mid (n2d 0.02)
	;how many kilograms the parts are
	+body_mass (n2d 12) +upper_mass (n2d 1.2) +lower_mass (n2d 0.6) +foot_mass (n2d 0.35)
	;how a limp ankle drags
	+ankle_damp (n2d 0.3)
	;how far a leg goes, and an ankle leans, radians
	+hip_far (n2d 1.6) +knee_far (n2d 2.4) +ankle_far (n2d 1.3))

(defun plain-make (world at turn)
	; (plain-make world at turn) -> plain
	;one in a Jointed, its feet at a place, turned, its legs straight
	(defq put (lambda (x y z) (nums-add at (quat-vec3-rot turn (doubles x y z)))) across (quat-vec3-rot turn (doubles +double_1 +double_0 +double_0)) up (quat-vec3-rot turn (doubles +double_0 +double_1 +double_0))
		half (lambda (x y z) (doubles (n2d x) (n2d y) (n2d z)))
		body (. world :part (put +double_0 +body_up +double_0) (half 0.2 0.125 0.42) +body_mass turn)
		uppers (nums) lowers (nums) feet (nums) hips (nums) knees (nums) ankles (nums))
	(. world :shapes body +body_shapes)
	(each (lambda ((x z))
			(defq x (n2d x) z (n2d z) upper (. world :part (put x (const (n2d 0.46)) z) (half 0.055 0.15 0.08) +upper_mass turn)
				lower (. world :part (put x (const (n2d 0.16)) z) (half 0.04 0.09 0.05) +lower_mass turn)
				foot (. world :part (put x +foot_mid z) (half 0.045 0.02 0.045) +foot_mass turn)
				ankle (. world :ball lower foot (put x +ankle_up z) up across +ankle_far))
			(. world :shapes upper +upper_shapes)
			(. world :shapes lower +lower_shapes)
			(. world :shapes foot +foot_shapes)
			(push uppers upper)
			(push lowers lower)
			(push feet foot)
			(push ankles ankle)
			(push hips (. world :hinge body upper (put x +hip_up z) across (neg +hip_far) +hip_far))
			(push knees (. world :hinge upper lower (put x +knee_up z) across +double_0 +knee_far)))
		+plain_legs)
	(list body uppers lowers feet hips knees ankles))

(defun plain-limp (world robot)
	; (plain-limp world robot)
	;all its motors let go of
	(each (# (. world :drive %0 :nil :nil :nil (const (n2d 0.3)))) (cat (elem-get robot +plain_hips) (elem-get robot +plain_knees)))
	(each (# (. world :drive %0 :nil :nil :nil +ankle_damp)) (elem-get robot +plain_ankles)))

;module
(export-symbols '(+plain_legs +ankle_up +foot_mid plain-make plain-limp))
(env-pop)
