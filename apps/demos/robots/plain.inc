;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the plain robot: a body with a head and an eye, and four legs of two parts
; each and a foot, a motor at every hip and knee, and a ball joint at every ankle. Its parts are lib/physics/jointed.inc's,
; and what is drawn of it is ./droid.inc's.
;
; It knows nothing yet. It is told where to put its feet, by a rhythm, two
; legs across from each other at a time, till a network does,
; docs/ai_digest/robots_design.md.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/jointed.inc")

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
	;how high the body, a hip, a knee and an ankle are as it stands straight,
	;and how long the two parts of a leg are from those
	+body_up (n2d 0.635) +hip_up (n2d 0.59) +knee_up (n2d 0.31) +ankle_up (n2d 0.055) +upper_long (n2d 0.28) +lower_long (n2d 0.255)
	;the middle of a foot, how high
	+foot_mid (n2d 0.02)
	;how many kilograms the parts are
	+body_mass (n2d 12) +upper_mass (n2d 1.2) +lower_mass (n2d 0.6) +foot_mass (n2d 0.35)
	;the motors: how hard, newton metres, how stiff, and how slowed
	+leg_most (n2d 70) +leg_stiff (n2d 500) +leg_damp (n2d 8)
	;and those of an ankle, soft, so its foot lies as the ground does
	+ankle_most (n2d 8) +ankle_stiff (n2d 20) +ankle_damp (n2d 0.3)
	;how far a leg goes, and an ankle leans, radians
	+hip_far (n2d 1.6) +knee_far (n2d 2.4) +ankle_far (n2d 1.3)
	;how high a hip is over its ankle as it stands, how far the foot is lifted,
	;how far it goes to each side of the hip at a full stride, and how many
	;strides a second
	+stand_high (n2d 0.435) +step_high (n2d 0.12) +step_far (n2d 0.1) +strides (n2d 3.5))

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

(defun plain-foot (world robot leg ahead up firm)
	; (plain-foot world robot leg ahead up firm)
	;a leg bent to have its foot so far ahead of its hip and up from where it
	;stands, its knee behind it, its sole as level as its body, by motors as
	;firm as that of all they can
	(defq down (- +stand_high up) far (min (* (const (n2d 0.99)) (+ +upper_long +lower_long)) (sqrt (+ (* ahead ahead) (* down down))))
		knee (acos (max +double_-1 (min +double_1 (/ (- (* far far) (const (+ (* +upper_long +upper_long) (* +lower_long +lower_long)))) (const (* +double_2 +upper_long +lower_long))))))
		hip (- (atan2 (neg ahead) down) (atan2 (* +lower_long (sin knee)) (+ +upper_long (* +lower_long (cos knee))))))
	(. world :drive (elem-get (elem-get robot +plain_hips) leg) hip (* firm +leg_most) +leg_stiff +leg_damp)
	(. world :drive (elem-get (elem-get robot +plain_knees) leg) knee (* firm +leg_most) +leg_stiff +leg_damp)
	(. world :drive (elem-get (elem-get robot +plain_ankles) leg) (doubles (neg (+ hip knee)) +double_0) (* firm +ankle_most) +ankle_stiff +ankle_damp))

(defun plain-walk (world robot time stride turn &optional firm)
	; (plain-walk world robot time stride turn [firm])
	;where its feet are to be at a time, seconds: striding by so much of a
	;full stride, 0 to stand, and as much more on its left than on its right
	;as it is to turn, right for more than 0; firm, 0 to 1, how much of what
	;its motors can they are to do, all of it if not said
	(setd firm +double_1)
	(each! (lambda ()
			(defq leg (!) go (max +double_-1 (min +double_1 (if (even? leg) (- stride turn) (+ stride turn))))
				;the two across from each other are half a stride from the others
				round (+ (* time +strides) (if (or (= leg 0) (= leg 3)) +double_0 +double_1/2)) round (- round (floor round)))
			(if (< round +double_1/2)
				;on the ground, going back
				(plain-foot world robot leg (* go +step_far (- +double_1 (* +double_4 round))) +double_0 firm)
				(plain-foot world robot leg (* go +step_far (- (* +double_4 round) +double_3))
					(* +step_high (min +double_1 (* +double_2 (+ (abs stride) (abs turn))))
						;up from the ground and down on it at no speed
						(* +double_1/2 (- +double_1 (cos (* (const (* +double_2 +double_2pi)) (- round +double_1/2)))))) firm)))
		'() 0 4))

(defun plain-limp (world robot)
	; (plain-limp world robot)
	;all its motors let go of
	(each (# (. world :drive %0 :nil :nil :nil (const (n2d 0.3)))) (cat (elem-get robot +plain_hips) (elem-get robot +plain_knees)))
	(each (# (. world :drive %0 :nil :nil :nil +ankle_damp)) (elem-get robot +plain_ankles)))

;module
(export-symbols '(+plain_legs +ankle_up +foot_mid plain-make plain-foot plain-walk plain-limp))
(env-pop)
