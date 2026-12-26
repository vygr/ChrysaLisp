;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the plain robot: a body with a head and an eye, and four legs of two parts
; each, a motor at every hip and knee. Its parts are lib/physics/jointed.inc's,
; and what is drawn of each is boxes, ./course.inc's.
;
; It knows nothing yet. It is told where to put its feet, by a rhythm, two
; legs across from each other at a time, till a network does,
; docs/ai_digest/robots_design.md.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/jointed.inc")
(import "./course.inc")

;a robot: its body, its legs' upper and lower parts, and its hips and knees,
;each four, left and right at the back, then at the front
(enums +plain 0
	(enum body uppers lowers hips knees))

;module
(env-push)

(defq +plain_legs ''((-0.26 -0.32) (0.26 -0.32) (-0.26 0.32) (0.26 0.32))
	;how high the body, a hip and a knee are as it stands straight, and how
	;long the two parts of a leg are from those
	+body_up (n2d 0.625) +hip_up (n2d 0.58) +knee_up (n2d 0.3) +upper_long (n2d 0.28) +lower_long (n2d 0.3)
	;how many kilograms the parts are
	+body_mass (n2d 12) +upper_mass (n2d 1.2) +lower_mass (n2d 0.6)
	;the motors: how hard, newton metres, how stiff, and how slowed
	+leg_most (n2d 70) +leg_stiff (n2d 500) +leg_damp (n2d 8)
	;how far a leg goes, radians
	+hip_far (n2d 1.6) +knee_far (n2d 2.4)
	;how high a hip is over its foot as it stands, how far the foot is lifted,
	;how far it goes to each side of the hip at a full stride, and how many
	;strides a second
	+stand_high (n2d 0.48) +step_high (n2d 0.1) +step_far (n2d 0.14) +strides (n2d 1.8))

(defun plain-shapes ()
	; (plain-shapes) -> (body upper lower), each (box ...)
	;what is drawn of its parts, each about its own middle
	(defq between (lambda (x0 x1 y0 y1 z0 z1 skin) (box-between (n2d x0) (n2d x1) (n2d y0) (n2d y1) (n2d z0) (n2d z1) skin)))
	(list (list (between -0.2 0.2 -0.125 0.125 -0.42 0.42 +skin_coat)
			(between -0.13 0.13 -0.005 0.235 0.42 0.7 +skin_steel)
			(between -0.09 0.09 0.075 0.155 0.7 0.73 +skin_stripe))
		(list (between -0.055 0.055 -0.15 0.15 -0.08 0.08 +skin_coat))
		(list (between -0.04 0.04 -0.15 0.15 -0.05 0.05 +skin_steel))))

(defun plain-make (world at turn)
	; (plain-make world at turn) -> plain
	;one in a Jointed, its feet at a place, turned, its legs straight
	(defq put (lambda (x y z) (nums-add at (quat-vec3-rot turn (doubles x y z)))) across (quat-vec3-rot turn (doubles +double_1 +double_0 +double_0))
		half (lambda (x y z) (doubles (n2d x) (n2d y) (n2d z)))
		body (. world :part (put +double_0 +body_up +double_0) (half 0.2 0.125 0.42) +body_mass turn)
		uppers (nums) lowers (nums) hips (nums) knees (nums))
	(each (lambda ((x z))
			(defq x (n2d x) z (n2d z) upper (. world :part (put x (const (n2d 0.45)) z) (half 0.055 0.15 0.08) +upper_mass turn)
				lower (. world :part (put x (const (n2d 0.15)) z) (half 0.04 0.15 0.05) +lower_mass turn))
			(push uppers upper)
			(push lowers lower)
			(push hips (. world :hinge body upper (put x +hip_up z) across (neg +hip_far) +hip_far))
			(push knees (. world :hinge upper lower (put x +knee_up z) across +double_0 +knee_far)))
		+plain_legs)
	(list body uppers lowers hips knees))

(defun plain-foot (world robot leg ahead up firm)
	; (plain-foot world robot leg ahead up firm)
	;a leg bent to have its foot so far ahead of its hip and up from where it
	;stands, its knee behind it, by motors as firm as that of all they can
	(defq down (- +stand_high up) far (min (* (const (n2d 0.99)) (+ +upper_long +lower_long)) (sqrt (+ (* ahead ahead) (* down down))))
		knee (acos (max +double_-1 (min +double_1 (/ (- (* far far) (const (+ (* +upper_long +upper_long) (* +lower_long +lower_long)))) (const (* +double_2 +upper_long +lower_long))))))
		hip (- (atan2 (neg ahead) down) (atan2 (* +lower_long (sin knee)) (+ +upper_long (* +lower_long (cos knee))))))
	(. world :drive (elem-get (elem-get robot +plain_hips) leg) hip (* firm +leg_most) +leg_stiff +leg_damp)
	(. world :drive (elem-get (elem-get robot +plain_knees) leg) knee (* firm +leg_most) +leg_stiff +leg_damp))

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
					(* +step_high (min +double_1 (* +double_2 (+ (abs stride) (abs turn)))) (sin (* +double_2pi (- round +double_1/2)))) firm)))
		'() 0 4))

(defun plain-limp (world robot)
	; (plain-limp world robot)
	;all its motors let go of
	(each (# (. world :drive %0 :nil :nil :nil (const (n2d 0.3)))) (cat (elem-get robot +plain_hips) (elem-get robot +plain_knees))))

(defun plain-places (world robot)
	; (plain-places world robot) -> ((shape model) ...)
	;what of (plain-shapes) each of its parts is, and where
	(map (lambda (part)
			(bind '(x y z) (. world :place part))
			(list (cond ((= (!) 0) 0) ((< (!) 5) 1) (2)) (mat4x4-mul (mat4x4-translate x y z) (quat-mat4x4 (. world :turn part)))))
		(cat (nums (first robot)) (elem-get robot +plain_uppers) (elem-get robot +plain_lowers))))

;module
(export-symbols '(plain-shapes plain-make plain-foot plain-walk plain-limp plain-places))
(env-pop)
