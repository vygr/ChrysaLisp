;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The droid, what ./plain.inc's robot is seen as: a working machine, its paint
; worn through at the edges, a steel drum on its back, one big eye over a jaw,
; a bearing at each joint and a piston at each knee.
;
; It is looks alone. What it meets the world by are the boxes of its parts,
; lib/physics/jointed.inc's, and each mesh is about the middle of one, so it may
; be made finer and nothing has to learn to walk again.
;
; It is bones, a Rig of lib/rig/bones.inc, as a mech of Armour is: those of its
; parts held where the physics has them, (droid-pose), and what moves of itself,
; its head and its pistons, joined on to those. Each bone is an instance of its
; mesh, (droid-instances), so all the robots there are, are a draw a mesh.
;
; A mesh is of lib/mesh/solid.inc, a corner of it as long as one of the course,
; so both have the one shader for the light's map: where it is, its way out,
; what it is made of, how worn it is there, and a number of its own part.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/quaternion.inc")
(import "lib/rig/bones.inc")
(import "lib/mesh/solid.inc")
(import "lib/mesh/member.inc")
(import "./plain.inc")

;its meshes: its body and its head, the two parts of a leg, the two of a
;piston, and the cup of a foot
(enums +droid 0
	(enum body head upper lower barrel rod foot))

;its bones by their names, numbers: the body, the head, and those of each leg
;in turn, as many as +leg_size
(enums +bone 0
	(enum body head leg))
(enums +leg 0
	(enum upper lower barrel rod foot))

;module
(env-push)

;what a face is made of, droid_lit.shader's: its paint, its second, bare metal,
;rubber, a piston's rod, its eye, hazard stripes, a lamp, and stencilled black
(enums +hide 0
	(enum coat pale steel rubber chrome eye stripe lamp stencil))

(defq ;how worn a flat face is, and a bevelled edge
	+wear_flat 0.0 +wear_edge 0.4
	;a leg's sides of its knee a piston is fixed to, each from the middle of
	;its part, and how long the barrel is
	+piston_top (doubles +double_0 (n2d 0.06) (n2d -0.085)) +piston_foot (doubles +double_0 (n2d 0.06) (n2d -0.055)) +piston_long (n2d 0.12) +piston_least (n2d 0.0001)
	;the ball of an ankle, from the middle of its shin, and how thick, how far
	;over the ground the ball is in its cup, and how far the cup slides on it;
	;how far it lets the cup lean, radians, and how far over the ground it is
	;laid flat to that, and hangs
	+ankle_at (doubles +double_0 (n2d -0.105) +double_0) +ankle_ball 0.03 +foot_deep (n2d 0.055) +foot_slide (n2d 0.016) +foot_lean (n2d 0.9)
	+foot_flat (n2d 0.08) +foot_hangs (n2d 0.16)
	;where the head turns on the body
	+neck_at (doubles +double_0 (n2d 0.085) (n2d 0.52))
	;the bars of a figure, across and up from its middle, half how wide and
	;high: top, left and right of the upper half, the middle, those of the lower
	;half and the bottom; and those that each of the figures on it has
	+figure_bars ''((0.0 0.032 0.017 0.005) (-0.014 0.016 0.005 0.017) (0.014 0.016 0.005 0.017) (0.0 0.0 0.017 0.005)
		(-0.014 -0.016 0.005 0.017) (0.014 -0.016 0.005 0.017) (0.0 -0.032 0.017 0.005))
	+figures ''((-0.026 (0 1 2 4 5 6)) (0.026 (0 2 5))))

(defun at3 (x y z)
	; (at3 x y z) -> doubles
	(doubles (n2d x) (n2d y) (n2d z)))

(defun hide (skin wear)
	; (hide skin wear) -> doubles
	;what a face is of, and how worn, the rest of a corner's numbers not used
	(doubles (n2d skin) (n2d wear) part_mark +double_0 +double_0 +double_0))

(defun hull (axis skin &rest rings)
	; (hull axis skin (along low_wide high_wide low high cut [side]) ...)
	;a hull along y or z, 1 or 2, its bevels more worn than its flats
	(solid-hull solid (if (= axis 2) (const at3) (lambda (x h along) (at3 x along h))) rings (hide skin +wear_flat) (hide skin +wear_edge)))

(defun block (skin x0 x1 y0 y1 z0 z1 cut)
	; (block skin x0 x1 y0 y1 z0 z1 cut)
	;a box with all its edges cut
	(defq mid (* 0.5 (+ x0 x1)) wide (* 0.5 (- x1 x0)) in (- wide cut))
	(hull 2 skin (list z0 in in (+ y0 cut) (- y1 cut) cut mid) (list (+ z0 cut) wide wide y0 y1 cut mid)
		(list (- z1 cut) wide wide y0 y1 cut mid) (list z1 in in (+ y0 cut) (- y1 cut) cut mid)))

(defun drum (axis skin x y z &rest profile)
	; (drum axis skin x y z (radius along [skin wear]) ...)
	;what is turned on a lathe, about a place, its narrow rings worn as edges are
	(solid-turned solid 20 axis (at3 x y z)
		(map (lambda ((r a &optional own wear)) (cat (list (n2d r) (n2d a)) (if own (list (hide own (ifn wear +wear_flat))) '()))) profile)
		(hide skin +wear_flat)))

(defun pipe (skin radius from to)
	; (pipe skin radius (x y z) (x y z))
	(defq mark (hide skin +wear_flat))
	(member-tube solid (apply (const at3) from) (apply (const at3) to) (n2d radius) 8 (const (doubles +double_0 +double_0 +double_1)) +double_0 (lambda (&ignore) mark)))

(defun bearing (x y z radius half)
	; (bearing x y z radius half)
	;a joint's, across its part: a race of steel, a dark ring in it and a cap
	(defq r radius h half)
	(drum 0 +hide_steel x y z (list 0.0 (- 0.0 h 0.006)) (list (* r 0.35) (- 0.0 h 0.006) +hide_steel +wear_edge) (list (* r 0.42) (neg h) +hide_rubber)
		(list (* r 0.72) (neg h) +hide_steel +wear_edge) (list (* r 0.92) (neg h)) (list r (- 0.008 h) +hide_steel) (list r (- h 0.008))
		(list (* r 0.92) h +hide_steel +wear_edge) (list (* r 0.72) h +hide_rubber) (list (* r 0.42) h) (list (* r 0.35) (+ h 0.006)) (list 0.0 (+ h 0.006))))

(defun droid-body ()
	(hull 2 +hide_coat '(-0.42 0.14 0.125 -0.08 0.07 0.03) '(-0.395 0.17 0.15 -0.105 0.095 0.035)
		'(0.31 0.175 0.155 -0.11 0.105 0.035) '(0.395 0.145 0.125 -0.085 0.07 0.03))
	;its frame, showing under it, and a bumper behind
	(block +hide_steel -0.11 0.11 -0.135 -0.09 -0.36 0.34 0.01)
	(pipe +hide_rubber 0.018 '(-0.13 -0.03 -0.445) '(0.13 -0.03 -0.445))
	;a panel on each flank, a number on it
	(each (lambda (side)
			(defq put (lambda (skin x0 x1 y0 y1 z0 z1 cut) (if (> side 0) (block skin x0 x1 y0 y1 z0 z1 cut) (block skin (neg x1) (neg x0) y0 y1 z0 z1 cut))))
			(put +hide_pale 0.14 0.186 -0.065 0.055 -0.13 0.13 0.008)
			(each (lambda ((off bars))
				(each (lambda (bar)
					(bind '(across up wide high) (elem-get +figure_bars bar))
					;as it is read from that side
					(defq z (* (n2q (neg side)) (+ off across)))
					(put +hide_stencil 0.18 0.1885 (- (* up 1.1) high) (+ (* up 1.1) high) (- z wide) (+ z wide) 0.001)) bars)) +figures)
			;where the legs go on
			(each (lambda (z) (bearing (* (n2q side) 0.185) -0.045 z 0.066 0.018)) '(-0.32 0.32)))
		'(1 -1))
	;the drum on its back, strapped down, a band of stripes round it
	(drum 0 +hide_steel 0 0.155 -0.24 '(0.0 -0.15) '(0.05 -0.15) '(0.074 -0.138 8 0.5) '(0.08 -0.128) '(0.08 -0.05 6) '(0.08 0.05) '(0.08 0.128 2 0.55) '(0.074 0.138) '(0.05 0.15) '(0.0 0.15))
	(each (lambda (x) (drum 0 +hide_rubber x 0.155 -0.24 '(0.0 -0.009) '(0.0845 -0.009) '(0.0845 0.009) '(0.0 0.009))) '(-0.09 0.09))
	(block +hide_steel -0.12 0.12 0.075 0.115 -0.31 -0.17 0.008)
	;a hatch, its handle, and the vents behind it
	(drum 1 +hide_pale 0 0.1 0.13 '(0.0 0.0) '(0.085 0.0) '(0.085 0.012 1 0.55) '(0.077 0.02) '(0.0 0.02))
	(pipe +hide_steel 0.006 '(-0.03 0.132 0.13) '(0.03 0.132 0.13))
	(each (lambda (z) (block +hide_rubber -0.09 0.09 0.095 0.108 (- z 0.007) (+ z 0.007) 0.002)) '(-0.1 -0.07 -0.04 -0.01))
	;what it breathes out by, and its aerial, bent a little, a lamp at its tip
	(drum 1 +hide_steel -0.125 0.0 -0.35 '(0.0 0.06) '(0.02 0.06) '(0.02 0.2 3) '(0.024 0.2) '(0.024 0.235) '(0.0 0.235))
	(pipe +hide_rubber 0.005 '(0.12 0.08 -0.37) '(0.135 0.25 -0.39))
	(pipe +hide_rubber 0.004 '(0.135 0.25 -0.39) '(0.165 0.41 -0.43))
	(drum 1 +hide_lamp 0.165 0.41 -0.43 '(0.0 -0.012) '(0.011 -0.006) '(0.011 0.006) '(0.0 0.012))
	;the bellows of its neck
	(solid-turned solid 16 2 (at3 0 0.055 0) (map (lambda (z) (list (cond ((find (!) '(0 11)) +double_0) ((odd? (!)) +double_1/20) ((const (n2d 0.037)))) (n2d z))) '(0.37 0.37 0.385 0.4 0.415 0.43 0.445 0.46 0.475 0.49 0.505 0.505))
		(hide +hide_rubber +wear_flat)))

(defun droid-head ()
	;a can with its eye in the end of it, a brow, a jaw, and an ear each side
	(drum 2 +hide_coat 0 0 0 '(0.0 -0.075) '(0.07 -0.075 0 0.55) '(0.1 -0.055) '(0.108 0.1 2 0.4) '(0.12 0.1 2 0.55) '(0.124 0.106 2) '(0.124 0.142 2 0.55) '(0.117 0.15 3) '(0.09 0.15 3) '(0.086 0.13 3) '(0.0 0.13))
	(solid-turned solid 24 2 (at3 0 0 0.128) (map (lambda (r) (list (if (= (!) 0) +double_0 (n2d r)) (n2d (- (sqrt (- 0.0225 (* r r))) 0.123)))) '(0.086 0.086 0.074 0.06 0.044 0.026 0.0))
		(hide +hide_eye +wear_flat) :t)
	(hull 2 +hide_coat '(0.02 0.1 0.075 0.075 0.118 0.012) '(0.05 0.115 0.085 0.075 0.136 0.014) '(0.19 0.108 0.08 0.094 0.13 0.012) '(0.215 0.095 0.07 0.1 0.12 0.008))
	(hull 2 +hide_steel '(-0.05 0.05 0.06 -0.135 -0.09 0.01) '(0.0 0.07 0.082 -0.158 -0.1 0.014) '(0.16 0.078 0.092 -0.166 -0.118 0.014) '(0.19 0.06 0.078 -0.156 -0.124 0.01))
	(each (lambda (x) (block +hide_rubber (- x 0.006) (+ x 0.006) -0.152 -0.128 0.17 0.192 0.002)) '(-0.045 -0.015 0.015 0.045))
	(each (lambda (x) (bearing x -0.01 0.0 0.045 0.016)) '(-0.108 0.108))
	(drum 1 +hide_lamp 0.05 0.1 -0.02 '(0.0 0.0) '(0.014 0.0) '(0.014 0.02) '(0.008 0.028) '(0.0 0.028)))

(defun droid-upper ()
	(hull 1 +hide_coat '(-0.125 0.026 0.03 -0.03 0.035 0.01) '(-0.1 0.036 0.04 -0.042 0.05 0.014) '(0.09 0.042 0.046 -0.055 0.068 0.018) '(0.14 0.03 0.034 -0.04 0.05 0.012))
	(block +hide_pale -0.03 0.03 -0.06 0.06 0.05 0.071 0.006)
	(bearing 0.0 0.13 0.0 0.062 0.05)
	(bearing 0.0 -0.15 0.0 0.05 0.046)
	;what the piston is pinned to
	(block +hide_steel -0.016 0.016 0.045 0.08 -0.09 -0.04 0.004)
	(pipe +hide_steel 0.009 '(-0.028 0.06 -0.085) '(0.028 0.06 -0.085))
	;a hose down its side
	(each (lambda (from to) (pipe +hide_rubber 0.007 from to)) '((0.05 0.1 -0.03) (0.058 0.03 -0.045) (0.054 -0.06 -0.04)) '((0.058 0.03 -0.045) (0.054 -0.06 -0.04) (0.044 -0.13 -0.02))))

(defun droid-lower ()
	(hull 1 +hide_steel '(-0.1 0.015 0.015 -0.017 0.017 0.005) '(-0.08 0.02 0.02 -0.024 0.024 0.006) '(0.1 0.03 0.03 -0.036 0.036 0.008) '(0.14 0.03 0.03 -0.03 0.03 0.008))
	;a guard on its shin
	(hull 1 +hide_coat '(-0.085 0.022 0.018 0.022 0.044 0.006) '(-0.06 0.032 0.024 0.024 0.056 0.008) '(0.07 0.038 0.028 0.03 0.064 0.008) '(0.095 0.028 0.02 0.03 0.054 0.006))
	(block +hide_steel -0.014 0.014 0.046 0.074 -0.06 -0.03 0.004)
	(pipe +hide_steel 0.008 '(-0.024 0.06 -0.055) '(0.024 0.06 -0.055))
	;the ball of its ankle
	(apply (const drum) (cat (list 1 +hide_chrome 0 -0.105 0)
		(map! (lambda () (defq a (- (* (n2q (!)) 0.3927) 1.5708)) (list (if (< 0 (!) 8) (* +ankle_ball (cos a)) 0.0) (* +ankle_ball (sin a)))) '() 0 9))))

(defun droid-foot ()
	;about the ball of its ankle: a sole of rubber, a cup of steel over it, and
	;its socket, lined with rubber
	(drum 1 +hide_rubber 0 0 0 '(0.0 -0.055) '(0.052 -0.055) '(0.06 -0.048) '(0.06 -0.036) (list 0.055 -0.034 +hide_steel +wear_edge) (list 0.05 -0.018 +hide_steel)
		(list 0.038 0.0 +hide_steel +wear_edge) '(0.033 0.0) '(0.029 -0.014) '(0.017 -0.028) '(0.0 -0.033)))

(defun droid-barrel ()
	;along z from where it is pinned
	(drum 2 +hide_steel 0 0 0 '(0.0 -0.012) '(0.014 -0.012) '(0.02 0.0) '(0.02 0.1 2 0.55) '(0.024 0.1) '(0.024 0.12 3) '(0.012 0.12) '(0.0 0.118)))

(defun droid-rod ()
	;from its pin up into the barrel, one long, its instance says how long
	(drum 2 +hide_chrome 0 0 0 '(0.0 0.0) '(0.011 0.0) '(0.011 1.0) '(0.0 1.0)))

(defun droid-meshes ()
	; (droid-meshes) -> (floats ...)
	;in the order of +droid
	(map (lambda (made)
			;bare, as a corner of the course has no 1 after its place
			(defq solid (solid-make :t) part_mark (n2d (!)))
			(made)
			(nums-convert (solid-verts solid) (floats)))
		(list (const droid-body) (const droid-head) (const droid-upper) (const droid-lower) (const droid-barrel) (const droid-rod) (const droid-foot))))

;its skeleton, and which mesh each bone of it is seen as
(defq droid_none (doubles +double_0 +double_0 +double_0) droid_legs (length +plain_legs)
	+droid_bones `',(bones-make (cat (list (list +bone_body :nil droid_none) (list +bone_head +bone_body +neck_at))
		(apply (const cat) (map! (lambda ()
			(defq leg (+ +bone_leg (* (!) +leg_size)) upper (+ leg +leg_upper) lower (+ leg +leg_lower))
			(list (list upper +bone_body droid_none) (list lower upper droid_none)
				(list (+ leg +leg_barrel) upper +piston_top) (list (+ leg +leg_rod) lower +piston_foot) (list (+ leg +leg_foot) lower +ankle_at))) '() 0 droid_legs))))
	+droid_shapes `',(cat (list +droid_body +droid_head) (apply (const cat) (map! (lambda () (list +droid_upper +droid_lower +droid_barrel +droid_rod +droid_foot)) '() 0 droid_legs))))

(defun droid-rig ()
	; (droid-rig) -> rig
	;the bones of one
	(Rig +droid_bones))

(defun droid-stand (rig world lower foot)
	; (droid-stand rig world lower foot)
	;the cup of a foot, on the ball of its ankle: laid flat on what is close
	;under it, its sole on it, and hung level as it is lifted off, as far as
	;the ball lets it lean from its shin
	(defq at (. rig :place foot) shin (vec-norm (nums-sub (. rig :place lower) at)) under (. world :under at +foot_hangs) up +rig_up to at)
	(when under
		(bind '(far way) under)
		(defq near (min +double_1 (/ (- +foot_hangs far) (const (- +foot_hangs +foot_flat)))) high (* far (nums-dot way +rig_up)))
		(setq up (vec-unit (vec-lerp up way near) +rig_up)
			to (nums-add-scaled at way (* near (max (neg +foot_slide) (min +foot_slide (- +foot_deep high)))))))
	(setq up (limb-within up shin +foot_lean))
	(. rig :put foot (limb-turn at (nums-sub at up) (. rig :way lower)) to))

(defun droid-pose (rig world robot look nod)
	; (droid-pose rig world robot look nod) -> rig
	;its bones as the parts of a robot, (plain-make), are in its world, its
	;head turned by look, more for left, and down by nod, its pistons each
	;from the one part of a leg to the other, and its feet on what is under
	;them
	(defq held (# (list (. world :place %0) (. world :turn %0))) body (held (first robot)))
	(. rig :turn +bone_head (quat-mul (quat-axis-angle +rig_up look) (quat-axis-angle +rig_right nod)))
	(. rig :pose (first body) (second body) (cat (list body :nil)
		(apply (const cat) (map (lambda (upper lower) (list (held upper) (held lower) :nil :nil :nil)) (elem-get robot +plain_uppers) (elem-get robot +plain_lowers)))))
	(times (length +plain_legs)
		(defq leg (+ +bone_leg (* (!) +leg_size)) barrel (+ leg +leg_barrel) rod (+ leg +leg_rod)
			way (vec-norm (nums-sub (. rig :place rod) (. rig :place barrel))) side (. rig :way (+ leg +leg_upper))
			across (vec-norm (vec-cross-3d side way)) up (vec-cross-3d way across))
		(. rig :put barrel (quat-axes-turn across up way))
		(. rig :put rod (quat-axes-turn across (nums-scale up +double_-1) (nums-scale way +double_-1)))
		(droid-stand rig world (+ leg +leg_lower) (+ leg +leg_foot)))
	rig)

(defun droid-instances (rigs)
	; (droid-instances rigs) -> ((shape floats) ...)
	;every bone still on of all of them, by its mesh of (droid-meshes):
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
					(second turn) (third turn) (last turn) (first turn)))))
		rigs)
	(map (# (list (!) (nums-convert %0 (floats)))) all))

;module
(export-symbols '(droid-meshes droid-rig droid-pose droid-instances))
(env-pop)
