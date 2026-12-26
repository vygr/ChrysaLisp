;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The droid, what ./plain.inc's robot is seen as: a working machine, its paint
; worn through at the edges, a steel drum on its back, one big eye over a jaw,
; a bearing at each joint and a piston at each knee.
;
; It is looks alone. What it meets the world by are the boxes of its parts,
; lib/physics/jointed.inc's, and each mesh is about the middle of one, so it may
; be made finer and nothing has to learn to walk again. What moves of itself,
; the pistons and the head, is worked out from how the parts are as it is drawn.
;
; A mesh is of lib/mesh/solid.inc, a corner of it as long as one of the course,
; so both have the one shader for the light's map: where it is, its way out,
; what it is made of, how worn it is there, and a number of its own part.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/matrix.inc")
(import "lib/math/quaternion.inc")
(import "lib/mesh/solid.inc")
(import "lib/mesh/member.inc")
(import "./plain.inc")

;its meshes: its body and its head, the two parts of a leg, and the two of a
;piston
(enums +droid 0
	(enum body head upper lower barrel rod))

;module
(env-push)

;what a face is made of, droid_lit.shader's: its paint, its second, bare metal,
;rubber, a piston's rod, its eye, hazard stripes, a lamp, and stencilled black
(enums +hide 0
	(enum coat pale steel rubber chrome eye stripe lamp stencil))

(defq ;how many numbers a corner of a solid is here, (solid-put)'s and (hide)'s
	+corner_solid 13
	;how worn a flat face is, and a bevelled edge
	+wear_flat 0.0 +wear_edge 0.4
	;a leg's sides of its knee a piston is fixed to, each from the middle of
	;its part, and how long the barrel is
	+piston_top (doubles +double_0 (n2d 0.06) (n2d -0.085)) +piston_foot (doubles +double_0 (n2d 0.06) (n2d -0.055)) +piston_long (n2d 0.12)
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
	(hull 1 +hide_steel '(-0.12 0.018 0.018 -0.02 0.02 0.005) '(-0.09 0.02 0.02 -0.024 0.024 0.006) '(0.1 0.03 0.03 -0.036 0.036 0.008) '(0.14 0.03 0.03 -0.03 0.03 0.008))
	;a guard on its shin
	(hull 1 +hide_coat '(-0.085 0.022 0.018 0.022 0.044 0.006) '(-0.06 0.032 0.024 0.024 0.056 0.008) '(0.07 0.038 0.028 0.03 0.064 0.008) '(0.095 0.028 0.02 0.03 0.054 0.006))
	(block +hide_steel -0.014 0.014 0.046 0.074 -0.06 -0.03 0.004)
	(pipe +hide_steel 0.008 '(-0.024 0.06 -0.055) '(0.024 0.06 -0.055))
	(bearing 0.0 -0.105 0.0 0.028 0.028)
	(drum 1 +hide_rubber 0 0 0.004 '(0.0 -0.15) '(0.052 -0.15) '(0.056 -0.143) '(0.054 -0.126 2 0.5) '(0.046 -0.118 2) '(0.024 -0.108) '(0.0 -0.108)))

(defun droid-barrel ()
	;along z from where it is pinned
	(drum 2 +hide_steel 0 0 0 '(0.0 -0.012) '(0.014 -0.012) '(0.02 0.0) '(0.02 0.1 2 0.55) '(0.024 0.1) '(0.024 0.12 3) '(0.012 0.12) '(0.0 0.118)))

(defun droid-rod ()
	;one long, for it to be made as long as it is seen
	(drum 2 +hide_chrome 0 0 0 '(0.0 0.0) '(0.011 0.0) '(0.011 1.0) '(0.0 1.0)))

(defun droid-meshes ()
	; (droid-meshes) -> (floats ...)
	;in the order of +droid
	(map (lambda (made)
			(defq solid (solid-make) part_mark (n2d (!)))
			(made)
			;a solid's corner has a 1 after its place, one of the course none
			(nums-convert (apply (const cat) (map (# (cat (slice %0 0 3) (slice %0 4 -1))) (partition (solid-verts solid) +corner_solid))) (floats)))
		(list (const droid-body) (const droid-head) (const droid-upper) (const droid-lower) (const droid-barrel) (const droid-rod))))

(defun droid-draws (world robot look nod)
	; (droid-draws world robot look nod) -> ((shape model) ...)
	;what of (droid-meshes) is where: its head turned by look, more for left,
	;and down by nod
	(defq model (lambda (part) (bind '(x y z) (. world :place part)) (mat4x4-mul (mat4x4-translate x y z) (quat-mat4x4 (. world :turn part))))
		body (model (first robot)) uppers (elem-get robot +plain_uppers) lowers (elem-get robot +plain_lowers)
		out (list (list +droid_body body)
			(list +droid_head (mat4x4-mul body (mat4x4-mul (mat4x4-translate (first +neck_at) (second +neck_at) (third +neck_at))
				(mat4x4-mul (mat4x4-roty look) (mat4x4-rotx nod)))))))
	(each (lambda (upper lower)
			(push out (list +droid_upper (model upper)) (list +droid_lower (model lower)))
			;the piston from the one to the other, its rod as long as is left
			(defq at (lambda (part off) (nums-add (. world :place part) (quat-vec3-rot (. world :turn part) off)))
				top (at upper +piston_top) foot (at lower +piston_foot) way (nums-sub foot top) long (vec-length way) way (nums-scale way (recip long))
				across (vec-norm (vec-cross-3d way (third (quat-axes (. world :turn upper))))) up (vec-cross-3d way across))
			(push out (list +droid_barrel (mat4x4-axes across up way top))
				(list +droid_rod (mat4x4-axes across up (nums-scale way (max (const (n2d 0.0001)) (- long +piston_long))) (nums-add-scaled top way (min long +piston_long))))))
		uppers lowers)
	out)

;module
(export-symbols '(droid-meshes droid-draws))
(env-pop)
