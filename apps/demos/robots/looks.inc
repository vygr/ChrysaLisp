;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how each of the crew looks: a mesh for each part of its body, the +droid
; ones, of lib/mesh/solid.inc, about the middles that ./crew.inc has for them,
; and over the boxes it meets the world by.
;
; It is looks alone. A mesh may be made finer and nothing has to learn to walk
; again. A corner of one is as long as one of the course, so both have the one
; shader for the light's map: where it is, its way out, what it is made of, how
; worn it is there, and a number of its own part.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/mesh/solid.inc")
(import "lib/mesh/member.inc")
(import "./crew.inc")

;the meshes of one: its body and its head, the two parts of a leg, the two of a
;piston, its foot, or its wheel, the beacon that turns on its back, a link of its
;track, if it has one, and a wheel that is before that
(enums +droid 0
	(enum body head upper lower barrel rod foot beacon link tyre))
;the weapons: one light gun, two together, a small box of missiles, one heavy gun, two
;of those together, a big box of missiles, and a drone's, small and slow to load, so
;that they do best as a pack
(enums +weapon 0
	(enum light twin pod lance cannon missiles sting))
;the meshes of each: what it turns on, and the gun, that tilts in that
(enums +mount 0
	(enum house gun))
;and of a drone, ./drone.inc: its pod with the ducts its fans are in, its eye,
;that turns, a fan and its beacon, and its gun, slung under it: what turns, and
;what tilts in that
(enums +drone 0
	(enum pod eye fan beacon house gun))

;how one of the crew is put together: its paint; where its head turns on its
;body; the sides of its knee a piston is fixed to, each from the middle of its
;part; how wide the glass of its eye is; where its beacon stands on its body; and its tracks, how many links each has
;how far their middles are out from those of its wheels, and how many wheels a side go
;before it with none, or nothing
(enums +look 0
	(enum coat neck piston_top piston_foot glass beacon track))
;in the order of a +crew
(defq +crew_looks ''(
	((0.80 0.30 0.05) (0.0 0.085 0.52) (0.0 0.06 -0.085) (0.0 0.06 -0.055) (0.086) (0.0 0.235 -0.24) ())
	((0.10 0.42 0.45) (0.0 0.26 0.3) (0.0 0.0 -0.07) (0.0 0.1 -0.045) (0.055) (0.0 0.08 -0.18) ())
	((0.55 0.60 0.12) (0.0 0.02 0.4) (0.0 0.02 -0.075) (0.0 0.03 -0.055) (0.039) (0.0 0.158 0.0) ())
	((0.34 0.07 0.06) (0.0 0.12 0.46) (0.0 0.04 -0.135) (0.0 0.03 -0.105) (0.05) (0.0 0.225 -0.12) ())
	((0.13 0.24 0.55) (0.0 0.17 0.14) (0.0 0.02 -0.08) (0.0 0.03 -0.06) (0.05) (0.0 0.139 -0.2) ())
	((0.85 0.58 0.06) (-0.155 0.42 0.2) (0.075 0.03 -0.075) (0.075 0.02 -0.06) (0.037) (0.115 0.149 -0.285) (26 0.112 0))
	((0.32 0.11 0.42) (0.0 0.1 0.44) (0.0 0.02 -0.08) (0.0 0.05 -0.055) (0.04) (0.0 0.08 -0.245) ())
	((0.13 0.32 0.17) (0.0 0.155 0.32) (0.075 0.03 -0.075) (0.075 0.02 -0.06) (0.037) (0.0 0.145 -0.36) (26 0.112 0))
	((0.72 0.12 0.34) (0.0 0.115 0.2) (0.097 0.03 -0.075) (0.097 0.02 -0.06) (0.044) (0.0 0.135 -0.24) ())
	((0.58 0.52 0.40) (0.0 0.185 0.31) (0.075 0.03 -0.075) (0.075 0.02 -0.06) (0.037) (0.0 0.15 -0.42) (18 0.112 1))
	((0.10 0.62 0.60) (0.0 0.138 0.255) (0.075 0.03 -0.075) (0.075 0.02 -0.06) (0.044) (0.0 0.08 -0.25) ())
	((0.66 0.63 0.56) (0.0 0.0 0.364) (0.0 0.04 -0.133) (0.0 0.08 -0.106) (0.065) (0.0 0.225 -0.08) ()))
	;how long the barrel of a piston is, and the least of its rod
	+piston_long (n2d 0.12) +piston_least (n2d 0.0001)
	;where each fan of a drone is, its eye, and its beacon; how wide its glass is; and its paint, and what is lit in an eye, of the crew's side and of the
	;other
	+drone_fans ''((-0.24 0.02 -0.18) (0.24 0.02 -0.18) (-0.24 0.02 0.18) (0.24 0.02 0.18)) +drone_eye_at ''(0.0 -0.012 0.2) +drone_beacon_at ''(0.0 0.075 -0.06)
	+drone_glass (n2d 0.046) +side_coats ''((0.10 0.30 0.58) (0.42 0.09 0.07) (0.36 0.30 0.08)) +side_eyes ''((0.35 1.35 1.60) (2.1 0.22 0.10) (1.7 1.2 0.15))
	;what the crew are painted of two sides that fight, and how much of their own is in it
	+team_coats ''((0.05 0.22 0.78) (0.74 0.07 0.05)) +team_own (n2d 0.16)
	;how far to a side one of the crew turns its head, radians
	+look_most (n2d 0.7))
;whose a thing is, the crew's or the other's, or no side's, that is against both
(enums +side 0
	(enum ours theirs wild))

(defun other-side (side)
	; (other-side side) -> side
	;who one of two sides is against
	(if (= side +side_ours) +side_theirs +side_ours))

;what a face is made of, droid_lit.shader's: its paint, its second, bare metal,
;rubber, a piston's rod, its eye, hazard stripes, a lamp, stencilled black, and
;the lamp of a beacon
(enums +hide 0
	(enum coat pale steel rubber chrome eye stripe lamp stencil beacon))

;module
(env-push)

(defq ;how worn a flat face is, and a bevelled edge
	+wear_flat 0.0 +wear_edge 0.4
	;the ball of an ankle, how thick
	+ankle_ball 0.03
	;the bars of a figure, across and up from its middle, half how wide and
	;high: top, left and right of the upper half, the middle, those of the lower
	;half and the bottom; and those that each figure has, 0 to 9
	+figure_bars ''((0.0 0.032 0.017 0.005) (-0.014 0.016 0.005 0.017) (0.014 0.016 0.005 0.017) (0.0 0.0 0.017 0.005)
		(-0.014 -0.016 0.005 0.017) (0.014 -0.016 0.005 0.017) (0.0 -0.032 0.017 0.005))
	+figures ''((0 1 2 4 5 6) (2 5) (0 2 3 4 6) (0 2 3 5 6) (1 2 3 5) (0 1 3 5 6) (0 1 3 4 5 6) (0 2 5) (0 1 2 3 4 5 6) (0 1 2 3 5 6)))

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

(defun ball (y)
	; (ball y)
	;of an ankle, so far up the part it is on
	(apply (const drum) (cat (list 1 +hide_chrome 0 y 0)
		(map! (lambda () (defq a (- (* (n2q (!)) 0.3927) 1.5708)) (list (if (< 0 (!) 8) (* +ankle_ball (cos a)) 0.0) (* +ankle_ball (sin a)))) '() 0 9))))

(defun number (tens ones x y z size)
	; (number tens ones x y z size)
	;two figures on both flanks, so far out and with their middle there, each as
	;it is read from its side
	(each (lambda (side)
			(each (lambda (figure off)
					(each (lambda (bar)
						(bind '(across up wide high) (elem-get +figure_bars bar))
						(defq to (- z (* side size (+ off across))) at (+ y (* up 1.1 size)) x0 (- x 0.006) x1 (+ x 0.0025) high (* high size) wide (* wide size))
						(block +hide_stencil (if (> side 0.0) x0 (neg x1)) (if (> side 0.0) x1 (neg x0)) (- at high) (+ at high) (- to wide) (+ to wide) 0.001))
						(elem-get +figures figure)))
				(list tens ones) '(-0.026 0.026)))
		'(1.0 -1.0)))

(defun eye (radius z)
	; (eye radius z)
	;a glass one, looking ahead from so far on, its back in what holds it
	(solid-turned solid 24 2 (at3 0 0 z) (map (lambda (part) (defq r (* radius part))
			(list (if (= (!) 0) +double_0 (n2d r)) (n2d (* 0.35 (- (sqrt (- (* 1.2 radius radius) (* r r))) (* 0.447 radius)))))) '(1.0 1.0 0.86 0.7 0.5 0.3 0.0))
		(hide +hide_eye +wear_flat) :t))

(defun hood (radius from to)
	; (hood radius from to)
	;over an eye so big, from so far on to so far, and all of it above the glass
	(hull 2 +hide_coat (list from radius (* radius 0.88) (* radius 0.9) (* radius 1.32) 0.006) (list (+ from 0.04) (* radius 1.08) (* radius 0.96) (* radius 1.06) (* radius 1.42) 0.006)
		(list to (* radius 0.84) (* radius 0.72) (* radius 1.12) (* radius 1.34) 0.004)))

(defun shaft (x y z radius from)
	; (shaft x y z radius from)
	;what a leg turns on, out of the body from so far out to so far, both sides
	(each (lambda (side)
			(pipe +hide_steel (* radius 0.7) (list (* side from) y z) (list (* side (- x 0.05)) y z))
			(bearing (* side (- x 0.055)) y z radius 0.014)) '(1.0 -1.0)))

(defun pin (x y z skin)
	; (pin x y z skin)
	;what an end of a piston is fixed to, behind a leg
	(block skin (- x 0.014) (+ x 0.014) (- y 0.018) (+ y 0.018) (- z 0.006) (+ z 0.05) 0.004)
	(pipe +hide_steel 0.008 (list (- x 0.025) y z) (list (+ x 0.025) y z)))

(defun limb-upper (hip knee wide deep piston)
	; (limb-upper hip knee wide deep piston)
	;an upper part, from where its hip is to where its knee is, along it
	(defq up (- hip 0.02) down (+ knee 0.025))
	(hull 1 +hide_coat (list down (* wide 0.68) (* wide 0.76) (* deep -0.7) (* deep 0.72) (* wide 0.25)) (list (+ down 0.02) (* wide 0.9) wide (* deep -0.9) (* deep 0.9) (* wide 0.3))
		(list (- up 0.03) wide wide (neg deep) deep (* wide 0.3)) (list up (* wide 0.75) (* wide 0.75) (* deep -0.75) (* deep 0.75) (* wide 0.25)))
	(block +hide_pale (* wide -0.65) (* wide 0.65) (+ down 0.03) (- up 0.04) (* deep 0.8) (+ deep 0.006) 0.004)
	(bearing 0.0 hip 0.0 (* deep 1.05) (+ wide 0.006))
	(bearing 0.0 knee 0.0 (* deep 0.9) (+ wide 0.004))
	(bind '(x y z) piston)
	(pin x y z +hide_steel))

(defun limb-lower (knee ankle wide deep piston)
	; (limb-lower knee ankle wide deep piston)
	;a lower part, a guard on its shin
	(hull 1 +hide_steel (list (+ ankle 0.005) (* wide 0.5) (* wide 0.5) (* deep -0.45) (* deep 0.45) (* wide 0.15)) (list (+ ankle 0.03) (* wide 0.7) (* wide 0.7) (* deep -0.65) (* deep 0.65) (* wide 0.2))
		(list (- knee 0.04) wide wide (neg deep) deep (* wide 0.25)) (list (- knee 0.005) (* wide 0.9) (* wide 0.9) (* deep -0.8) (* deep 0.8) (* wide 0.25)))
	(hull 1 +hide_coat (list (+ ankle 0.025) (* wide 0.75) (* wide 0.6) (* deep 0.5) (* deep 1.1) (* wide 0.2)) (list (- knee 0.05) (* wide 1.15) (* wide 0.9) (* deep 0.7) (* deep 1.35) (* wide 0.25))
		(list (- knee 0.025) (* wide 0.9) (* wide 0.7) (* deep 0.7) (* deep 1.1) (* wide 0.2)))
	(bind '(x y z) piston)
	(pin x y z +hide_steel))

(defun wheel (radius half)
	; (wheel radius half)
	;a tyre, its tread cut across, a rim and a hub with its nuts
	(drum 0 +hide_rubber 0 0 0 (list 0.0 (neg (* half 0.6))) (list (* radius 0.62) (neg (* half 0.6))) (list (* radius 0.68) (neg half)) (list (* radius 0.88) (neg half)) (list (* radius 0.96) (* half -0.72))
		(list (* radius 0.96) (* half 0.72)) (list (* radius 0.88) half) (list (* radius 0.68) half) (list (* radius 0.62) (* half 0.6)) (list 0.0 (* half 0.6)))
	(times 12
		(defq a (* (n2q (!)) 0.5236) c (* radius 0.965 (cos a)) s (* radius 0.965 (sin a)))
		(pipe +hide_rubber (* radius 0.055) (list (* half -0.8) c s) (list (* half 0.8) c s)))
	(drum 0 +hide_coat 0 0 0 (list 0.0 (* half -1.02)) (list (* radius 0.3) (* half -1.02)) (list (* radius 0.55) (* half -0.7) +hide_steel +wear_edge) (list (* radius 0.55) (* half 0.7) +hide_steel +wear_edge)
		(list (* radius 0.3) (* half 1.02)) (list 0.0 (* half 1.02)))
	(times 5
		(defq a (* (n2q (!)) 1.2566) c (* radius 0.2 (cos a)) s (* radius 0.2 (sin a)))
		(pipe +hide_steel (* radius 0.045) (list (* half -1.12) c s) (list (* half 1.12) c s))))

;the worker, a drum on its back
(defun worker-body ()
	(hull 2 +hide_coat '(-0.42 0.14 0.125 -0.08 0.07 0.03) '(-0.395 0.17 0.15 -0.105 0.095 0.035)
		'(0.31 0.175 0.155 -0.11 0.105 0.035) '(0.395 0.145 0.125 -0.085 0.07 0.03))
	;its frame, showing under it, and a bumper behind
	(block +hide_steel -0.11 0.11 -0.135 -0.09 -0.36 0.34 0.01)
	(pipe +hide_rubber 0.018 '(-0.13 -0.03 -0.445) '(0.13 -0.03 -0.445))
	(each (lambda (x) (block +hide_steel (- x 0.012) (+ x 0.012) -0.042 -0.018 -0.445 -0.39 0.004)) '(-0.09 0.09))
	;a panel on each flank, a number on it
	(number 0 7 0.186 0.0 0.0 1.0)
	(each (lambda (side)
			(defq put (lambda (skin x0 x1 y0 y1 z0 z1 cut) (if (> side 0) (block skin x0 x1 y0 y1 z0 z1 cut) (block skin (neg x1) (neg x0) y0 y1 z0 z1 cut))))
			(put +hide_pale 0.14 0.186 -0.065 0.055 -0.13 0.13 0.008)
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

(defun worker-head ()
	;a can with its eye in the end of it, a brow, a jaw, and an ear each side
	(drum 2 +hide_coat 0 0 0 '(0.0 -0.075) '(0.07 -0.075 0 0.55) '(0.1 -0.055) '(0.108 0.1 2 0.4) '(0.12 0.1 2 0.55) '(0.124 0.106 2) '(0.124 0.142 2 0.55) '(0.117 0.15 3) '(0.09 0.15 3) '(0.086 0.13 3) '(0.0 0.13))
	(solid-turned solid 24 2 (at3 0 0 0.128) (map (lambda (r) (list (if (= (!) 0) +double_0 (n2d r)) (n2d (- (sqrt (- 0.0225 (* r r))) 0.123)))) '(0.086 0.086 0.074 0.06 0.044 0.026 0.0))
		(hide +hide_eye +wear_flat) :t)
	(hull 2 +hide_coat '(0.02 0.1 0.075 0.075 0.118 0.012) '(0.05 0.115 0.085 0.075 0.136 0.014) '(0.19 0.108 0.08 0.094 0.13 0.012) '(0.215 0.095 0.07 0.1 0.12 0.008))
	(hull 2 +hide_steel '(-0.05 0.05 0.06 -0.135 -0.09 0.01) '(0.0 0.07 0.082 -0.158 -0.1 0.014) '(0.16 0.078 0.092 -0.166 -0.118 0.014) '(0.19 0.06 0.078 -0.156 -0.124 0.01))
	(each (lambda (x) (block +hide_rubber (- x 0.006) (+ x 0.006) -0.152 -0.128 0.17 0.192 0.002)) '(-0.045 -0.015 0.015 0.045))
	(each (lambda (x) (bearing x -0.01 0.0 0.045 0.016)) '(-0.108 0.108))
	(drum 1 +hide_lamp 0.05 0.09 -0.02 '(0.0 0.0) '(0.014 0.0) '(0.014 0.02) '(0.008 0.028) '(0.0 0.028)))

(defun worker-upper ()
	(hull 1 +hide_coat '(-0.125 0.026 0.03 -0.03 0.035 0.01) '(-0.1 0.036 0.04 -0.042 0.05 0.014) '(0.09 0.042 0.046 -0.055 0.068 0.018) '(0.14 0.03 0.034 -0.04 0.05 0.012))
	(block +hide_pale -0.03 0.03 -0.06 0.06 0.05 0.071 0.006)
	(bearing 0.0 0.13 0.0 0.062 0.05)
	(bearing 0.0 -0.15 0.0 0.05 0.046)
	;what the piston is pinned to
	(block +hide_steel -0.016 0.016 0.045 0.08 -0.09 -0.04 0.004)
	(pipe +hide_steel 0.009 '(-0.028 0.06 -0.085) '(0.028 0.06 -0.085))
	;a hose down its side
	(each (lambda (from to) (pipe +hide_rubber 0.007 from to)) '((0.05 0.1 -0.03) (0.058 0.03 -0.045) (0.054 -0.06 -0.04)) '((0.058 0.03 -0.045) (0.054 -0.06 -0.04) (0.044 -0.13 -0.02))))

(defun worker-lower ()
	(hull 1 +hide_steel '(-0.1 0.015 0.015 -0.017 0.017 0.005) '(-0.08 0.02 0.02 -0.024 0.024 0.006) '(0.1 0.03 0.03 -0.036 0.036 0.008) '(0.14 0.03 0.03 -0.03 0.03 0.008))
	;a guard on its shin
	(hull 1 +hide_coat '(-0.085 0.022 0.018 0.022 0.044 0.006) '(-0.06 0.032 0.024 0.024 0.056 0.008) '(0.07 0.038 0.028 0.03 0.064 0.008) '(0.095 0.028 0.02 0.03 0.054 0.006))
	(block +hide_steel -0.014 0.014 0.046 0.074 -0.06 -0.03 0.004)
	(pipe +hide_steel 0.008 '(-0.024 0.06 -0.055) '(0.024 0.06 -0.055))
	;the ball of its ankle
	(ball -0.105))

(defun cup-foot ()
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


;the one on stilts: a narrow hull, a tank along each side, a long neck
(defun stilts-body ()
	(hull 2 +hide_coat '(-0.38 0.06 0.05 -0.05 0.05 0.02) '(-0.34 0.1 0.085 -0.08 0.08 0.03) '(0.28 0.105 0.09 -0.09 0.085 0.03) '(0.37 0.07 0.06 -0.06 0.075 0.02))
	(block +hide_steel -0.05 0.05 -0.112 -0.08 -0.28 0.26 0.01)
	(each (lambda (x) (drum 2 +hide_pale x 0.02 0.0 '(0.0 -0.2) '(0.03 -0.195) '(0.042 -0.18 1 0.55) '(0.042 0.18 1) '(0.03 0.195) '(0.0 0.2))
		(each (lambda (z) (drum 2 +hide_steel x 0.02 z '(0.0 -0.012) '(0.046 -0.012) '(0.046 0.012) '(0.0 0.012))) '(-0.12 0.12))) '(-0.115 0.115))
	(number 3 1 0.159 0.02 0.0 0.75)
	(shaft 0.25 -0.025 -0.34 0.05 0.03)
	(shaft 0.25 -0.025 0.34 0.05 0.03)
	;its neck, two rods and a hose, and its aerials
	(each (lambda (x) (pipe +hide_steel 0.012 (list x 0.05 0.24) (list x 0.27 0.29))) '(-0.03 0.03))
	(pipe +hide_rubber 0.014 '(0.0 0.05 0.22) '(0.0 0.16 0.235))
	(pipe +hide_rubber 0.014 '(0.0 0.16 0.235) '(0.0 0.26 0.27))
	(block +hide_steel -0.045 0.045 0.07 0.1 0.2 0.28 0.006)
	(pipe +hide_rubber 0.004 '(0.05 0.07 -0.32) '(0.07 0.4 -0.38))
	(pipe +hide_rubber 0.004 '(-0.05 0.07 -0.32) '(-0.06 0.28 -0.36))
	(drum 1 +hide_lamp 0.07 0.4 -0.38 '(0.0 -0.01) '(0.01 -0.005) '(0.01 0.005) '(0.0 0.01))
	(each (lambda (z) (block +hide_rubber -0.06 0.06 0.08 0.092 (- z 0.007) (+ z 0.007) 0.002)) '(-0.2 -0.17 -0.14 -0.11)))

(defun stilts-head ()
	;long and narrow, a hood over the eye, a lamp on each side
	(hull 2 +hide_coat '(-0.1 0.04 0.035 -0.03 0.03 0.012) '(-0.06 0.06 0.055 -0.05 0.05 0.018) '(0.09 0.07 0.062 -0.056 0.066 0.018) '(0.11 0.056 0.05 -0.044 0.056 0.012))
	(hood 0.055 0.05 0.185)
	(drum 2 +hide_steel 0 0 0 '(0.0 0.0) '(0.066 0.0) '(0.066 0.128 2 0.55) '(0.058 0.134 3) '(0.055 0.12 3) '(0.0 0.12))
	(eye 0.055 0.117)
	(each (lambda (x) (bearing x 0.0 0.0 0.034 0.012)) '(-0.07 0.07))
	(each (lambda (x) (drum 2 +hide_lamp x -0.03 0.09 '(0.0 0.0) '(0.012 0.0) '(0.012 0.02) '(0.0 0.026))) '(-0.08 0.08)))

(defun stilts-upper () (limb-upper 0.21 -0.21 0.032 0.042 '(0.0 0.0 -0.07)))
(defun stilts-lower () (limb-lower 0.2 -0.2 0.025 0.03 '(0.0 0.1 -0.045)) (ball -0.2))

;the crab: a flat hull under a shell of three plates, and eyes before
(defun crab-body ()
	(hull 2 +hide_steel '(-0.4 0.15 0.17 -0.06 0.03 0.02) '(-0.34 0.21 0.23 -0.07 0.05 0.03) '(0.32 0.21 0.23 -0.07 0.05 0.03) '(0.4 0.14 0.16 -0.055 0.03 0.02))
	(each (lambda ((z0 z1 wide high)) (hull 2 +hide_coat (list z0 (* wide 1.05) (* wide 0.45) 0.03 (- high 0.03) 0.02) (list (+ z0 0.03) (* wide 1.12) (* wide 0.55) 0.035 high 0.025)
			(list (- z1 0.02) (* wide 1.12) (* wide 0.6) 0.035 high 0.025) (list z1 (* wide 1.02) (* wide 0.5) 0.035 (- high 0.015) 0.02)))
		'((-0.37 -0.11 0.2 0.13) (-0.13 0.13 0.215 0.15) (0.11 0.34 0.195 0.125)))
	(each (lambda (x) (block +hide_pale (- x 0.026) (+ x 0.026) -0.042 0.042 0.045 0.155 0.005)) '(-0.216 0.216))
	(number 6 6 0.242 0.0 0.1 0.8)
	(each (lambda (z) (shaft (if (= z 0.0) 0.4 0.36) -0.015 z 0.055 0.15)) '(-0.36 0.0 0.36))
	;vents down its back, and a whip
	(each (lambda (z) (block +hide_rubber -0.05 0.05 0.14 0.158 (- z 0.008) (+ z 0.008) 0.002)) '(-0.06 -0.03 0.0 0.03 0.06))
	(pipe +hide_rubber 0.004 '(-0.1 0.11 -0.3) '(-0.14 0.36 -0.36))
	(drum 1 +hide_lamp -0.14 0.36 -0.36 '(0.0 -0.01) '(0.01 -0.005) '(0.01 0.005) '(0.0 0.01)))

(defun crab-head ()
	;a wide low one, an eye in the middle, a stalk each side with a lamp
	(hull 2 +hide_coat '(-0.04 0.12 0.11 -0.03 0.035 0.015) '(0.0 0.135 0.125 -0.04 0.05 0.018) '(0.07 0.125 0.11 -0.035 0.045 0.018) '(0.095 0.1 0.09 -0.025 0.035 0.012))
	(drum 2 +hide_steel 0 0.0 0 '(0.0 0.05) '(0.048 0.05) '(0.048 0.1 2 0.55) '(0.042 0.106 3) '(0.039 0.096 3) '(0.0 0.096))
	(eye 0.039 0.094)
	(each (lambda (x)
			(pipe +hide_steel 0.008 (list x 0.03 0.04) (list (* x 1.1) 0.1 0.06))
			(drum 2 +hide_rubber (* x 1.1) 0.1 0.06 '(0.0 -0.022) '(0.02 -0.018) '(0.022 0.014) '(0.0 0.014))
			(drum 2 +hide_lamp (* x 1.1) 0.1 0.06 '(0.0 0.01) '(0.016 0.01) '(0.014 0.02) '(0.0 0.024))) '(-0.095 0.095)))

(defun crab-upper () (limb-upper 0.1 -0.1 0.036 0.045 '(0.0 0.02 -0.075)))
(defun crab-lower () (limb-lower 0.1 -0.1 0.028 0.036 '(0.0 0.03 -0.055)) (ball -0.1))

;the bruiser: a deep hull, great shoulders with stripes, two stacks, rivets
(defun rivets (x y z0 z1 many)
	; (rivets x y z0 z1 many)
	;a row along, on both sides
	(times many
		(defq z (+ z0 (/ (* (- z1 z0) (n2q (!))) (n2q (dec many)))))
		(each (lambda (side) (drum 0 +hide_steel (* side x) y z '(0.0 -0.006) '(0.012 -0.006) '(0.012 0.004) '(0.007 0.008) '(0.0 0.008))) '(1.0 -1.0))))

(defun bruiser-body ()
	(hull 2 +hide_coat '(-0.45 0.2 0.18 -0.12 0.14 0.04) '(-0.4 0.26 0.24 -0.18 0.19 0.05) '(0.25 0.27 0.25 -0.18 0.21 0.05) '(0.36 0.2 0.2 -0.1 0.18 0.04))
	(block +hide_steel -0.2 0.2 -0.2 -0.16 -0.36 0.28 0.015)
	;its shoulders, out over its front legs, and its haunches
	(each (lambda (side)
			(hull 2 +hide_coat (list 0.09 0.07 0.05 0.04 0.22 0.03 (* side 0.35)) (list 0.13 0.1 0.075 0.03 0.265 0.04 (* side 0.345)) (list 0.42 0.1 0.075 0.03 0.265 0.04 (* side 0.345)) (list 0.465 0.07 0.05 0.05 0.22 0.03 (* side 0.35)))
			(hull 2 +hide_stripe (list 0.2 0.103 0.078 0.027 0.268 0.04 (* side 0.345)) (list 0.35 0.103 0.078 0.027 0.268 0.04 (* side 0.345)))
			(hull 2 +hide_steel (list -0.44 0.03 0.03 -0.1 0.05 0.015 (* side 0.29)) (list -0.42 0.045 0.045 -0.11 0.06 0.02 (* side 0.285)) (list -0.26 0.045 0.045 -0.11 0.06 0.02 (* side 0.285)) (list -0.24 0.03 0.03 -0.1 0.05 0.015 (* side 0.29)))
			;a stack behind each shoulder, burnt at its end
			(drum 1 +hide_steel (* side 0.17) 0.0 -0.26 '(0.0 0.17) '(0.032 0.17) '(0.032 0.33 2 0.5) '(0.038 0.33) '(0.038 0.37 3) '(0.026 0.37 3) '(0.026 0.3 3) '(0.0 0.3)))
		'(1.0 -1.0))
	(rivets 0.2485 0.13 -0.36 0.04 8)
	(rivets 0.266 -0.13 -0.2 0.2 8)
	(each (lambda (x) (block +hide_pale (- x 0.026) (+ x 0.026) -0.085 0.085 -0.15 0.05 0.006)) '(-0.244 0.244))
	(number 9 0 0.27 0.0 -0.05 1.7)
	;the rubber of its neck
	(drum 2 +hide_rubber 0 0.115 0 '(0.0 0.33) '(0.05 0.33) '(0.056 0.35) '(0.05 0.365) '(0.056 0.38) '(0.05 0.395) '(0.056 0.41) '(0.0 0.42))
	(shaft 0.42 -0.11 -0.34 0.09 0.2)
	(shaft 0.42 -0.11 0.34 0.09 0.15)
	(block +hide_rubber -0.12 0.12 0.18 0.215 -0.2 -0.02 0.01)
	(each (lambda (x) (block +hide_steel (- x 0.008) (+ x 0.008) 0.2 0.225 -0.19 -0.03 0.003)) '(-0.08 -0.04 0.0 0.04 0.08)))

(defun bruiser-head ()
	;small, sunk between them: a helmet, a dark slot, two lamps in it, a jaw
	(hull 2 +hide_coat '(-0.06 0.08 0.06 -0.04 0.06 0.02) '(0.0 0.1 0.08 -0.03 0.085 0.025) '(0.13 0.1 0.075 0.015 0.08 0.022) '(0.17 0.085 0.06 0.02 0.06 0.015))
	(block +hide_rubber -0.085 0.085 -0.03 0.025 0.02 0.14 0.006)
	(each (lambda (x) (drum 2 +hide_lamp x 0.0 0.13 '(0.0 0.0) '(0.018 0.0) '(0.018 0.016) '(0.01 0.022) '(0.0 0.022))) '(-0.045 0.045))
	(hull 2 +hide_steel '(-0.02 0.07 0.08 -0.09 -0.03 0.012) '(0.03 0.09 0.1 -0.1 -0.025 0.018) '(0.15 0.085 0.095 -0.1 -0.03 0.018) '(0.18 0.065 0.075 -0.085 -0.04 0.012))
	(rivets 0.098 -0.06 0.04 0.14 3))

(defun bruiser-upper () (limb-upper 0.13 -0.13 0.072 0.1 '(0.0 0.04 -0.135)))
(defun bruiser-lower () (limb-lower 0.12 -0.12 0.06 0.078 '(0.0 0.03 -0.105)) (ball -0.12))
(defun bruiser-foot ()
	(drum 1 +hide_rubber 0 0 0 '(0.0 -0.07) '(0.088 -0.07) '(0.098 -0.06) '(0.098 -0.045) (list 0.09 -0.042 +hide_steel +wear_edge) (list 0.075 -0.02 +hide_steel)
		(list 0.045 0.0 +hide_steel +wear_edge) '(0.036 0.0) '(0.029 -0.014) '(0.017 -0.028) '(0.0 -0.033)))

;the roller: a hull like a boat, a bar over it, a pod with its eye
(defun roller-body ()
	(hull 2 +hide_coat '(-0.35 0.09 0.13 -0.02 0.08 0.025) '(-0.31 0.12 0.17 -0.055 0.1 0.03) '(0.2 0.12 0.175 -0.065 0.1 0.03) '(0.36 0.05 0.1 0.0 0.075 0.02))
	(block +hide_steel -0.09 0.09 -0.08 -0.05 -0.26 0.2 0.01)
	(hull 2 +hide_pale '(-0.3 0.1 0.08 0.09 0.125 0.012) '(-0.27 0.115 0.09 0.09 0.14 0.016) '(-0.06 0.115 0.09 0.09 0.14 0.016) '(-0.03 0.1 0.08 0.09 0.125 0.012))
	(number 0 4 0.172 0.045 -0.05 0.8)
	(shaft 0.31 -0.03 -0.22 0.05 0.1)
	(shaft 0.31 -0.03 0.22 0.05 0.1)
	;the bar, and what turns the pod
	(each (lambda (x) (pipe +hide_steel 0.012 (list x 0.08 -0.08) (list x 0.25 -0.03)) (pipe +hide_steel 0.012 (list x 0.25 -0.03) (list x 0.09 -0.26))) '(-0.13 0.13))
	(pipe +hide_steel 0.012 '(-0.13 0.25 -0.03) '(0.13 0.25 -0.03))
	;what its gun stands on, on the bar
	(block +hide_steel -0.07 0.07 0.243 0.262 -0.095 0.035 0.006)
	(pipe +hide_steel 0.01 '(0.0 0.25 -0.08) '(0.0 0.12 -0.14))
	(drum 1 +hide_steel 0 0 0.14 '(0.0 0.08) '(0.07 0.08) '(0.07 0.1) '(0.05 0.11 3) '(0.05 0.13 3) '(0.0 0.13))
	(each (lambda (x) (drum 2 +hide_lamp x 0.05 0.33 '(0.0 0.0) '(0.014 0.0) '(0.014 0.018) '(0.0 0.024))) '(-0.07 0.07)))

(defun roller-head ()
	(hull 2 +hide_coat '(-0.12 0.05 0.045 -0.03 0.035 0.015) '(-0.08 0.085 0.075 -0.05 0.06 0.022) '(0.07 0.092 0.08 -0.055 0.065 0.022) '(0.11 0.08 0.07 -0.045 0.055 0.018))
	(drum 2 +hide_steel 0 0 0 '(0.0 0.05) '(0.06 0.05) '(0.06 0.13 2 0.55) '(0.052 0.136 3) '(0.05 0.122 3) '(0.0 0.122))
	(eye 0.05 0.12)
	(each (lambda (x) (bearing x 0.0 -0.02 0.036 0.012)) '(-0.092 0.092)))

(defun roller-upper () (limb-upper 0.1 -0.1 0.036 0.045 '(0.0 0.02 -0.08)))
(defun roller-lower () (limb-lower 0.09 -0.11 0.028 0.036 '(0.0 0.03 -0.06)) (pipe +hide_steel 0.02 '(-0.03 -0.11 0.0) '(0.03 -0.11 0.0)))
(defun roller-foot () (wheel 0.13 0.036))

;the tracker: a hull between its tracks, a deck, and a mast at its side with an eye
(defun tracker-body ()
	(hull 2 +hide_coat '(-0.42 0.16 0.16 -0.05 0.06 0.03) '(-0.37 0.19 0.19 -0.085 0.085 0.035) '(0.32 0.19 0.19 -0.085 0.085 0.035) '(0.42 0.17 0.15 -0.02 0.05 0.025))
	(block +hide_pale -0.15 0.15 0.08 0.15 -0.33 0.08 0.015)
	(block +hide_stripe -0.17 0.17 -0.03 0.03 -0.432 -0.4 0.006)
	(number 8 8 0.192 0.0 -0.2 1.0)
	(each (lambda (z) (shaft 0.31 -0.04 z 0.04 0.15)) '(-0.36 0.07 0.36))
	;its mast, stayed, and a hose up it
	(pipe +hide_steel 0.022 '(-0.155 0.08 0.2) '(-0.155 0.39 0.2))
	(pipe +hide_steel 0.009 '(-0.1 0.08 0.27) '(-0.155 0.32 0.2))
	(pipe +hide_steel 0.009 '(-0.16 0.08 0.06) '(-0.155 0.32 0.2))
	(pipe +hide_rubber 0.008 '(-0.125 0.08 0.21) '(-0.125 0.38 0.205))
	;a box each side of its deck, a strap round each
	(each (lambda (x)
			(block +hide_coat (- x 0.022) (+ x 0.022) 0.145 0.185 -0.05 0.07 0.006)
			(block +hide_steel (- x 0.024) (+ x 0.024) 0.145 0.188 0.0 0.012 0.002)) '(-0.125 0.125)))

(defun tracker-head ()
	;a box of an eye, a lamp beside it
	(hull 2 +hide_coat '(-0.07 0.075 0.075 -0.035 0.04 0.012) '(-0.05 0.09 0.09 -0.048 0.052 0.016) '(0.06 0.09 0.09 -0.048 0.052 0.016) '(0.075 0.08 0.08 -0.04 0.044 0.012))
	(drum 2 +hide_steel 0 0 0 '(0.0 0.05) '(0.045 0.05) '(0.045 0.11 2 0.55) '(0.039 0.116 3) '(0.037 0.102 3) '(0.0 0.102))
	(eye 0.037 0.1)
	(each (lambda (x) (drum 2 +hide_lamp x 0.0 0.07 '(0.0 0.0) '(0.014 0.0) '(0.014 0.016) '(0.0 0.02))) '(-0.066 0.066)))

;legs that are forks, a plate on each side of a wheel, so far out, that goes between
;them however low it stands: nothing is across from the one to the other but over the
;wheel, what they hang by, and in it, its axle
(defun fork-upper (out)
	; (fork-upper out)
	(pipe +hide_steel 0.026 (list (neg out) 0.075 0.0) (list out 0.075 0.0))
	(each (lambda (side)
			(defq x (* side out))
			(block +hide_coat (- x 0.008) (+ x 0.008) -0.1 0.105 -0.032 0.032 0.006)
			(bearing x 0.075 0.0 0.036 0.011)
			(bearing (* side (- out 0.006)) -0.085 0.0 0.034 0.014))
		'(1.0 -1.0))
	(pin (- out 0.009) 0.03 -0.075 +hide_steel))
(defun fork-lower (out)
	; (fork-lower out)
	;of an upper part that is so far out
	(defq own (- out 0.017))
	(pipe +hide_steel 0.014 (list (neg own) -0.08 0.0) (list own -0.08 0.0))
	(each (lambda (side)
			(defq x (* side own))
			(block +hide_pale (- x 0.006) (+ x 0.006) -0.105 0.1 -0.028 0.028 0.005)
			(bearing x -0.08 0.0 0.026 0.009))
		'(1.0 -1.0))
	(pin (- out 0.009) 0.02 -0.06 +hide_steel))
(defun tracker-upper () (fork-upper 0.084))
(defun tracker-lower () (fork-lower 0.084))
;as much less than it is met by as its track is thick
(defun tracker-foot () (wheel 0.1 0.045))
(defun tracker-link ()
	;a steel shoe, a pin at its end, a rubber pad out to the ground
	(block +hide_steel -0.055 0.055 -0.008 0.007 -0.03 0.03 0.003)
	(pipe +hide_steel 0.008 '(-0.058 0.0 0.034) '(0.058 0.0 0.034))
	(block +hide_rubber -0.05 0.05 0.006 0.018 -0.016 0.016 0.003))

(defun launcher-body ()
	;the launcher: the tracker's hull with a glacis, a deck out over its tracks and
	;a guard along each, a plate for each box to turn on, a blast shield behind them
	(hull 2 +hide_coat '(-0.42 0.16 0.16 -0.05 0.06 0.03) '(-0.37 0.19 0.19 -0.085 0.085 0.035) '(0.3 0.19 0.19 -0.085 0.095 0.035) '(0.44 0.17 0.15 -0.07 -0.02 0.02))
	(hull 2 +hide_coat '(-0.43 0.27 0.26 0.09 0.125 0.012) '(-0.4 0.3 0.29 0.09 0.135 0.014) '(0.12 0.3 0.29 0.09 0.135 0.014) '(0.17 0.25 0.24 0.09 0.115 0.01))
	(each (lambda (x)
			(block +hide_pale (- x 0.078) (+ x 0.078) 0.097 0.111 -0.42 0.36 0.004)
			(block +hide_stripe (- x 0.079) (+ x 0.079) 0.096 0.112 0.36 0.415 0.004)
			(each (lambda (z) (block +hide_steel (- x 0.02) (+ x 0.02) 0.109 0.12 (- z 0.03) (+ z 0.03) 0.003)) '(0.22 0.3)))
		'(-0.31 0.31))
	(each (lambda (x) (drum 1 +hide_steel x 0.0 -0.1 '(0.0 0.13) '(0.108 0.13) '(0.108 0.14) '(0.1 0.143) '(0.0 0.143))) '(-0.18 0.18))
	(block +hide_steel -0.29 0.29 0.13 0.19 -0.415 -0.4 0.004)
	(each (lambda (x) (block +hide_rubber (- x 0.03) (+ x 0.03) 0.132 0.142 0.05 0.11 0.004)) '(-0.2 -0.1 0.1 0.2))
	(drum 1 +hide_steel 0 0 0.32 '(0.0 0.07) '(0.055 0.07) '(0.05 0.12) '(0.0 0.12))
	(number 4 0 0.192 0.0 -0.2 1.0)
	(each (lambda (z) (shaft 0.31 -0.04 z 0.04 0.15)) '(-0.36 0.07 0.36))
	(pipe +hide_rubber 0.004 '(0.24 0.12 -0.38) '(0.26 0.42 -0.43)))

(defun launcher-head ()
	;a low cupola, slots about it, its eye before, a lamp each side
	(hull 2 +hide_coat '(-0.08 0.05 0.04 -0.04 0.02 0.012) '(-0.04 0.085 0.07 -0.045 0.035 0.018) '(0.05 0.085 0.07 -0.045 0.035 0.018) '(0.08 0.06 0.05 -0.04 0.025 0.012))
	(block +hide_rubber -0.088 0.088 0.0 0.012 -0.03 0.04 0.002)
	(drum 2 +hide_steel 0 0 0 '(0.0 0.05) '(0.045 0.05) '(0.045 0.11 2 0.55) '(0.039 0.116 3) '(0.037 0.102 3) '(0.0 0.102))
	(eye 0.037 0.1)
	(each (lambda (x) (drum 2 +hide_lamp x -0.01 0.06 '(0.0 0.0) '(0.012 0.0) '(0.012 0.022) '(0.0 0.026))) '(-0.062 0.062)))

(defun trike-body ()
	;the trike: a hull low before and up behind, a nose to it, an arm each side of
	;the wheel behind and of the one before, ribs on its sides, and a plate for a gun
	(hull 2 +hide_coat '(-0.27 0.1 0.085 -0.05 0.065 0.02) '(-0.21 0.13 0.115 -0.075 0.08 0.03) '(0.14 0.13 0.11 -0.075 0.08 0.03) '(0.24 0.09 0.075 -0.055 0.045 0.02) '(0.38 0.05 0.045 -0.04 0.01 0.012))
	(hull 2 +hide_stripe '(-0.17 0.132 0.117 -0.073 0.082 0.03) '(-0.13 0.132 0.117 -0.073 0.082 0.03))
	(block +hide_steel -0.08 0.08 -0.095 -0.065 -0.22 0.16 0.01)
	(each (lambda (side)
			(each (lambda (z)
					(block +hide_pale (- (* side 0.125) 0.016) (+ (* side 0.125) 0.016) -0.042 0.012 (- z 0.15) (+ z 0.15) 0.006)
					(bearing (* side 0.125) -0.015 (* z (/ 0.46 0.35)) 0.036 0.024)) '(-0.35 0.35))
			(each (lambda (z) (block +hide_rubber (- (* side 0.128) 0.01) (+ (* side 0.128) 0.01) -0.03 0.035 (- z 0.007) (+ z 0.007) 0.003)) '(-0.12 -0.095 -0.07))
			(drum 2 +hide_lamp (* side 0.055) -0.004 0.29 '(0.0 0.0) '(0.018 0.0) '(0.018 0.03) '(0.0 0.038)))
		'(1.0 -1.0))
	(each (lambda (from to) (pipe +hide_steel 0.024 from to)) '((-0.125 -0.015 -0.46) (-0.125 -0.015 0.46)) '((0.125 -0.015 -0.46) (0.125 -0.015 0.46)))
	;its nose is narrower than they are apart: what they turn on goes through it
	(pipe +hide_steel 0.026 '(-0.125 -0.015 0.225) '(0.125 -0.015 0.225))
	(each (# (bearing %0 -0.015 0.225 0.04 0.026)) '(-0.125 0.125))
	(shaft 0.38 -0.015 0.0 0.045 0.06)
	(number 1 2 0.133 0.0 0.12 0.7)
	(block +hide_steel -0.075 0.075 0.076 0.1 -0.13 0.03 0.006)
	(drum 1 +hide_steel 0 0 0.255 '(0.0 0.02) '(0.05 0.02) '(0.05 0.084) '(0.04 0.092) '(0.0 0.092))
	(pipe +hide_rubber 0.004 '(-0.08 0.07 -0.22) '(-0.11 0.42 -0.3)))

(defun trike-head ()
	;a small round pod, an eye with a hood, a lamp at each side
	(hull 2 +hide_coat '(-0.09 0.045 0.04 -0.035 0.035 0.014) '(-0.05 0.075 0.065 -0.048 0.05 0.022) '(0.045 0.078 0.068 -0.05 0.054 0.022) '(0.065 0.066 0.058 -0.042 0.048 0.014))
	(hood 0.044 0.01 0.12)
	(drum 2 +hide_steel 0 0 0 '(0.0 0.04) '(0.052 0.04) '(0.052 0.092 2 0.55) '(0.046 0.098 3) '(0.044 0.084 3) '(0.0 0.084))
	(eye 0.044 0.082)
	(each (lambda (x) (bearing x 0.0 -0.01 0.028 0.012)) '(-0.078 0.078)))

(defun trike-foot () (wheel 0.17 0.055))

(defun brawler-body ()
	;the brawler, after Armour's, hunched over its legs: a deep hull, a brow over its
	;head, a plate at each shoulder, a grille between two stacks, and the hips under it
	(hull 2 +hide_coat '(-0.325 0.13 0.117 -0.065 0.156 0.039) '(-0.234 0.2015 0.182 -0.117 0.2145 0.052) '(0.104 0.221 0.1885 -0.13 0.221 0.0585) '(0.26 0.182 0.156 -0.091 0.195 0.0455) '(0.338 0.13 0.117 -0.052 0.143 0.026))
	(hull 2 +hide_pale '(0.156 0.169 0.143 0.169 0.2236 0.0182) '(0.286 0.169 0.143 0.1495 0.2145 0.0182) '(0.429 0.13 0.104 0.117 0.1625 0.013))
	(each (lambda (side)
			(drum 0 +hide_steel (* side 0.234) 0.065 0.052 (list 0.0 -0.039) (list 0.1495 -0.039) (list 0.1495 0.0156 +hide_steel +wear_edge) (list 0.0 0.0156))
			(drum 1 +hide_steel (* side 0.1235) 0.0 -0.26 '(0.0 0.13) '(0.0338 0.13) '(0.0338 0.286 2 0.5) '(0.0403 0.286) '(0.0403 0.338 3) '(0.0286 0.338 3) '(0.0286 0.26 3) '(0.0 0.26)))
		'(1.0 -1.0))
	(block +hide_stripe -0.156 0.156 0.0 0.052 -0.3406 -0.3055 0.0065)
	(each (lambda (y) (block +hide_rubber -0.104 0.104 y (+ y 0.0182) -0.3406 -0.299 0.0039)) '(0.078 0.1105 0.143))
	(number 2 7 0.1976 0.039 -0.1885 0.845)
	(drum 1 +hide_steel 0 0 0 '(0.0 -0.208) '(0.1105 -0.208) '(0.117 -0.195) '(0.117 -0.156) '(0.0 -0.156))
	(hull 2 +hide_steel '(-0.169 0.065 0.078 -0.2795 -0.195 0.0182) '(-0.052 0.0975 0.1105 -0.3055 -0.169 0.026) '(0.078 0.0975 0.1105 -0.3055 -0.169 0.026) '(0.169 0.065 0.078 -0.2795 -0.195 0.0182))
	(pipe +hide_steel 0.0442 '(-0.117 -0.208 0.0) '(0.117 -0.208 0.0)))

(defun brawler-head ()
	;its jaw out before it, the eye in a cage, a lamp each side
	(hull 2 +hide_coat '(-0.078 0.078 0.065 -0.078 0.065 0.0208) '(0.0 0.117 0.0975 -0.091 0.0845 0.0286) '(0.091 0.1105 0.091 -0.0845 0.0715 0.026) '(0.13 0.078 0.065 -0.065 0.039 0.0182))
	(drum 2 +hide_steel 0 0 0 '(0.0 0.078) '(0.078 0.078) '(0.078 0.1586 2 0.55) '(0.0689 0.1664 3) '(0.065 0.1456 3) '(0.0 0.1456))
	(eye 0.065 0.1404)
	(hull 2 +hide_steel '(0.03 0.1 0.115 -0.13 -0.07 0.016) '(0.155 0.095 0.11 -0.135 -0.08 0.018) '(0.195 0.07 0.085 -0.125 -0.085 0.013))
	(each (lambda (x) (drum 2 +hide_lamp x 0.026 0.091 '(0.0 0.0) '(0.0169 0.0) '(0.0169 0.0312) '(0.0 0.039))) '(-0.0962 0.0962)))

(defun brawler-upper () (limb-upper 0.195 -0.195 0.072 0.09 '(0.0 0.04 -0.133)))
(defun brawler-lower () (limb-lower 0.195 -0.195 0.056 0.072 '(0.0 0.08 -0.106)) (ball -0.195))
(defun brawler-foot ()
	;broad and flat, for how heavy it is
	(hull 2 +hide_rubber '(-0.195 0.104 0.0975 -0.078 -0.0585 0.0052) '(-0.13 0.1495 0.143 -0.078 -0.0546 0.0052) '(0.13 0.156 0.1495 -0.078 -0.0546 0.0052) '(0.221 0.1365 0.13 -0.078 -0.0585 0.0052))
	(hull 2 +hide_coat '(-0.169 0.065 0.052 -0.0598 -0.0442 0.0052) '(-0.078 0.117 0.078 -0.0598 -0.0208 0.013) '(0.078 0.117 0.078 -0.0598 -0.0208 0.013) '(0.156 0.091 0.065 -0.0598 -0.0442 0.0052))
	(each (lambda (x) (hull 2 +hide_steel (list 0.104 0.0312 0.026 -0.065 -0.0338 0.0078 x) (list 0.195 0.0286 0.0221 -0.0676 -0.039 0.0065 x) (list 0.2665 0.0117 0.0091 -0.0754 -0.0598 0.0026 x))) '(-0.0975 0.0 0.0975))
	(drum 1 +hide_steel 0 0 0 '(0.0 -0.0585) '(0.078 -0.0585) '(0.062 -0.022) (list 0.042 0.0 +hide_steel +wear_edge) '(0.033 0.0) '(0.029 -0.014) '(0.017 -0.028) '(0.0 -0.033)))

(defun half-body ()
	;the half track, a lorry: a bonnet with a grille and lamps, a cab with a dark
	;screen, and a bed with sides for its gun
	(hull 2 +hide_coat '(-0.46 0.13 0.14 -0.05 0.07 0.02) '(-0.42 0.16 0.17 -0.075 0.08 0.03) '(0.18 0.16 0.17 -0.075 0.08 0.03) '(0.43 0.12 0.13 -0.05 0.07 0.02))
	(hull 2 +hide_coat '(0.17 0.12 0.11 0.06 0.145 0.02) '(0.38 0.11 0.1 0.06 0.125 0.02) '(0.44 0.1 0.09 0.05 0.1 0.015))
	(hull 2 +hide_coat '(-0.01 0.18 0.16 0.07 0.265 0.02) '(0.02 0.19 0.17 0.07 0.275 0.025) '(0.13 0.19 0.165 0.07 0.27 0.025) '(0.19 0.18 0.13 0.07 0.16 0.02))
	(hull 2 +hide_rubber '(0.145 0.14 0.13 0.18 0.25 0.01) '(0.174 0.145 0.13 0.17 0.215 0.01))
	(each (lambda (x)
			(block +hide_rubber (- (* x 0.184) 0.008) (+ (* x 0.184) 0.004) 0.17 0.235 0.04 0.11 0.003)
			(drum 2 +hide_lamp (* x 0.085) 0.07 0.425 '(0.0 0.0) '(0.02 0.0) '(0.02 0.022) '(0.0 0.03))
			;the sides of its bed, and a stripe at each end
			(block +hide_coat (- (* x 0.245) 0.008) (+ (* x 0.245) 0.008) 0.085 0.155 -0.46 -0.03 0.004)
			(block +hide_stripe (- (* x 0.245) 0.01) (+ (* x 0.245) 0.01) 0.09 0.15 -0.455 -0.415 0.004))
		'(1.0 -1.0))
	(each (lambda (y) (block +hide_rubber -0.06 0.06 y (+ y 0.01) 0.425 0.445 0.002)) '(0.0 0.022 0.044))
	(pipe +hide_steel 0.014 '(-0.15 -0.02 0.45) '(0.15 -0.02 0.45))
	(block +hide_steel -0.24 0.24 0.08 0.1 -0.46 -0.02 0.005)
	(drum 1 +hide_steel 0 0 -0.23 '(0.0 0.095) '(0.105 0.095) '(0.1 0.115) '(0.06 0.13) '(0.06 0.2) '(0.095 0.215) '(0.095 0.226) '(0.0 0.226))
	(block +hide_steel -0.05 0.05 0.1 0.14 -0.455 -0.385 0.006)
	(number 5 1 0.255 0.12 -0.22 0.65)
	;two rails under it, and an axle through them at each end
	(each (lambda (x) (block +hide_steel (- x 0.022) (+ x 0.022) -0.085 -0.002 -0.42 0.48 0.006)) '(-0.095 0.095))
	(each (lambda (z) (shaft 0.31 -0.04 z 0.04 -0.01)) '(-0.38 0.01 0.44))
	(pipe +hide_rubber 0.004 '(-0.15 0.25 0.05) '(-0.18 0.56 -0.02)))

(defun half-head ()
	;a turning lamp of an eye, on the bonnet, under what its gun shoots over
	(drum 1 +hide_steel 0 0 0 '(0.0 -0.065) '(0.05 -0.065) '(0.045 -0.02) '(0.0 -0.02))
	(hull 2 +hide_coat '(-0.07 0.05 0.045 -0.03 0.035 0.012) '(-0.04 0.075 0.068 -0.04 0.048 0.018) '(0.05 0.075 0.068 -0.04 0.048 0.018) '(0.07 0.06 0.055 -0.035 0.04 0.012))
	(drum 2 +hide_steel 0 0 0 '(0.0 0.05) '(0.045 0.05) '(0.045 0.1 2 0.55) '(0.039 0.106 3) '(0.037 0.092 3) '(0.0 0.092))
	(eye 0.037 0.09))

(defun half-tyre () (wheel 0.13 0.05))

(defun buggy-body ()
	;the buggy: a shallow hull, up at its nose, a cage over that, its engine bare
	;behind with a pipe each side, and lamps and a bar before
	(hull 2 +hide_coat '(-0.4 0.12 0.14 -0.02 0.05 0.02) '(-0.34 0.17 0.19 -0.07 0.065 0.03) '(0.24 0.17 0.19 -0.07 0.07 0.03) '(0.44 0.09 0.11 0.0 0.045 0.018))
	(hull 2 +hide_stripe '(-0.1 0.172 0.192 -0.068 0.072 0.03) '(-0.04 0.172 0.192 -0.068 0.072 0.03))
	(block +hide_steel -0.12 0.12 -0.095 -0.06 -0.3 0.26 0.01)
	(number 6 6 0.186 0.0 0.08 0.75)
	;two rails under it, out past its ends, and an axle through them at each end
	(each (lambda (x) (block +hide_steel (- x 0.022) (+ x 0.022) -0.068 0.012 -0.445 0.445 0.006)) '(-0.1 0.1))
	(each (lambda (z) (shaft 0.36 -0.035 z 0.04 -0.01)) '(-0.4 0.0 0.4))
	;its cage, a plate on that for a gun
	(each (lambda (x)
			(pipe +hide_steel 0.013 (list (* x 0.15) 0.05 0.2) (list (* x 0.12) 0.25 0.07))
			(pipe +hide_steel 0.013 (list (* x 0.12) 0.25 0.07) (list (* x 0.12) 0.25 -0.18))
			(pipe +hide_steel 0.013 (list (* x 0.12) 0.25 -0.18) (list (* x 0.15) 0.05 -0.35))
			(pipe +hide_steel 0.01 (list (* x 0.12) 0.25 -0.18) (list (* x 0.15) 0.05 -0.02))
			(drum 2 +hide_steel (* x 0.11) 0.08 -0.36 '(0.0 -0.09 3) '(0.018 -0.09 3) '(0.022 -0.08 3) '(0.022 -0.02 2 0.5) '(0.016 0.0) '(0.016 0.12) '(0.0 0.12))
			(drum 2 +hide_lamp (* x 0.075) 0.055 0.4 '(0.0 0.0) '(0.02 0.0) '(0.02 0.022) '(0.0 0.03)))
		'(1.0 -1.0))
	(each (lambda (z) (pipe +hide_steel 0.013 (list -0.12 0.25 z) (list 0.12 0.25 z))) '(0.07 0.0 -0.1 -0.18))
	(block +hide_steel -0.09 0.09 0.253 0.272 -0.13 0.03 0.006)
	(pipe +hide_steel 0.014 '(-0.13 0.0 0.45) '(0.13 0.0 0.45))
	;its engine, ribbed
	(block +hide_steel -0.08 0.08 0.05 0.13 -0.32 -0.16 0.01)
	(each (lambda (z) (block +hide_rubber -0.09 0.09 0.07 0.145 (- z 0.008) (+ z 0.008) 0.003)) '(-0.29 -0.26 -0.22 -0.19))
	(pipe +hide_rubber 0.004 '(-0.16 0.06 -0.3) '(-0.19 0.5 -0.38)))

(defun buggy-head ()
	;a visor under the cage, the eye in it
	(hull 2 +hide_coat '(-0.09 0.05 0.04 -0.04 0.04 0.014) '(-0.05 0.078 0.066 -0.048 0.055 0.02) '(0.05 0.082 0.07 -0.05 0.06 0.02) '(0.08 0.07 0.06 -0.04 0.05 0.016))
	(drum 2 +hide_steel 0 0 0 '(0.0 0.05) '(0.052 0.05) '(0.052 0.108 2 0.55) '(0.046 0.114 3) '(0.044 0.1 3) '(0.0 0.1))
	(eye 0.044 0.098)
	(each (lambda (x) (bearing x 0.0 -0.01 0.03 0.012)) '(-0.082 0.082)))

(defun buggy-upper () (fork-upper 0.106))
(defun buggy-lower () (fork-lower 0.106))
(defun buggy-foot () (wheel 0.16 0.074))

(defun hound-body ()
	;the hound: a narrow waist, a deep chest, plates along its spine, a neck, a tail,
	;and a saddle across its back for its guns
	(hull 2 +hide_coat '(-0.41 0.045 0.04 -0.03 0.045 0.014) '(-0.33 0.082 0.072 -0.062 0.066 0.024) '(-0.12 0.07 0.066 -0.045 0.066 0.022) '(0.08 0.1 0.09 -0.085 0.08 0.03) '(0.26 0.108 0.095 -0.105 0.085 0.034) '(0.38 0.065 0.06 -0.06 0.065 0.02))
	(hull 2 +hide_pale '(0.1 0.06 0.05 -0.112 -0.07 0.012) '(0.26 0.07 0.058 -0.122 -0.08 0.016) '(0.36 0.04 0.034 -0.075 -0.045 0.01))
	(each (lambda (z) (block +hide_pale -0.028 0.028 0.055 0.082 (- z 0.022) (+ z 0.022) 0.005)) '(-0.345 -0.145 0.12 0.18 0.24))
	(shaft 0.26 -0.015 -0.34 0.045 0.05)
	(shaft 0.26 -0.015 0.34 0.045 0.05)
	(each (lambda (x) (bearing x -0.02 -0.12 0.03 0.008)) '(-0.072 0.072))
	;its saddle
	(block +hide_steel -0.215 0.215 0.084 0.107 -0.09 0.05 0.006)
	(block +hide_steel -0.05 0.05 0.05 0.09 -0.07 0.03 0.006)
	;its neck, two rods and a hose
	(each (lambda (x) (pipe +hide_steel 0.013 (list x 0.05 0.31) (list x 0.1 0.43))) '(-0.03 0.03))
	(pipe +hide_rubber 0.016 '(0.0 0.03 0.33) '(0.0 0.085 0.43))
	(block +hide_steel -0.045 0.045 0.05 0.08 0.28 0.34 0.006)
	;its tail
	(pipe +hide_steel 0.011 '(0.0 0.02 -0.4) '(0.0 0.07 -0.48))
	(pipe +hide_rubber 0.006 '(0.0 0.07 -0.48) '(0.0 0.23 -0.56))
	(number 1 3 0.109 -0.005 0.19 0.75))

(defun hound-head ()
	;a long head, its ears up and back, its jaw under it, the eye in the end of it
	(hull 2 +hide_coat '(-0.04 0.042 0.036 -0.035 0.035 0.012) '(0.0 0.06 0.052 -0.046 0.05 0.018) '(0.09 0.056 0.05 -0.042 0.048 0.016) '(0.14 0.052 0.046 -0.036 0.046 0.012))
	(hull 2 +hide_steel '(0.0 0.03 0.034 -0.064 -0.04 0.006) '(0.11 0.032 0.036 -0.062 -0.038 0.006) '(0.15 0.022 0.026 -0.055 -0.038 0.005))
	(each (lambda (side)
			(hull 1 +hide_pale (list 0.036 0.011 0.011 -0.03 0.022 0.004 (* side 0.038)) (list 0.075 0.01 0.01 -0.045 0.008 0.004 (* side 0.045)) (list 0.13 0.004 0.004 -0.066 -0.04 0.0015 (* side 0.05))))
		'(1.0 -1.0))
	(hood 0.04 0.1 0.19)
	(drum 2 +hide_steel 0 0 0 '(0.0 0.1) '(0.048 0.1) '(0.048 0.155 2 0.55) '(0.042 0.161 3) '(0.04 0.147 3) '(0.0 0.147))
	(eye 0.04 0.145)
	(each (lambda (x) (bearing x 0.0 0.01 0.024 0.01)) '(-0.06 0.06)))

(defun hound-upper () (limb-upper 0.13 -0.13 0.034 0.046 '(0.0 0.02 -0.08)))
(defun hound-lower () (limb-lower 0.13 -0.13 0.026 0.034 '(0.0 0.05 -0.055)) (ball -0.13))

(defun droid-beacon ()
	;what turns on its foot, all together: a lamp, looking along z, the
	;reflector behind it, and a cap over both
	(drum 1 +hide_steel 0 0 0 '(0.0 -0.012) '(0.034 -0.012) '(0.034 0.008 2 0.4) '(0.03 0.014) '(0.0 0.014))
	(block +hide_beacon -0.022 0.022 0.013 0.058 -0.012 0.022 0.005)
	(block +hide_steel -0.03 0.03 0.013 0.062 -0.022 -0.011 0.004)
	(drum 1 +hide_rubber 0 0.057 0 '(0.0 0.0) '(0.03 0.0) '(0.03 0.007) '(0.024 0.011) '(0.0 0.011)))

(defun gun-house (ring wide high deep)
	; (gun-house ring wide high deep)
	;what a gun turns on: a ring so big, on what it stands on, a plate across it, and
	;a cheek on each end of that, so far out, a pin through both so high, that the gun tilts on
	(drum 1 +hide_steel 0 0 0 (list 0.0 -0.012) (list ring -0.012) (list ring 0.01 +hide_steel +wear_edge) (list (* ring 0.9) 0.02) (list 0.0 0.02))
	(block +hide_steel (neg wide) wide 0.006 0.024 (* deep -0.8) (* deep 0.8) 0.003)
	(each (lambda (x)
			(hull 1 +hide_coat (list 0.012 0.009 0.009 (neg deep) deep 0.004 x) (list 0.028 0.011 0.011 (* deep -0.95) (* deep 0.95) 0.005 x)
				(list (+ high 0.004) 0.011 0.011 (* deep -0.6) (* deep 0.6) 0.005 x) (list (+ high 0.02) 0.008 0.008 (* deep -0.35) (* deep 0.35) 0.004 x))
			(bearing x high 0.0 (* deep 0.42) 0.014)) (list (neg wide) wide)))

(defun gun-barrel (x radius from to)
	; (gun-barrel x radius from to)
	;a barrel, a stripe round it, and a brake at its end, burnt
	(drum 2 +hide_steel x 0 0 (list 0.0 from) (list (* radius 1.45) from) (list (* radius 1.45) (+ from 0.022) +hide_steel +wear_edge) (list radius (+ from 0.028)) (list radius (- to 0.036))
		(list (* radius 1.55) (- to 0.033) +hide_steel +wear_edge) (list (* radius 1.55) to 3) (list (* radius 0.95) to 3) (list (* radius 0.9) (- to 0.025) 3) (list 0.0 (- to 0.025)))
	(drum 2 +hide_stripe x 0 0 (list 0.0 (+ from 0.045)) (list (* radius 1.2) (+ from 0.045)) (list (* radius 1.2) (+ from 0.068)) (list 0.0 (+ from 0.068))))

(defun gun-light ()
	;one short barrel, a charge on its breech
	(hull 2 +hide_coat '(-0.075 0.018 0.016 -0.02 0.02 0.006) '(-0.06 0.027 0.025 -0.027 0.028 0.008) '(0.03 0.027 0.025 -0.027 0.028 0.008) '(0.045 0.02 0.018 -0.02 0.02 0.006))
	(gun-barrel 0.0 0.012 0.03 0.185)
	(drum 1 +hide_pale 0 0.02 -0.02 '(0.0 0.0) '(0.016 0.0) '(0.016 0.022 2 0.5) '(0.0 0.026)))

(defun gun-twin ()
	;two, side by side, a belt's box between
	(hull 2 +hide_coat '(-0.085 0.045 0.04 -0.024 0.02 0.008) '(-0.065 0.056 0.052 -0.032 0.03 0.01) '(0.035 0.056 0.052 -0.032 0.03 0.01) '(0.05 0.045 0.04 -0.022 0.02 0.008))
	(each (lambda (x) (gun-barrel x 0.012 0.03 0.2)) '(-0.034 0.034))
	(block +hide_pale -0.02 0.02 0.022 0.05 -0.05 0.02 0.005)
	(block +hide_steel -0.05 0.05 -0.008 0.008 0.09 0.1 0.003))

(defun gun-heavy (xs wide)
	; (gun-heavy xs wide)
	;a barrel at each of xs, long and heavy, their breech deep and so wide, a sleeve
	;half along each and what takes its kick over it
	(defq low (- wide 0.006) end (- wide 0.016) end_low (- wide 0.022))
	(hull 2 +hide_coat (list -0.13 end end_low -0.036 0.036 0.012) (list -0.105 wide low -0.048 0.05 0.016) (list 0.05 wide low -0.048 0.05 0.016) (list 0.09 end end_low -0.034 0.034 0.012))
	(each (lambda (x)
			(gun-barrel x 0.019 0.07 0.4)
			(drum 2 +hide_coat x 0 0 '(0.0 0.15) '(0.028 0.15) '(0.031 0.156 0 0.5) '(0.031 0.24 0 0.5) '(0.028 0.246) '(0.0 0.246))
			(drum 2 +hide_chrome x 0.052 0 '(0.0 0.04) '(0.009 0.04) '(0.009 0.17) '(0.0 0.17))
			(drum 2 +hide_steel x 0.052 0 '(0.0 -0.06) '(0.015 -0.06) '(0.015 0.07 2 0.5) '(0.0 0.075))) xs)
	(block +hide_steel (- 0.031 wide) (- wide 0.031) -0.01 0.01 -0.145 -0.125 0.004))

(defun gun-cannon () (gun-heavy '(-0.043 0.043) 0.086))
(defun gun-lance () (gun-heavy '(0.0) 0.05))

(defun gun-box (xs wide)
	; (gun-box xs wide)
	;a box so wide of tubes, two rows of one at each of xs, a missile's nose in each,
	;stripes round its mouth
	(defq low (- wide 0.006) round (+ wide 0.0025))
	(hull 2 +hide_coat (list -0.13 (- wide 0.012) (- wide 0.017) -0.055 0.06 0.012) (list -0.115 wide low -0.066 0.072 0.014) (list 0.1 wide low -0.066 0.072 0.014) (list 0.115 (- wide 0.004) (- wide 0.01) -0.062 0.068 0.012))
	(hull 2 +hide_stripe (list 0.075 round (- round 0.006) -0.0685 0.0745 0.014) (list 0.096 round (- round 0.006) -0.0685 0.0745 0.014))
	(each (lambda (x) (each (lambda (y)
			(drum 2 +hide_rubber x y 0 '(0.0 0.1) '(0.028 0.1) '(0.028 0.122 2 0.5) '(0.022 0.122) '(0.022 0.119) '(0.0 0.119))
			(drum 2 +hide_lamp x y 0 '(0.0 0.11) '(0.015 0.11) '(0.012 0.124) '(0.005 0.133) '(0.0 0.134))) '(-0.03 0.036))) xs)
	(each (lambda (x) (drum 2 +hide_steel x 0.003 0 '(0.0 -0.15) '(0.014 -0.15 3) '(0.018 -0.125) '(0.0 -0.125))) (list (* wide -0.45) (* wide 0.45))))

(defun gun-missiles () (gun-box '(-0.068 0.0 0.068) 0.112))
(defun gun-pod () (gun-box '(-0.034 0.034) 0.077))

(defun house-light () (gun-house 0.062 0.042 0.066 0.04))
(defun house-twin () (gun-house 0.08 0.072 0.062 0.045))
(defun house-pod () (gun-house 0.075 0.093 0.09 0.045))
(defun house-lance () (gun-house 0.09 0.068 0.08 0.065))
(defun house-cannon () (gun-house 0.115 0.104 0.08 0.075))
(defun house-missiles () (gun-house 0.1 0.13 0.1 0.055))

;a drone: a pod between four fans in ducts, a fork before it that holds its eye
(defun drone-pod ()
	(hull 2 +hide_coat '(-0.19 0.045 0.04 -0.025 0.035 0.014) '(-0.14 0.1 0.088 -0.055 0.062 0.025) '(0.07 0.108 0.095 -0.062 0.066 0.026) '(0.15 0.07 0.06 -0.035 0.045 0.018))
	(hull 2 +hide_pale '(-0.1 0.05 0.045 0.05 0.07 0.008) '(-0.085 0.062 0.056 0.05 0.078 0.01) '(0.02 0.062 0.056 0.05 0.078 0.01) '(0.035 0.05 0.045 0.05 0.07 0.008))
	(block +hide_steel -0.055 0.055 -0.082 -0.05 -0.12 0.06 0.008)
	(hull 2 +hide_stripe '(0.072 0.1095 0.0965 -0.0635 0.0675 0.026) '(0.092 0.1035 0.0905 -0.0595 0.0645 0.025))
	(number 1 3 0.106 0.0 -0.03 0.55)
	(each (lambda (z) (block +hide_rubber -0.04 0.04 -0.088 -0.08 (- z 0.006) (+ z 0.006) 0.002)) '(-0.09 -0.065 -0.04 -0.015))
	(each (lambda ((x y z))
			(defq side (if (> x 0.0) 1.0 -1.0) in (* side 0.085) way (/ z 0.18))
			;an arm, a joint on it, and the duct, a ring, its lip pale
			(pipe +hide_steel 0.017 (list in 0.0 (* way 0.09)) (list (- x (* side 0.08)) y (- z (* way 0.07))))
			(bearing (* side 0.112) 0.004 (* way 0.1) 0.026 0.014)
			(drum 1 +hide_coat x y z (list 0.106 -0.034 +hide_steel +wear_edge) (list 0.118 -0.036 +hide_steel) (list 0.127 -0.022 +hide_coat +wear_edge) (list 0.127 0.02 +hide_coat)
				(list 0.119 0.036 +hide_pale +wear_edge) (list 0.108 0.034 +hide_steel) (list 0.106 -0.034 +hide_steel))
			;what turns the fan, held by three vanes under it
			(drum 1 +hide_steel x y z '(0.0 -0.034) '(0.02 -0.034) '(0.028 -0.024 2 0.5) '(0.028 0.0) '(0.02 0.006) '(0.0 0.006))
			(times 3
				(defq a (* (+ (n2q (!)) 0.25) 2.0944))
				(pipe +hide_steel 0.005 (list x (- y 0.024) z) (list (+ x (* 0.11 (cos a))) (- y 0.024) (+ z (* 0.11 (sin a)))))))
		+drone_fans)
	;the fork of its eye, two aerials swept back, and a lamp at its tail
	(each (lambda (x)
			(block +hide_steel (- x 0.008) (+ x 0.008) -0.035 0.018 0.1 0.215 0.004)
			(bearing x -0.012 0.2 0.024 0.01)
			(pipe +hide_rubber 0.004 (list (* x 0.8) 0.04 -0.15) (list (* x 1.3) 0.17 -0.27))) '(-0.078 0.078))
	(drum 2 +hide_lamp 0 0.005 -0.19 '(0.0 -0.012) '(0.012 -0.008) '(0.014 0.004) '(0.0 0.004)))

(defun drone-eye ()
	;a ball, its glass before it, that nods and turns in its fork
	(drum 2 +hide_coat 0 0 0 '(0.0 -0.062) '(0.03 -0.056 2 0.5) '(0.052 -0.036 0 0.4) '(0.064 0.0) '(0.06 0.026) '(0.058 0.044 2 0.55) '(0.05 0.052 3) '(0.046 0.04 3) '(0.0 0.04))
	(eye 0.046 0.038)
	(block +hide_steel -0.03 0.03 0.05 0.066 -0.01 0.05 0.004))

(defun drone-fan ()
	;four blades, their tips pale, about y
	(drum 1 +hide_rubber 0 0.008 0 '(0.0 0.0) '(0.022 0.0) '(0.018 0.014) '(0.0 0.018))
	(each (lambda (side)
			(defq span (lambda (skin from to) (block skin (min (* side from) (* side to)) (max (* side from) (* side to)) 0.01 0.016 -0.013 0.013 0.002)
					(block skin -0.013 0.013 0.01 0.016 (min (* side from) (* side to)) (max (* side from) (* side to)) 0.002)))
			(span +hide_rubber 0.015 0.08)
			(span +hide_pale 0.08 0.1)) '(1.0 -1.0)))

(defun drone-house ()
	;under it: what it turns on, and a cheek each side of the gun, its pin through
	;them
	(drum 1 +hide_steel 0 0 0 '(0.0 -0.022) '(0.05 -0.022 2 0.5) '(0.056 -0.014) '(0.056 0.0) '(0.0 0.0))
	(each (lambda (x)
			(hull 1 +hide_coat (list -0.09 0.007 0.007 -0.018 0.018 0.004 x) (list -0.076 0.01 0.01 -0.03 0.03 0.005 x) (list -0.03 0.01 0.01 -0.038 0.034 0.005 x) (list -0.016 0.008 0.008 -0.034 0.03 0.004 x))
			(bearing x -0.062 0.0 0.02 0.013)) '(-0.042 0.042)))

(defun drone-gun ()
	;one short barrel, its breech behind, a charge on it, burnt at its end
	(hull 2 +hide_coat '(-0.075 0.018 0.016 -0.02 0.02 0.006) '(-0.06 0.027 0.025 -0.027 0.028 0.008) '(0.03 0.027 0.025 -0.027 0.028 0.008) '(0.045 0.02 0.018 -0.02 0.02 0.006))
	(drum 2 +hide_steel 0 0 0 '(0.0 0.03) '(0.017 0.03) '(0.017 0.05 2 0.5) '(0.012 0.055) '(0.012 0.15) '(0.019 0.153 2 0.55) '(0.019 0.185 3) '(0.012 0.185 3) '(0.011 0.16 3) '(0.0 0.16))
	(drum 2 +hide_stripe 0 0 0 '(0.0 0.075) '(0.0145 0.075) '(0.0145 0.1) '(0.0 0.1))
	(drum 1 +hide_pale 0 0.02 -0.02 '(0.0 0.0) '(0.016 0.0) '(0.016 0.022 2 0.5) '(0.0 0.026)))

(defun crew-makers (body head upper lower foot &rest link)
	; (crew-makers body head upper lower foot [link tyre]) -> (maker ...)
	;those of one of the crew, a +droid each: the pistons and the beacons are alike
	(cat (list body head upper lower droid-barrel droid-rod foot droid-beacon) link))

;the makers of a drone, a +drone each, and of each of the crew
(defq +drone_makers `',(list drone-pod drone-eye drone-fan droid-beacon drone-house drone-gun)
	+look_makers `',(list
		(crew-makers worker-body worker-head worker-upper worker-lower cup-foot)
		(crew-makers stilts-body stilts-head stilts-upper stilts-lower cup-foot)
		(crew-makers crab-body crab-head crab-upper crab-lower cup-foot)
		(crew-makers bruiser-body bruiser-head bruiser-upper bruiser-lower bruiser-foot)
		(crew-makers roller-body roller-head roller-upper roller-lower roller-foot)
		(crew-makers tracker-body tracker-head tracker-upper tracker-lower tracker-foot tracker-link)
		(crew-makers hound-body hound-head hound-upper hound-lower cup-foot)
		(crew-makers launcher-body launcher-head tracker-upper tracker-lower tracker-foot tracker-link)
		(crew-makers buggy-body buggy-head buggy-upper buggy-lower buggy-foot)
		(crew-makers half-body half-head tracker-upper tracker-lower tracker-foot tracker-link half-tyre)
		(crew-makers trike-body trike-head tracker-upper tracker-lower trike-foot)
		(crew-makers brawler-body brawler-head brawler-upper brawler-lower brawler-foot))
	;and of each +weapon the crew has, the last, a drone's, of that's own meshes
	+arm_makers `',(list house-light gun-light house-twin gun-twin house-pod gun-pod house-lance gun-lance house-cannon gun-cannon house-missiles gun-missiles))
;module

(defun looks-made (makers)
	; (looks-made makers) -> (floats ...)
	(map (lambda (made)
			;bare, as a corner of the course has no 1 after its place
			(defq solid (solid-make :t) part_mark (n2d (!)))
			(made)
			(nums-convert (solid-verts solid) (floats))) makers))

(defun look-meshes (kind)
	; (look-meshes kind) -> (floats ...)
	;of one of the crew, in the order of +droid, the last two only of one with those
	(looks-made (elem-get +look_makers kind)))

(defun arm-shape (weapon part)
	; (arm-shape weapon part) -> num
	;the number of a mesh of a weapon, a +mount, past all of a +droid
	(+ +droid_size (* weapon +mount_size) part))

(defun arm-meshes ()
	; (arm-meshes) -> (floats ...)
	;of all the crew's weapons, a +mount each of each +weapon
	(looks-made +arm_makers))

(defun arm-about (weapon)
	; (arm-about weapon) -> floats
	;a drum that a weapon is in however it turns and tilts, but for what of its
	;barrels is further ahead than it goes behind
	(defq corners (# (partition (nums-convert %0 (doubles)) 12)) meshes (looks-made (slice +arm_makers (* weapon +mount_size) (* (inc weapon) +mount_size)))
		house (corners (elem-get meshes +mount_house)) gun (corners (elem-get meshes +mount_gun)) back (reduce (# (min %0 (third %1))) gun +double_0)
		wide (reduce (# (max %0 (vec-length (doubles (first %1) (third %1))))) house +double_0) high (reduce (# (max %0 (second %1))) house +double_0)
		round (reduce (# (if (> (third %1) (neg back)) %0 (max %0 (vec-length (slice %1 0 3))))) gun wide) top (+ high round))
	(first (looks-made (list (lambda () (drum 1 +hide_steel 0 0 0 (list 0.0 0.0) (list round 0.0) (list round top) (list 0.0 top)))))))

(defun drone-meshes ()
	; (drone-meshes) -> (floats ...)
	;of a drone, in the order of +drone
	(looks-made +drone_makers))

(defun look-coat (kind &optional team)
	; (look-coat kind [team]) -> doubles
	;the paint of one of the crew, its own, or a side's with a little of its own
	(defq own (doubles-of (elem-get (elem-get +crew_looks kind) +look_coat)))
	(if team (vec-lerp (doubles-of (elem-get +team_coats team)) own +team_own) own))

(defun look-row (kind &optional team)
	; (look-row kind [team]) -> doubles
	;what droid_vertex.shader is told of one of the crew in each of its instances: the
	;paint of a side if one is given, how its eye glows and how wide it is
	(cat (doubles-of (look-coat kind team)) (doubles-of (elem-get +side_eyes (ifn team +side_ours)))
		(doubles (n2d (first (elem-get (elem-get +crew_looks kind) +look_glass))))))

(defun look-argb (kind &optional team lit)
	; (look-argb kind [team lit]) -> argb
	;the paint of one of the crew, or a side's, (look-coat), a little lighter, for a line of a graph or a
	;name of a board, and lit much lighter, for the one of them that is picked out
	(defq white (if lit (const (n2d 0.78)) (const (n2d 0.12))) own (- +double_1 white))
	(reduce (# (+ (* %0 256) (n2i (* (const (n2d 255)) (min +double_1 (+ (* %1 own) white)))))) (look-coat kind team) 0xff))

(defun drone-row (side)
	; (drone-row side) -> doubles
	;the same of a drone, a +side's
	(cat (doubles-of (elem-get +side_coats side)) (doubles-of (elem-get +side_eyes side)) (doubles +drone_glass)))

;module
(export-symbols '(arm-shape arm-meshes arm-about look-meshes look-coat look-row look-argb drone-meshes drone-row))
(env-pop)
