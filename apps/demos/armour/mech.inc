;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the mechs that fight in its city, hips on two legs, a body that
; turns on them, and a gun either side. Our own designs, three of them,
; each with a warning beacon that turns on it: the scout, small, quick
; and long in the leg, its lasers slung under a narrow hull, and no
; missiles; the walker, hunched over its knees, which go back, twin guns
; at its shoulders and a rack of missiles on one; and the brawler, big and
; slow, broad and upright, its knees ahead, a cannon for each arm and
; missiles over both shoulders. How long the legs of one are is by its
; seed.
;
; Each is a skeleton, lib/physics/bones.inc, and a mesh a bone, of plates,
; lib/mesh/solid.inc, its places from the bone's joint: x right, y up and
; minus z ahead, a limb down from its joint. A vertex is its place, 1,
; its normal and what it is of, +mech_coat and on: its first paint or its
; second, bare metal, glass, what glows, a missile's nose, and a beacon's
; lamp, mech_lit.shader. A left limb's mesh is its right's, so a machine is
; few meshes, each drawn once for all that stand.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/math/random.inc")
(import "lib/mesh/solid.inc")
(import "lib/mesh/member.inc")
(import "lib/physics/bones.inc")
(import "./kinds.inc")

;a vertex of a machine's, a solid's, lib/mesh/solid.inc, and what it is of,
;a +mech_of, ./kinds.inc
(enums +mech_vert +solid_vert_size
	(enum kind))
;what (mech-make) and (tank-make) give: its skeleton and each bone's
;mesh; then a mech's how far its legs are apart, its hips high, its
;stride, its ankles high, its knees and its pace, and a tank's, tank.inc
(enums +made 0
	(enum bones meshes))
(enums +made_mech +made_size
	(enum apart high stride ankle knees pace))
;the designs of the machines, the order of each table of them: the mechs,
;the small of them going round trees, a brawler through them, and a tank
(enums +design 0
	(group mech
		(group small
			(enum scout walker))
		(enum brawler))
	(enum tank))

;module
(env-push)

;what a face is of, ./kinds.inc's
(defq +mech_coat (doubles (n2d +mech_of_coat)) +mech_second (doubles (n2d +mech_of_second)) +mech_metal (doubles (n2d +mech_of_metal))
	+mech_glass (doubles (n2d +mech_of_glass)) +mech_glow (doubles (n2d +mech_of_glow)) +mech_nose (doubles (n2d +mech_of_nose)) +mech_lamp (doubles (n2d +mech_of_lamp)))

(defun mech-hull (s axis kind &rest rings)
	; (mech-hull s axis kind (along low_wide high_wide low high cut [side]) ...)
	;a hull of rings along an axis, each where it is along it, how wide
	;either way its low side is and its high, how low and how high, its
	;corners cut off, and how far to a side: along :z, ahead minus, low and
	;high its floor and top; along :y, a limb, low its back, high its front
	(solid-hull s (if (eql axis :z) (const vec3-of) (lambda (x h along) (vec3-of x along (neg h)))) rings kind))

(defun mech-pipe (s kind radius sides from to)
	; (mech-pipe s kind radius sides (x y z) (x y z))
	;a round of so many sides from one place to another, an axle, a barrel
	(defq mech_kind kind a (apply (const vec3-of) from) b (apply (const vec3-of) to))
	(member-tube s a b (n2d radius) sides (const (doubles +double_0 +double_1 +double_0)) +double_0 (lambda (&ignore) mech_kind)))

(defun mech-limb (s kind girth &rest rings)
	; (mech-limb s kind girth (along low_wide high_wide low high cut) ...)
	;(mech-hull) along :y, all but how far along times girth
	(apply (const mech-hull) (cat (list s :y kind) (map (lambda (ring)
		(map (# (if (= (!) 0) %0 (* %0 girth))) ring)) rings))))

(defun mech-hips ()
	(defq s (solid-make))
	(mech-hull s :z +mech_second '(-1.1 0.5 0.7 -0.45 0.2 0.12) '(-0.6 0.8 1.0 -0.7 0.45 0.15) '(0.7 0.8 1.0 -0.7 0.45 0.15) '(1.1 0.5 0.6 -0.4 0.3 0.12))
	(mech-pipe s +mech_metal 0.42 10 '(-1.45 0.0 0.0) '(1.45 0.0 0.0))
	;the ring the body turns on
	(mech-pipe s +mech_metal 0.75 12 '(0.0 0.4 0.0) '(0.0 0.75 0.0))
	;a skirt ahead
	(mech-hull s :y +mech_coat '(0.3 0.42 0.42 1.0 1.25 0.08) '(-1.1 0.25 0.25 0.85 1.05 0.08))
	s)

(defun mech-thigh (long girth)
	(defq s (solid-make) g girth)
	(mech-pipe s +mech_metal (* 0.62 g) 12 (list (* -0.42 g) 0.0 0.0) (list (* 0.48 g) 0.0 0.0))
	(mech-limb s +mech_metal g (list 0.1 0.3 0.3 -0.35 0.35 0.08) (list (- 0.1 long) 0.26 0.26 -0.3 0.3 0.08))
	;its armour, ahead and either side
	(mech-limb s +mech_coat g '(0.35 0.4 0.5 -0.3 0.75 0.14) (list (* long -0.45) 0.5 0.6 -0.5 0.85 0.16) (list (- 0.75 long) 0.36 0.42 -0.35 0.6 0.12))
	(mech-limb s +mech_second g (list (* long -0.12) 0.3 0.36 0.6 0.92 0.08) (list (* long -0.55) 0.22 0.28 0.7 0.95 0.08))
	s)

(defun mech-shin (long girth)
	(defq s (solid-make) g girth)
	(mech-pipe s +mech_metal (* 0.5 g) 10 (list (* -0.5 g) 0.0 0.0) (list (* 0.5 g) 0.0 0.0))
	(mech-limb s +mech_metal g (list 0.0 0.24 0.24 -0.28 0.28 0.07) (list (neg long) 0.22 0.22 -0.24 0.24 0.07))
	(mech-limb s +mech_coat g '(-0.1 0.42 0.4 -0.25 0.55 0.12) (list (* long -0.3) 0.55 0.5 -0.6 0.68 0.16) (list (* long -0.7) 0.46 0.42 -0.5 0.55 0.14) (list (- 0.45 long) 0.34 0.34 -0.3 0.4 0.1))
	;its knee's cap, and the ram behind
	(mech-limb s +mech_second g '(0.55 0.22 0.22 0.4 0.62 0.06) '(0.1 0.4 0.4 0.42 0.82 0.1) '(-0.6 0.26 0.26 0.5 0.8 0.08))
	(mech-pipe s +mech_metal (* 0.12 g) 8 (list 0.0 (* long -0.2) (* 0.72 g)) (list 0.0 (- 0.3 long) (* 0.4 g)))
	s)

(defun mech-foot (high)
	;its sole high under its ankle
	(defq s (solid-make) low (neg high))
	(mech-pipe s +mech_metal 0.36 10 '(-0.45 0.0 0.0) '(0.45 0.0 0.0))
	(mech-hull s :z +mech_coat (list -0.9 0.55 0.4 low (- 0.45 high) 0.1) (list -0.2 0.7 0.5 low 0.05 0.12) (list 0.6 0.6 0.42 low (- 0.5 high) 0.1))
	;two toes ahead and a heel, each a claw
	(each (lambda (x)
			(mech-hull s :z +mech_metal (list -1.85 0.12 0.1 low (- 0.16 high) 0.03 (* x 1.35)) (list -1.2 0.3 0.24 low (- 0.5 high) 0.07 (* x 1.1)) (list -0.4 0.32 0.26 low (- 0.55 high) 0.07 x)))
		'(-0.36 0.36))
	(mech-hull s :z +mech_metal (list 0.4 0.3 0.26 low (- 0.5 high) 0.07) (list 1.25 0.14 0.12 low (- 0.18 high) 0.03))
	s)

(defun mech-body ()
	(defq s (solid-make))
	;its hull, from its nose back, and its engine
	(mech-hull s :z +mech_coat '(-2.5 0.4 0.45 0.55 1.05 0.1) '(-1.9 0.8 0.95 0.3 1.5 0.2) '(-0.7 1.25 1.5 0.1 2.35 0.32) '(0.7 1.3 1.55 0.1 2.55 0.35) '(1.4 1.0 1.2 0.35 2.2 0.3))
	(mech-hull s :z +mech_metal '(1.2 0.8 0.95 0.5 2.0 0.15) '(2.0 0.65 0.8 0.7 1.8 0.15))
	;the cockpit's glass, under its brow
	(mech-hull s :z +mech_glass '(-2.35 0.3 0.26 1.0 1.18 0.05) '(-1.6 0.62 0.5 1.3 1.85 0.1) '(-0.9 0.7 0.55 1.8 2.2 0.1))
	(mech-hull s :z +mech_second '(-1.45 0.72 0.66 1.82 2.02 0.06) '(-0.6 0.9 0.8 2.2 2.5 0.08) '(0.9 0.85 0.7 2.4 2.72 0.08))
	;a plate down each side
	(each (lambda (x)
			(mech-hull s :z +mech_second (list -1.5 0.1 0.1 0.45 1.35 0.04 (* x 1.12)) (list -0.3 0.16 0.16 0.35 1.75 0.06 (* x 1.5)) (list 0.9 0.14 0.14 0.5 1.7 0.05 (* x 1.5)))
			;its shoulder's axle
			(mech-pipe s +mech_metal 0.42 10 (list (* x 1.2) 1.65 0.1) (list (* x 2.1) 1.65 0.1))
			;its eyes, and its engine's stacks
			(mech-hull s :z +mech_glow (list -2.42 0.1 0.1 0.68 0.82 0.02 (* x 0.42)) (list -2.1 0.12 0.12 0.66 0.84 0.02 (* x 0.66)))
			(mech-pipe s +mech_metal 0.2 8 (list (* x 0.6) 1.7 1.5) (list (* x 0.66) 2.95 1.85)))
		'(-1.0 1.0))
	s)

(defun mech-arm ()
	;its guns ahead, one over the other, from its shoulder
	(defq s (solid-make))
	(mech-hull s :z +mech_coat '(-0.8 0.4 0.44 -0.5 0.62 0.14) '(0.1 0.5 0.55 -0.65 0.8 0.18) '(0.95 0.36 0.4 -0.4 0.6 0.14))
	(mech-hull s :z +mech_second '(-0.6 0.46 0.36 0.6 0.95 0.08) '(0.7 0.5 0.4 0.7 1.05 0.08))
	(mech-hull s :z +mech_metal '(-2.0 0.26 0.26 -0.45 0.4 0.08) '(-0.7 0.34 0.34 -0.5 0.45 0.1))
	(each (lambda (y)
			(mech-pipe s +mech_metal 0.13 8 (list 0.0 y -1.8) (list 0.0 y -3.3))
			(mech-pipe s +mech_metal 0.2 8 (list 0.0 y -3.1) (list 0.0 y -3.5))
			(mech-pipe s +mech_glow 0.11 8 (list 0.0 y -3.4) (list 0.0 y -3.53)))
		'(-0.26 0.22))
	s)

(defun mech-box (s x y z wide high across up)
	; (mech-box s x y z wide high across up)
	;a box of missiles, so many across and up, the middle of its floor at
	;x y z, so wide either way and high, their noses out of it ahead
	(mech-hull s :z +mech_coat (list (- z 0.95) wide wide y (+ y high) 0.1 x) (list (+ z 0.7) wide wide y (+ y high) 0.1 x)
		(list (+ z 1.0) (- wide 0.17) (- wide 0.17) (+ y 0.1) (+ y high -0.15) 0.1 x))
	(times across
		(defq mx (+ x (* wide (- (/ (n2q (inc (* 2 (!)))) (n2q across)) 1.0))))
		(times up
			(defq my (+ y (* high (/ (n2q (inc (* 2 (!)))) (n2q (* 2 up))))))
			(mech-pipe s +mech_metal 0.16 8 (list mx my (- z 0.9)) (list mx my (- z 1.05)))
			(mech-pipe s +mech_nose 0.1 6 (list mx my (- z 1.0)) (list mx my (- z 1.12))))))

(defun mech-rack ()
	(defq s (solid-make))
	(mech-pipe s +mech_metal 0.2 8 '(0.0 -0.1 0.0) '(0.0 0.35 0.0))
	(mech-box s 0.0 0.2 0.0 0.62 0.9 3 2)
	s)

;the brawler's

(defun brawler-hips ()
	(defq s (solid-make))
	(mech-hull s :z +mech_second '(-0.95 0.7 0.9 -0.5 0.4 0.14) '(-0.4 1.0 1.25 -0.75 0.6 0.18) '(0.6 1.0 1.25 -0.75 0.6 0.18) '(1.0 0.7 0.9 -0.45 0.4 0.14))
	(mech-pipe s +mech_metal 0.5 10 '(-1.75 0.0 0.0) '(1.75 0.0 0.0))
	(mech-pipe s +mech_metal 0.95 14 '(0.0 0.5 0.0) '(0.0 0.75 0.0))
	;plates hung ahead and behind
	(each (lambda (z) (mech-hull s :z +mech_coat (list (- z 0.1) 0.35 0.62 -1.35 0.35 0.1) (list (+ z 0.1) 0.35 0.62 -1.35 0.35 0.1))) '(-1.05 1.1))
	s)

(defun brawler-body ()
	(defq s (solid-make))
	;its waist, its chest, and the collar its head sits in
	(mech-hull s :z +mech_metal '(-0.9 0.8 0.95 0.0 0.9 0.15) '(0.9 0.8 0.95 0.0 0.9 0.15))
	(mech-hull s :z +mech_coat '(-1.75 0.7 1.25 1.0 2.2 0.18) '(-1.25 1.15 1.95 0.6 2.95 0.3) '(0.7 1.25 2.05 0.55 3.15 0.34) '(1.3 0.9 1.6 0.9 2.8 0.26))
	(mech-hull s :z +mech_second '(-1.95 0.35 0.5 1.15 1.9 0.1) '(-1.4 0.6 0.85 0.95 2.35 0.14))
	(mech-hull s :z +mech_second '(-1.14 0.75 0.6 2.88 3.2 0.08) '(0.9 0.95 0.7 3.0 3.5 0.1))
	;its head, its front behind the collar's, not in its plane, the glass
	;of its eye across it
	(mech-hull s :z +mech_coat '(-1.0 0.28 0.24 3.15 3.6 0.08) '(-0.6 0.42 0.34 3.1 3.85 0.1) '(0.2 0.4 0.3 3.1 3.8 0.1))
	(mech-hull s :z +mech_glow '(-1.04 0.22 0.2 3.36 3.48 0.02) '(-0.7 0.4 0.39 3.36 3.5 0.02))
	(mech-pipe s +mech_metal 0.04 6 '(0.28 3.7 0.0) '(0.3 5.0 0.2))
	;its engine and its stacks
	(mech-hull s :z +mech_metal '(1.1 1.0 1.2 0.9 2.5 0.16) '(1.9 0.8 0.95 1.1 2.2 0.16))
	(each (lambda (x)
			(mech-pipe s +mech_metal 0.5 12 (list (* x 1.6) 2.2 0.0) (list (* x 2.5) 2.2 0.0))
			(mech-pipe s +mech_metal 0.24 8 (list (* x 0.75) 2.2 1.6) (list (* x 0.75) 3.7 1.9))
			(mech-hull s :z +mech_glow (list -1.8 0.14 0.14 2.2 2.34 0.02 (* x 0.95)) (list -1.4 0.16 0.16 2.3 2.5 0.02 (* x 1.1))))
		'(-1.0 1.0))
	s)

(defun brawler-arm ()
	;its shoulder's plates, its arm down from them, and the cannon ahead
	(defq s (solid-make))
	(mech-hull s :z +mech_coat '(-0.95 0.5 0.6 -0.2 0.75 0.16) '(0.0 0.65 0.75 -0.35 1.05 0.22) '(0.95 0.5 0.6 -0.2 0.75 0.16))
	(mech-hull s :y +mech_metal '(-0.1 0.34 0.34 -0.4 0.4 0.1) '(-1.5 0.28 0.28 -0.34 0.34 0.08))
	(mech-hull s :z +mech_coat '(-1.5 0.4 0.44 -2.15 -1.2 0.14) '(-0.3 0.56 0.6 -2.35 -0.95 0.2) '(0.95 0.42 0.46 -2.1 -1.15 0.15))
	(mech-hull s :z +mech_second '(-1.2 0.5 0.36 -1.22 -0.9 0.08) '(0.7 0.54 0.4 -1.1 -0.82 0.08))
	(mech-pipe s +mech_metal 0.3 12 '(0.0 -1.68 -1.4) '(0.0 -1.68 -2.9))
	(mech-pipe s +mech_metal 0.4 12 '(0.0 -1.68 -2.6) '(0.0 -1.68 -3.15))
	(each (lambda (z) (mech-pipe s +mech_glow 0.35 12 (list 0.0 -1.68 z) (list 0.0 -1.68 (- z 0.1)))) '(-1.75 -2.05 -2.35))
	(mech-pipe s +mech_glow 0.25 12 '(0.0 -1.68 -3.1) '(0.0 -1.68 -3.18))
	s)

(defun brawler-racks ()
	(defq s (solid-make))
	(each (lambda (x)
			(mech-pipe s +mech_metal 0.2 8 (list x -0.5 0.0) (list x 0.1 0.0))
			(mech-box s x 0.0 0.0 0.5 0.8 2 2))
		'(-1.45 1.45))
	s)

;the scout's

(defun scout-hips ()
	(defq s (solid-make))
	(mech-hull s :z +mech_second '(-0.8 0.3 0.4 -0.3 0.2 0.08) '(0.0 0.55 0.65 -0.45 0.4 0.12) '(0.9 0.35 0.4 -0.25 0.25 0.08))
	(mech-pipe s +mech_metal 0.32 10 '(-1.1 0.0 0.0) '(1.1 0.0 0.0))
	(mech-pipe s +mech_metal 0.5 12 '(0.0 0.3 0.0) '(0.0 0.75 0.0))
	s)

(defun scout-body ()
	(defq s (solid-make))
	(mech-hull s :z +mech_coat '(-3.1 0.16 0.12 0.75 0.95 0.04) '(-1.9 0.55 0.5 0.4 1.3 0.14) '(-0.4 0.85 0.75 0.2 1.75 0.22) '(0.9 0.75 0.6 0.35 1.65 0.2) '(1.9 0.35 0.3 0.75 1.35 0.1))
	(mech-hull s :z +mech_glass '(-2.4 0.2 0.12 0.98 1.16 0.04) '(-1.5 0.42 0.28 1.25 1.62 0.08) '(-0.6 0.46 0.3 1.6 1.95 0.1) '(0.2 0.3 0.2 1.65 1.9 0.06))
	;its spine's fin, and its engines
	(mech-hull s :z +mech_second '(0.1 0.08 0.04 1.6 1.85 0.02) '(1.2 0.1 0.05 1.4 2.6 0.02) '(2.2 0.07 0.04 1.2 2.75 0.02))
	(each (lambda (x)
			(mech-hull s :z +mech_second (list -0.7 0.2 0.24 0.55 1.25 0.06 (* x 0.98)) (list 1.3 0.24 0.28 0.6 1.35 0.08 (* x 0.9)) (list 1.9 0.18 0.2 0.75 1.2 0.06 (* x 0.75)))
			(mech-pipe s +mech_metal 0.17 8 (list (* x 0.75) 0.98 1.8) (list (* x 0.75) 0.98 2.25))
			(mech-pipe s +mech_metal 0.22 8 (list (* x 0.6) 0.45 -0.3) (list (* x 1.35) 0.45 -0.3))
			(mech-hull s :z +mech_glow (list -2.75 0.06 0.06 0.72 0.8 0.01 (* x 0.28)) (list -2.1 0.07 0.07 0.66 0.76 0.01 (* x 0.52))))
		'(-1.0 1.0))
	s)

(defun scout-gun ()
	;a long laser, slung at its side
	(defq s (solid-make))
	(mech-hull s :z +mech_coat '(-0.9 0.18 0.2 -0.26 0.2 0.06) '(0.0 0.27 0.3 -0.36 0.3 0.1) '(0.9 0.18 0.2 -0.22 0.22 0.06))
	(mech-pipe s +mech_metal 0.11 8 '(0.0 -0.04 -0.8) '(0.0 -0.04 -3.2))
	(mech-hull s :z +mech_second '(-2.1 0.08 0.08 0.04 0.16 0.02) '(-0.6 0.12 0.12 0.06 0.28 0.03))
	(each (lambda (z) (mech-pipe s +mech_glow 0.15 8 (list 0.0 -0.04 z) (list 0.0 -0.04 (- z 0.09)))) '(-1.2 -1.5 -1.8))
	(mech-pipe s +mech_metal 0.16 8 '(0.0 -0.04 -2.9) '(0.0 -0.04 -3.3)) (mech-pipe s +mech_glow 0.09 8 '(0.0 -0.04 -3.2) '(0.0 -0.04 -3.33))
	s)

(defun scout-mast ()
	;what it sees with, where the others have their missiles
	(defq s (solid-make))
	(mech-pipe s +mech_metal 0.12 8 '(0.0 -0.3 0.0) '(0.0 0.4 0.0))
	(mech-hull s :z +mech_coat '(-0.45 0.3 0.26 0.36 0.62 0.06) '(0.0 0.42 0.34 0.32 0.7 0.1) '(0.45 0.22 0.2 0.38 0.62 0.06))
	(mech-hull s :z +mech_glow '(-0.5 0.2 0.18 0.44 0.54 0.02) '(-0.4 0.22 0.2 0.44 0.55 0.02))
	s)

(defun mech-beacon ()
	;a warning beacon: its base, its lamp, and the reflector behind it, all
	;turned together
	(defq s (solid-make))
	(mech-pipe s +mech_metal 0.3 10 '(0.0 -0.15 0.0) '(0.0 0.1 0.0))
	(mech-hull s :z +mech_lamp '(-0.2 0.17 0.17 0.1 0.5 0.05) '(0.2 0.17 0.17 0.1 0.5 0.05))
	(mech-hull s :z +mech_metal '(0.22 0.3 0.3 0.1 0.62 0.08) '(0.28 0.3 0.3 0.1 0.62 0.08))
	s)

(defun mech-design (design)
	; (mech-design design) -> (hips body gun rack gun_at rack_at lamp_at legs knees stride pace size)
	;a design: the meshes of its hips, body, gun and what is over its
	;shoulder; where its guns are on its body, across, up and along,
	;that, and its beacon; its legs, how long the thigh and the shin at least, how far apart
	;and their girth; its knees ahead, 1, or back, -1, and its stride; how
	;fast it goes, gets up to it, turns its legs and its body; and how big
	;it is, all its lengths times that
	(case design
		(+design_scout (list (const scout-hips) (const scout-body) (const scout-gun) (const scout-mast) '(1.6 0.45 -0.3) '(0.0 1.75 1.0) '(0.0 2.55 1.0)
			'(3.5 3.8 1.1 0.72) '(-1.0 5.6) '(9.0 7.0 2.2 2.6) 0.5))
		(+design_walker (list (const mech-hips) (const mech-body) (const mech-arm) (const mech-rack) '(2.45 1.65 0.1) '(1.15 2.6 0.5) '(-0.5 2.75 0.3)
			'(3.0 3.1 1.45 1.0) '(-1.0 4.2) '(6.5 2.5 0.8 1.1) 0.77))
		(:t (list (const brawler-hips) (const brawler-body) (const brawler-arm) (const brawler-racks) '(2.75 2.2 0.0) '(0.0 3.3 0.6) '(0.0 3.95 -0.3)
			'(2.9 2.9 1.75 1.3) '(1.0 3.8) '(5.0 1.8 0.5 0.7) 1.04))))

(defun mech-make (seed &optional design)
	; (mech-make seed [design]) -> (bones meshes apart high stride ankle knees pace)
	;a mech of its seed, of a +design, or its seed's: its skeleton, each
	;bone's mesh, ((bone floats) ...), a limb's the same either side, how far its legs are apart either
	;way, its hips high over its ankles and those over the ground, its
	;stride, its knees ahead, 1, or back, -1, and its pace, (fast quick turn
	;swing)
	(bind '(a b c) (rnd-picks seed 3))
	(bind '(hips body gun rack (ax ay az) (rx ry rz) (lx ly lz) (thigh shin apart girth) (knees stride) pace size)
		(mech-design (ifn design (min +design_mech_last (n2i (* c (const (n2d (inc +design_mech_last)))))))))
	(defq more +double_1/2 big (n2d size) grown (# (nums-scale %0 big)) thigh (+ thigh (n2q (* more a))) shin (+ shin (n2q (* more b))) ankle 0.62
		joint (lambda (name parent x y z) (list name parent (grown (vec3-of x y z))))
		bones (bones-make (list (joint :hips :nil 0.0 0.0 0.0) (joint :body :hips 0.0 0.7 0.0)
			(joint :arm_l :body (neg ax) ay az) (joint :arm_r :body ax ay az) (joint :rack :body rx ry rz) (joint :lamp :body lx ly lz)
			(joint :thigh_l :hips (neg apart) 0.0 0.0) (joint :shin_l :thigh_l 0.0 (neg thigh) 0.0) (joint :foot_l :shin_l 0.0 (neg shin) 0.0)
			(joint :thigh_r :hips apart 0.0 0.0) (joint :shin_r :thigh_r 0.0 (neg thigh) 0.0) (joint :foot_r :shin_r 0.0 (neg shin) 0.0)))
		;a mesh grown: its places, the first three of each vertex
		mesh (# (defq v (solid-verts %0) n (doubles big big big +double_1 +double_1 +double_1 +double_1 +double_1))
			(nums-convert (nums-mul v (apply (const cat) (map (lambda (&ignore) n) (str-alloc (/ (length v) +mech_vert_size))))) (floats)))
		meshes (list (list '(:hips) (mesh (hips))) (list '(:body) (mesh (body))) (list '(:arm_l :arm_r) (mesh (gun)))
			(list '(:rack) (mesh (rack))) (list '(:lamp) (mesh (mech-beacon))) (list '(:thigh_l :thigh_r) (mesh (mech-thigh thigh girth))) (list '(:shin_l :shin_r) (mesh (mech-shin shin girth)))
			(list '(:foot_l :foot_r) (mesh (mech-foot ankle)))))
	(list bones meshes (* big (n2d apart)) (* big (n2d (+ thigh shin)) (const (n2d 0.88))) (* big (n2d stride)) (* big (n2d ankle)) (n2d knees) (map (const n2d) pace)))

(defun mech-pose (rig gait mech x z yaw aim pitch spin)
	; (mech-pose rig gait mech x z yaw aim pitch spin) -> rig
	;a mech posed over its feet, its hips facing yaw, its body aim, in the
	;world, its guns up by pitch, its beacon turned by spin
	(enum-bind +made_mech mech ankle knees)
	(bind '(at lean) (. gait :hips x z))
	(defq hips (quat-mul (quat-axis-angle +rig_up (neg yaw)) (quat-axis-angle +rig_back (* lean (const (n2d -0.035)))))
		sway (* lean (const (n2d 0.16))) guns (quat-axis-angle +rig_right pitch)
		ahead (doubles (sin yaw) +double_0 (neg (cos yaw))))
	(. rig :turn :body (quat-axis-angle +rig_up (neg (- aim yaw))))
	(. rig :turn :lamp (quat-axis-angle +rig_up spin))
	(. rig :turn :arm_l guns)
	(. rig :turn :arm_r guns)
	(. rig :pose (nums-add at (doubles (* sway (cos yaw)) ankle (* sway (sin yaw)))) hips)
	(each (lambda ((foot foot_yaw k) (thigh shin name))
			;its heel up as it is lifted, its toe as it comes down
			(defq toe (* (const (n2d 0.35)) (sin (* k +double_2pi))))
			(. rig :reach thigh shin (nums-add foot (doubles +double_0 ankle +double_0)) (nums-scale ahead knees) name)
			(. rig :put name (quat-mul (quat-axis-angle +rig_up (neg foot_yaw)) (quat-axis-angle +rig_right (neg toe)))))
		(. gait :feet) '((:thigh_l :shin_l :foot_l) (:thigh_r :shin_r :foot_r)))
	rig)

;module
(export-symbols '(+mech_coat +mech_second +mech_metal +mech_glass +mech_glow +mech_nose +mech_lamp mech-hull mech-pipe mech-make mech-pose))
(env-pop)
