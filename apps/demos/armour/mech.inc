;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the mechs that fight in its city, hips on two legs, a body that
; turns on them, and a gun either side. Our own designs, three of them,
; each with a warning beacon that turns on it: the scout, small, quick
; and long in the leg, its lasers slung under a narrow hull, and no
; missiles; the walker, hunched over its knees, which go back, twin guns
; at its shoulders and a rack of missiles on one; and the brawler, big and
; slow, broad and upright, plates over a dark frame, its head down between
; its shoulders, its knees ahead, a cannon of six barrels for each arm and
; missiles over both shoulders. How long the legs of one are is by its
; seed.
;
; Each is a skeleton, lib/physics/bones.inc, and a mesh a bone, of plates,
; lib/mesh/solid.inc, its places from the bone's joint: x right, y up and
; minus z ahead, a limb down from its joint. A vertex is its place, 1,
; its normal and what it is of, +mech_coat and on: its first paint or its
; second, bare metal, glass, what glows, a missile's nose, and a beacon's
; lamp, mech_lit.shader. A left limb's mesh is its right's, and all but the
; thigh and the shin are the same for every seed of a design, so the
; machines are few meshes, each drawn once for all that stand, and each made
; the once and kept, (mech-part).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/math/random.inc")
(import "lib/mesh/solid.inc")
(import "lib/mesh/member.inc")
(import "lib/physics/bones.inc")
(import "lib/files/cache.inc")
(import "lib/gpu/vp.inc")
(import "./kinds.inc")
(import "./jobs.inc")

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

;the file whose code, with all it imports, makes the machines' meshes: it
;imports this one
(defq +mech_code "apps/demos/armour/tank.inc")

;the boxes of missiles, (mech-box)'s: the walker's; and the brawler's, how
;far across each of its two is and the rest of both
(defq +mech_rack ''(0.0 0.2 0.0 0.62 0.9 3 2) +brawler_racks ''(-1.45 1.45) +brawler_rack ''(0.0 0.0 0.5 0.8 2 2))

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

(defun mech-ring (girth ring)
	; (mech-ring girth (along low_wide high_wide low high cut)) -> ring
	;a limb's ring, all but how far along times girth
	(map (# (if (= (!) 0) %0 (* %0 girth))) ring))

(defun mech-limb (s kind girth &rest rings)
	; (mech-limb s kind girth (along low_wide high_wide low high cut) ...)
	;(mech-hull) along :y, all but how far along times girth
	(apply (const mech-hull) (cat (list s :y kind) (map (# (mech-ring girth %0)) rings))))

(defun mech-trim (s axis kind edge &rest rings)
	; (mech-trim s axis kind edge (along low_wide high_wide low high cut [side]) ...)
	;a plate, (mech-hull) with its two ends' edges cut off as its corners
	;are, and all that is cut off of another kind
	(defq from (first rings) to (last rings) way (if (< (first from) (first to)) 1.0 -1.0)
		;an end's own face, in from its ring all round by some of its cut, or
		;less, so a thin plate's sides do not cross
		ended (lambda ((along low_wide high_wide low high cut &optional side))
			(defq in (min (* cut 0.4) (* (- (min low_wide high_wide (* (- high low) 0.5)) cut) 0.5)))
			(list along (- low_wide in) (- high_wide in) (+ low in) (- high in) cut (ifn side 0.0)))
		;that ring, as much further along
		moved (lambda (ring by) (cat (list (+ (first ring) (* by way (elem-get ring 5) 0.4))) (rest ring))))
	(solid-hull s (if (eql axis :z) (const vec3-of) (lambda (x h along) (vec3-of x along (neg h))))
		(cat (list (ended from) (moved from 1.0)) (slice rings 1 -2) (list (moved to -1.0) (ended to))) kind edge))

(defun mech-drum (s sides axis at profile)
	; (mech-drum s sides axis (x y z) ((radius along [kind]) ...))
	;what is turned on a lathe, (solid-turned): a bearing, a tank, a
	;cannon's coils, bare metal where no kind is given
	(solid-turned s sides axis (apply (const vec3-of) at)
		(map (lambda ((radius along &optional kind)) (list (n2d radius) (n2d along) kind)) profile) +mech_metal))

(defun mech-hips ()
	(defq s (solid-make))
	(mech-trim s :z +mech_second +mech_metal '(-1.1 0.5 0.7 -0.45 0.2 0.12) '(-0.6 0.8 1.0 -0.7 0.45 0.15) '(0.7 0.8 1.0 -0.7 0.45 0.15) '(1.1 0.5 0.6 -0.4 0.3 0.12))
	(mech-pipe s +mech_metal 0.42 16 '(-1.45 0.0 0.0) '(1.45 0.0 0.0))
	;the ring the body turns on
	(mech-drum s 20 1 '(0.0 0.0 0.0) '((0.0 0.4) (0.84 0.4) (0.84 0.52) (0.74 0.56) (0.74 0.75) (0.0 0.75)))
	;a skirt ahead
	(mech-trim s :y +mech_coat +mech_second '(0.3 0.42 0.42 1.0 1.25 0.08) '(-1.1 0.25 0.25 0.85 1.05 0.08))
	s)

(defun mech-thigh (long girth edge)
	; (mech-thigh long girth edge) -> solid
	;a thigh so long, its plates' edges of a kind
	(defq s (solid-make) g girth)
	(mech-pipe s +mech_metal (* 0.62 g) 16 (list (* -0.42 g) 0.0 0.0) (list (* 0.48 g) 0.0 0.0))
	(mech-limb s +mech_metal g (list 0.1 0.3 0.3 -0.35 0.35 0.08) (list (- 0.1 long) 0.26 0.26 -0.3 0.3 0.08))
	;its armour, ahead and either side
	(mech-trim s :y +mech_coat edge (mech-ring g '(0.35 0.4 0.5 -0.3 0.75 0.14)) (mech-ring g (list (* long -0.45) 0.5 0.6 -0.5 0.85 0.16)) (mech-ring g (list (- 0.75 long) 0.36 0.42 -0.35 0.6 0.12)))
	(mech-limb s +mech_second g (list (* long -0.12) 0.3 0.36 0.6 0.92 0.08) (list (* long -0.55) 0.22 0.28 0.7 0.95 0.08))
	s)

(defun mech-shin (long girth edge)
	; (mech-shin long girth edge) -> solid
	(defq s (solid-make) g girth)
	(mech-pipe s +mech_metal (* 0.5 g) 16 (list (* -0.5 g) 0.0 0.0) (list (* 0.5 g) 0.0 0.0))
	(mech-limb s +mech_metal g (list 0.0 0.24 0.24 -0.28 0.28 0.07) (list (neg long) 0.22 0.22 -0.24 0.24 0.07))
	(mech-trim s :y +mech_coat edge (mech-ring g '(-0.1 0.42 0.4 -0.25 0.55 0.12)) (mech-ring g (list (* long -0.3) 0.55 0.5 -0.6 0.68 0.16)) (mech-ring g (list (* long -0.7) 0.46 0.42 -0.5 0.55 0.14)) (mech-ring g (list (- 0.45 long) 0.34 0.34 -0.3 0.4 0.1)))
	;its knee's cap, and the ram behind
	(mech-limb s +mech_second g '(0.55 0.22 0.22 0.4 0.62 0.06) '(0.1 0.4 0.4 0.42 0.82 0.1) '(-0.6 0.26 0.26 0.5 0.8 0.08))
	(mech-pipe s +mech_metal (* 0.12 g) 10 (list 0.0 (* long -0.2) (* 0.72 g)) (list 0.0 (- 0.3 long) (* 0.4 g)))
	s)

(defun mech-foot (high)
	;its sole high under its ankle
	(defq s (solid-make) low (neg high))
	(mech-pipe s +mech_metal 0.36 10 '(-0.45 0.0 0.0) '(0.45 0.0 0.0))
	(mech-hull s :z +mech_coat (list -0.9 0.55 0.4 (+ low 0.06) (- 0.45 high) 0.1) (list -0.2 0.7 0.5 (+ low 0.06) 0.05 0.12) (list 0.6 0.6 0.42 (+ low 0.06) (- 0.5 high) 0.1))
	;two toes ahead and a heel, each a claw
	(each (lambda (x)
			(mech-hull s :z +mech_metal (list -1.85 0.12 0.1 low (- 0.16 high) 0.03 (* x 1.35)) (list -1.2 0.3 0.24 low (- 0.5 high) 0.07 (* x 1.1)) (list -0.4 0.32 0.26 low (- 0.55 high) 0.07 x)))
		'(-0.36 0.36))
	(mech-hull s :z +mech_metal (list 0.4 0.3 0.26 low (- 0.5 high) 0.07) (list 1.25 0.14 0.12 low (- 0.18 high) 0.03))
	s)

(defun mech-body ()
	(defq s (solid-make))
	;its hull, from its nose back, its plates over a dark frame, and its
	;engine
	(mech-trim s :z +mech_coat +mech_second '(-2.5 0.4 0.45 0.55 1.05 0.1) '(-1.9 0.8 0.95 0.3 1.5 0.2) '(-0.7 1.25 1.5 0.1 2.35 0.32) '(0.7 1.3 1.55 0.1 2.55 0.35) '(1.4 1.0 1.2 0.35 2.2 0.3))
	(mech-hull s :z +mech_metal '(1.2 0.8 0.95 0.5 2.0 0.15) '(2.0 0.65 0.8 0.7 1.8 0.15))
	(times 5 (defq y (+ 0.75 (* 0.22 (n2q (!)))))
		(mech-hull s :z +mech_second (list 1.8 0.62 0.62 y (+ y 0.08) 0.02) (list 2.25 0.5 0.5 y (+ y 0.08) 0.02)))
	;the cockpit's glass, under its brow, a bar down it
	(mech-hull s :z +mech_glass '(-2.35 0.3 0.26 1.0 1.18 0.05) '(-1.6 0.62 0.5 1.3 1.85 0.1) '(-0.9 0.7 0.55 1.8 2.2 0.1))
	(mech-hull s :z +mech_second '(-2.38 0.05 0.04 1.1 1.23 0.01) '(-1.6 0.05 0.04 1.75 1.9 0.01) '(-0.82 0.05 0.04 2.1 2.26 0.01))
	(mech-trim s :z +mech_second +mech_metal '(-1.45 0.72 0.66 1.82 2.02 0.06) '(-0.6 0.9 0.8 2.2 2.5 0.08) '(0.9 0.85 0.7 2.4 2.72 0.08))
	;a gun under its chin
	(mech-drum s 14 1 '(0.0 0.0 -1.5) '((0.0 -0.1) (0.26 -0.1) (0.36 0.05) (0.36 0.4) (0.0 0.4)))
	(mech-pipe s +mech_metal 0.07 10 '(0.0 0.1 -1.6) '(0.0 0.1 -2.75))
	(mech-pipe s +mech_metal 0.11 10 '(0.0 0.1 -2.5) '(0.0 0.1 -2.8))
	(each (lambda (x)
			;an intake down each side, its slats over its glow
			(mech-trim s :z +mech_second +mech_metal (list -1.5 0.1 0.1 0.45 1.35 0.04 (* x 1.12)) (list -0.3 0.16 0.16 0.35 1.75 0.06 (* x 1.5)) (list 0.9 0.14 0.14 0.5 1.7 0.05 (* x 1.5)))
			(mech-hull s :z +mech_glow (list -0.15 0.05 0.05 0.6 1.2 0.02 (* x 1.64)) (list 0.75 0.05 0.05 0.62 1.2 0.02 (* x 1.62)))
			(times 4 (defq z (+ -0.12 (* 0.24 (n2q (!)))))
				(mech-hull s :z +mech_metal (list z 0.07 0.07 0.52 1.28 0.02 (* x 1.68)) (list (+ z 0.12) 0.07 0.07 0.52 1.28 0.02 (* x 1.68))))
			;its shoulder's bearing
			(mech-drum s 16 0 '(0.0 1.65 0.1) (if (< x 0.0) '((0.0 -2.1) (0.4 -2.1) (0.4 -1.8) (0.56 -1.74) (0.56 -1.2) (0.0 -1.2)) '((0.0 1.2) (0.56 1.2) (0.56 1.74) (0.4 1.8) (0.4 2.1) (0.0 2.1))))
			;its eyes, and its engine's stacks
			(mech-hull s :z +mech_glow (list -2.42 0.1 0.1 0.68 0.82 0.02 (* x 0.42)) (list -2.1 0.12 0.12 0.66 0.84 0.02 (* x 0.66)))
			(mech-pipe s +mech_metal 0.17 12 (list (* x 0.6) 1.7 1.5) (list (* x 0.66) 2.95 1.85))
			(mech-pipe s +mech_second 0.23 12 (list (* x 0.635) 2.45 1.71) (list (* x 0.655) 2.85 1.822)))
		'(-1.0 1.0))
	s)

(defun mech-arm ()
	;its guns ahead, one over the other, from its shoulder
	(defq s (solid-make))
	(mech-trim s :z +mech_coat +mech_second '(-0.8 0.4 0.44 -0.5 0.62 0.14) '(0.1 0.5 0.55 -0.65 0.8 0.18) '(0.95 0.36 0.4 -0.4 0.6 0.14))
	(mech-trim s :z +mech_second +mech_metal '(-0.6 0.46 0.36 0.6 0.95 0.08) '(0.7 0.5 0.4 0.7 1.05 0.08))
	(mech-hull s :z +mech_metal '(-2.0 0.26 0.26 -0.45 0.4 0.08) '(-0.7 0.34 0.34 -0.5 0.45 0.1))
	(mech-trim s :z +mech_coat +mech_second '(-1.75 0.2 0.16 0.36 0.52 0.04) '(-0.75 0.3 0.24 0.4 0.62 0.05))
	;what they are fed from, at the back of it
	(mech-drum s 14 0 '(0.0 -0.45 0.55) (list '(0.0 -0.42) '(0.3 -0.42) (list 0.36 -0.36 +mech_second) '(0.36 0.36) '(0.3 0.42) '(0.0 0.42)))
	(each (lambda (y)
			(mech-pipe s +mech_metal 0.12 12 (list 0.0 y -1.8) (list 0.0 y -3.3))
			(mech-drum s 12 2 (list 0.0 y 0.0) (list '(0.0 -2.5) (list 0.2 -2.5 +mech_metal) (list 0.2 -2.42 +mech_glow) (list 0.2 -2.36 +mech_metal) (list 0.2 -2.26 +mech_glow) (list 0.2 -2.2 +mech_metal) '(0.2 -2.0) '(0.0 -2.0)))
			(mech-drum s 12 2 (list 0.0 y 0.0) '((0.0 -3.5) (0.17 -3.5) (0.21 -3.44) (0.21 -3.2) (0.12 -3.08) (0.0 -3.08)))
			(mech-pipe s +mech_glow 0.11 12 (list 0.0 y -3.4) (list 0.0 y -3.53)))
		'(-0.26 0.22))
	s)

(defun mech-tubes (x y z wide high across up)
	; (mech-tubes x y z wide high across up) -> ((x y z) ...)
	;the mouths of a box of missiles, (mech-box)'s, along its floor and
	;back over that, so two rows are gone round
	(defq out (list))
	(times up
		(defq row (!))
		(times across
			(defq i (if (odd? row) (- across (!) 1) (!)))
			(push out (list (+ x (* wide (- (/ (n2q (inc (* 2 i))) (n2q across)) 1.0)))
				(+ y (* high (/ (n2q (inc (* 2 row))) (n2q (* 2 up))))) (- z 1.0)))))
	out)

(defun mech-box (s x y z wide high across up)
	; (mech-box s x y z wide high across up)
	;a box of missiles, so many across and up, the middle of its floor at
	;x y z, so wide either way and high, their noses out of it ahead
	(mech-trim s :z +mech_coat +mech_second (list (- z 0.95) wide wide y (+ y high) 0.1 x) (list (+ z 0.7) wide wide y (+ y high) 0.1 x)
		(list (+ z 1.0) (- wide 0.17) (- wide 0.17) (+ y 0.1) (+ y high -0.15) 0.1 x))
	;a band round it, and the blast's way out behind
	(mech-hull s :z +mech_second (list (+ z 0.05) (+ wide 0.04) (+ wide 0.04) (- y 0.04) (+ y high 0.04) 0.11 x) (list (+ z 0.35) (+ wide 0.04) (+ wide 0.04) (- y 0.04) (+ y high 0.04) 0.11 x))
	(mech-hull s :z +mech_metal (list (+ z 0.95) (- wide 0.25) (- wide 0.25) (+ y 0.18) (+ y high -0.23) 0.06 x) (list (+ z 1.12) (- wide 0.22) (- wide 0.22) (+ y 0.15) (+ y high -0.2) 0.06 x))
	(each (lambda ((mx my mz))
			(mech-pipe s +mech_metal 0.16 12 (list mx my (+ mz 0.1)) (list mx my (- mz 0.05)))
			(mech-drum s 10 2 (list mx my mz) (list (list 0.0 -0.22 +mech_nose) (list 0.06 -0.17 +mech_nose) (list 0.1 -0.05 +mech_nose) '(0.1 0.02) '(0.0 0.02))))
		(mech-tubes x y z wide high across up)))

(defun mech-rack ()
	(defq s (solid-make))
	(mech-pipe s +mech_metal 0.2 8 '(0.0 -0.1 0.0) '(0.0 0.35 0.0))
	(apply (const mech-box) (cat (list s) +mech_rack))
	s)

;the brawler's: plates over a dark frame, their bevels its second paint

(defun brawler-hips ()
	(defq s (solid-make))
	(mech-trim s :z +mech_second +mech_metal '(-0.95 0.7 0.9 -0.5 0.4 0.14) '(-0.4 1.0 1.25 -0.75 0.6 0.18) '(0.6 1.0 1.25 -0.75 0.6 0.18) '(1.0 0.7 0.9 -0.45 0.4 0.14))
	(mech-drum s 16 0 '(0.0 0.0 0.0) '((0.0 -1.8) (0.4 -1.8) (0.5 -1.7) (0.5 1.7) (0.4 1.8) (0.0 1.8)))
	(mech-drum s 20 1 '(0.0 0.0 0.0) '((0.0 0.45) (1.05 0.45) (1.05 0.58) (0.92 0.62) (0.92 0.75) (0.0 0.75)))
	;plates hung ahead and behind, one over the other
	(each (lambda ((z out))
			(mech-trim s :z +mech_coat +mech_second (list (- z 0.1) 0.3 0.66 -0.75 0.42 0.12) (list (+ z 0.1) 0.3 0.66 -0.75 0.42 0.12))
			(mech-hull s :z +mech_second (list (- z 0.08 out) 0.2 0.42 -1.4 -0.45 0.1) (list (+ z 0.08 (neg out)) 0.2 0.42 -1.4 -0.45 0.1)))
		'((-1.1 -0.06) (1.12 0.06)))
	s)

(defun brawler-body ()
	(defq s (solid-make))
	;its waist, bands that ride over each other
	(each (lambda ((y wide kind))
			(mech-hull s :y kind (list y wide wide -0.75 0.8 0.22) (list (+ y 0.27) (+ wide 0.06) (+ wide 0.06) -0.8 0.86 0.22)))
		(list (list 0.0 0.8 +mech_metal) (list 0.3 0.9 +mech_second) (list 0.6 1.0 +mech_metal)))
	;the frame of its chest, dark, and over it the plates: one a side,
	;jutting ahead, a keel under them and one down each flank
	(mech-hull s :z +mech_second '(-1.45 0.7 1.2 1.0 2.75 0.25) '(-0.9 1.15 1.8 0.75 2.95 0.3) '(0.7 1.2 1.9 0.75 3.0 0.32) '(1.25 0.9 1.5 0.95 2.75 0.26))
	(mech-trim s :z +mech_coat +mech_metal '(-1.95 0.2 0.3 0.75 1.15 0.08) '(-1.45 0.6 0.78 0.62 1.32 0.14) '(-0.5 0.95 1.12 0.62 1.3 0.14))
	(each (lambda (x)
			(mech-trim s :z +mech_coat +mech_second (list -2.1 0.4 0.42 1.85 2.5 0.12 (* x 0.92)) (list -1.6 0.62 0.7 1.55 2.98 0.18 (* x 1.12))
				(list -0.5 0.68 0.8 1.6 3.2 0.2 (* x 1.24)) (list 0.75 0.6 0.72 1.75 3.12 0.18 (* x 1.24)))
			(mech-trim s :z +mech_coat +mech_metal (list -0.85 0.12 0.14 1.0 1.55 0.05 (* x 1.62)) (list 0.65 0.12 0.14 1.0 1.55 0.05 (* x 1.62)))
			;its lights, under their brows
			(mech-hull s :z +mech_glow (list -2.16 0.2 0.2 2.12 2.24 0.02 (* x 0.92)) (list -1.9 0.24 0.24 2.12 2.26 0.02 (* x 0.95)))
			;the collar, a wall a side of its head
			(mech-trim s :z +mech_coat +mech_second (list -1.05 0.14 0.1 2.95 3.45 0.05 (* x 0.78)) (list -0.3 0.18 0.13 2.95 3.72 0.06 (* x 0.8)) (list 0.75 0.18 0.13 2.95 3.6 0.06 (* x 0.8)))
			;its shoulder's bearing
			(mech-drum s 18 0 (list 0.0 2.2 0.0) (if (< x 0.0) '((0.0 -2.5) (0.5 -2.5) (0.5 -2.1) (0.68 -2.05) (0.68 -1.7) (0.0 -1.7)) '((0.0 1.7) (0.68 1.7) (0.68 2.05) (0.5 2.1) (0.5 2.5) (0.0 2.5))))
			;its stacks, two a side, and a tank under them
			(each (lambda ((sx z high))
					(mech-pipe s +mech_metal 0.17 12 (list (* x sx) 2.2 z) (list (* x sx) high (+ z 0.3)))
					(mech-pipe s +mech_second 0.23 12 (list (* x sx) (- high 0.55) (+ z 0.2)) (list (* x sx) (- high 0.1) (+ z 0.29))))
				'((0.5 1.5 4.0) (0.98 1.4 3.65)))
			(mech-drum s 16 1 (list (* x 1.02) 0.0 1.62) (list '(0.0 0.75) '(0.22 0.8) (list 0.36 0.95 +mech_coat) '(0.36 1.25) (list 0.39 1.25 +mech_second) '(0.39 1.4) (list 0.36 1.4 +mech_coat) '(0.36 1.85) '(0.22 2.0) '(0.0 2.05)))
			(mech-pipe s +mech_metal 0.03 6 (list (* x 0.86) 3.5 0.5) (list (* x 0.92) (if (< x 0.0) 5.2 4.6) 0.75)))
		'(-1.0 1.0))
	;the intake between its plates, aglow behind its slats
	(mech-hull s :z +mech_glow '(-1.62 0.24 0.28 1.5 2.6 0.05) '(-1.3 0.24 0.28 1.5 2.6 0.05))
	(each (lambda (y)
			(mech-hull s :z +mech_metal (list -1.82 0.36 0.36 y (+ y 0.1) 0.02) (list -1.4 0.36 0.36 (+ y 0.12) (+ y 0.22) 0.02)))
		'(1.42 1.64 1.86 2.08 2.3 2.52))
	;its head, sunk between its shoulders and looking out from under a
	;brow, its eye across it
	(mech-hull s :z +mech_metal '(-1.25 0.22 0.3 2.9 3.25 0.06) '(-0.7 0.4 0.44 2.85 3.35 0.08) '(0.3 0.44 0.44 2.85 3.35 0.08))
	(mech-trim s :z +mech_coat +mech_second '(-1.36 0.3 0.2 3.4 3.56 0.05) '(-0.8 0.44 0.32 3.36 3.82 0.09) '(0.35 0.44 0.3 3.3 3.78 0.09))
	(mech-hull s :z +mech_glow '(-1.27 0.26 0.26 3.27 3.39 0.02) '(-0.75 0.42 0.42 3.27 3.4 0.02))
	;its engine, and the fins that cool it
	(mech-hull s :z +mech_metal '(1.1 0.75 0.75 0.9 2.6 0.14) '(1.75 0.6 0.6 1.05 2.4 0.14))
	(times 6 (defq y (+ 1.05 (* 0.22 (n2q (!)))))
		(mech-hull s :z +mech_second (list 1.6 0.56 0.56 y (+ y 0.08) 0.02) (list 2.05 0.48 0.48 y (+ y 0.08) 0.02)))
	s)

(defun brawler-barrels ()
	; (brawler-barrels) -> ((x y z) ...)
	;the mouths of a cannon's six barrels, round it
	(map! (lambda ()
			(defq a (/ (* +double_2pi (n2d (!))) +double_6))
			(list (n2q (* (cos a) +double_1/4)) (- (n2q (* (sin a) +double_1/4)) 1.68) -3.17))
		'() 0 6))

(defun brawler-arm ()
	;its shoulder's plates, one over another, its arm down from them, and
	;a cannon of six barrels, a bolt each of a burst, guns.inc
	(defq s (solid-make))
	(mech-hull s :z +mech_second '(-1.05 0.62 0.72 -0.42 0.3 0.12) '(0.0 0.74 0.8 -0.55 0.4 0.14) '(1.05 0.62 0.72 -0.42 0.3 0.12))
	(mech-trim s :z +mech_coat +mech_second '(-1.25 0.5 0.5 0.0 0.62 0.14) '(-0.55 0.74 0.72 -0.12 1.1 0.24) '(0.55 0.74 0.72 -0.12 1.1 0.24) '(1.25 0.5 0.5 0.0 0.62 0.14))
	(mech-trim s :z +mech_second +mech_metal '(-0.62 0.3 0.24 0.95 1.2 0.05) '(0.0 0.46 0.36 1.0 1.34 0.08) '(0.62 0.3 0.24 0.95 1.2 0.05))
	(mech-hull s :y +mech_metal '(-0.1 0.3 0.3 -0.34 0.34 0.1) '(-1.4 0.24 0.24 -0.28 0.28 0.08))
	(each (lambda (z) (mech-pipe s +mech_metal 0.09 10 (list 0.0 -0.3 (* z 0.56)) (list 0.0 -1.3 (* z 0.44))) (mech-pipe s +mech_second 0.13 10 (list 0.0 -0.35 (* z 0.555)) (list 0.0 -0.85 (* z 0.495)))) '(-1.0 1.0))
	(mech-drum s 16 0 '(0.0 -1.3 0.3) '((0.0 -0.66) (0.3 -0.66) (0.4 -0.58) (0.4 0.58) (0.3 0.66) (0.0 0.66)))
	;the forearm, a shell over and a shell under with the works between
	(mech-hull s :z +mech_metal '(-1.28 0.46 0.46 -2.02 -1.34 0.12) '(1.0 0.42 0.42 -2.0 -1.32 0.12))
	(mech-trim s :z +mech_coat +mech_second '(-1.45 0.42 0.34 -1.55 -1.12 0.09) '(-0.4 0.64 0.52 -1.58 -0.88 0.14) '(1.1 0.5 0.4 -1.52 -1.05 0.1))
	(mech-trim s :z +mech_coat +mech_second '(-1.35 0.32 0.42 -2.22 -1.82 0.09) '(-0.4 0.48 0.62 -2.38 -1.8 0.13) '(1.1 0.36 0.48 -2.2 -1.84 0.1))
	;its drum of rounds, under it
	(mech-drum s 16 0 '(0.0 -2.42 0.35) (list '(0.0 -0.5) '(0.34 -0.5) (list 0.42 -0.42 +mech_second) '(0.42 -0.14) (list 0.46 -0.14 +mech_metal) '(0.46 0.14) (list 0.42 0.14 +mech_second) '(0.42 0.42) '(0.34 0.5) '(0.0 0.5)))
	;the cannon: its coils, its barrels, what holds them and its muzzle
	(mech-drum s 18 2 '(0.0 -1.68 0.0) (list '(0.0 -1.95) (list 0.36 -1.95 +mech_metal) (list 0.44 -1.86 +mech_glow) (list 0.44 -1.78 +mech_metal) (list 0.44 -1.66 +mech_glow) (list 0.44 -1.58 +mech_metal) '(0.44 -1.3) '(0.0 -1.3)))
	(each (lambda ((x y z))
			(mech-pipe s +mech_metal 0.095 10 (list x y -1.9) (list x y (+ z 0.02)))
			(mech-pipe s +mech_glow 0.055 8 (list x y (+ z 0.07)) (list x y z)))
		(brawler-barrels))
	(mech-pipe s +mech_second 0.09 8 '(0.0 -1.68 -1.9) '(0.0 -1.68 -3.05))
	(each (lambda (z) (mech-drum s 18 2 (list 0.0 -1.68 z) '((0.0 -0.06) (0.36 -0.06) (0.39 -0.03) (0.39 0.03) (0.36 0.06) (0.0 0.06)))) '(-2.4 -2.95))
	s)

(defun brawler-racks ()
	(defq s (solid-make))
	(each (lambda (x)
			(mech-drum s 12 1 (list x 0.0 0.0) '((0.0 -0.5) (0.26 -0.5) (0.18 -0.3) (0.18 0.1) (0.0 0.1)))
			(apply (const mech-box) (cat (list s x) +brawler_rack)))
		+brawler_racks)
	s)

(defun brawler-thigh (long girth edge)
	(defq s (solid-make) g girth)
	(mech-drum s 18 0 '(0.0 0.0 0.0) (map (lambda ((r a)) (list (* r g) (* a g))) '((0.0 -0.62) (0.42 -0.62) (0.6 -0.5) (0.6 0.5) (0.42 0.62) (0.0 0.62))))
	(mech-limb s +mech_metal g (list 0.1 0.3 0.3 -0.32 0.32 0.08) (list (- 0.1 long) 0.26 0.26 -0.3 0.3 0.08))
	;its armour, a plate over its front and one a side, the lower under the
	;upper
	(mech-limb s +mech_second g (list (* long -0.3) 0.42 0.46 -0.4 0.62 0.12) (list (- 0.6 long) 0.34 0.38 -0.34 0.52 0.1))
	(mech-trim s :y +mech_coat edge (mech-ring g '(0.45 0.34 0.44 -0.2 0.72 0.12)) (mech-ring g (list (* long -0.3) 0.5 0.58 -0.42 0.88 0.16)) (mech-ring g (list (* long -0.56) 0.42 0.5 -0.36 0.8 0.14)))
	(mech-trim s :y +mech_coat +mech_metal (mech-ring g (list (* long -0.5) 0.3 0.34 0.3 0.74 0.08)) (mech-ring g (list (- 0.55 long) 0.24 0.28 0.3 0.62 0.08)))
	;the rams behind
	(each (lambda (x)
			(mech-pipe s +mech_metal (* 0.07 g) 10 (list (* x g) -0.4 (* 0.51 g)) (list (* x g) (- 0.25 long) (* 0.36 g)))
			(mech-pipe s +mech_second (* 0.11 g) 10 (list (* x g) -0.3 (* 0.52 g)) (list (* x g) (* long -0.55) (* 0.44 g)))) '(-0.2 0.2))
	s)

(defun brawler-shin (long girth edge)
	(defq s (solid-make) g girth)
	(mech-drum s 18 0 '(0.0 0.0 0.0) (map (lambda ((r a)) (list (* r g) (* a g))) '((0.0 -0.6) (0.3 -0.6) (0.46 -0.5) (0.46 0.5) (0.3 0.6) (0.0 0.6))))
	(mech-limb s +mech_metal g (list 0.0 0.24 0.24 -0.28 0.28 0.07) (list (neg long) 0.24 0.24 -0.26 0.26 0.07))
	;a boot of plates, wider as it goes down, dark at its calf
	(mech-limb s +mech_second g '(-0.25 0.36 0.36 -0.36 0.4 0.1) (list (* long -0.5) 0.5 0.44 -0.62 0.5 0.14) (list (- 0.5 long) 0.5 0.46 -0.56 0.5 0.14))
	(mech-trim s :y +mech_coat edge (mech-ring g '(-0.42 0.4 0.34 -0.1 0.62 0.12)) (mech-ring g (list (* long -0.5) 0.6 0.48 -0.3 0.78 0.16)) (mech-ring g (list (- 0.42 long) 0.68 0.56 -0.36 0.82 0.16)))
	;its knee, a prow
	(mech-trim s :y +mech_coat +mech_metal (mech-ring g '(0.62 0.16 0.12 0.42 0.66 0.05)) (mech-ring g '(0.1 0.42 0.3 0.4 0.98 0.1)) (mech-ring g '(-0.55 0.26 0.18 0.45 0.84 0.07)))
	;slats down its calf, and a ram either side
	(times 4 (defq y (- (* long -0.38) (* 0.24 (n2q (!)))))
		(mech-limb s +mech_metal g (list y 0.3 0.3 -0.74 -0.5 0.04) (list (- y 0.1) 0.3 0.3 -0.7 -0.5 0.04)))
	(each (lambda (x)
			(mech-pipe s +mech_metal (* 0.07 g) 10 (list (* x g) -0.1 (* 0.2 g)) (list (* x g) (- 0.25 long) (* 0.12 g)))) '(-0.56 0.56))
	s)

(defun brawler-foot (high)
	;its sole high under its ankle
	(defq s (solid-make) low (neg high))
	(mech-drum s 16 0 '(0.0 0.0 0.0) '((0.0 -0.6) (0.3 -0.6) (0.38 -0.52) (0.38 0.52) (0.3 0.6) (0.0 0.6)))
	(mech-hull s :z +mech_second (list -0.95 0.72 0.55 low (- 0.4 high) 0.1) (list 0.75 0.7 0.55 low (- 0.42 high) 0.1))
	(mech-trim s :z +mech_coat +mech_second (list -1.15 0.6 0.42 (- 0.24 high) (- 0.52 high) 0.08) (list -0.45 0.78 0.5 (- 0.26 high) 0.12 0.12) (list 0.4 0.74 0.5 (- 0.26 high) 0.0 0.12))
	;three toes ahead and two behind, each its knuckle and its claw
	(each (lambda ((x z long))
			(mech-hull s :z +mech_metal (list (- z long) 0.1 0.08 low (- 0.14 high) 0.03 (* x 1.4)) (list (- z (* long 0.45)) 0.24 0.17 low (- 0.42 high) 0.06 (* x 1.18)) (list z 0.26 0.2 low (- 0.5 high) 0.06 x))
			(mech-hull s :z +mech_coat (list (- z (* long 0.42)) 0.16 0.12 (- 0.4 high) (- 0.5 high) 0.03 (* x 1.17)) (list (+ z 0.1) 0.2 0.14 (- 0.46 high) (- 0.62 high) 0.03 x)))
		'((-0.52 -0.8 1.05) (0.0 -0.95 1.2) (0.52 -0.8 1.05)))
	(each (lambda (x)
			(mech-hull s :z +mech_metal (list 0.6 0.22 0.17 low (- 0.44 high) 0.05 x) (list 1.4 0.1 0.08 low (- 0.14 high) 0.03 (* x 1.25)))) '(-0.4 0.4))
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
	(each (lambda (z) (mech-pipe s +mech_glow 0.17 8 (list 0.0 -0.04 z) (list 0.0 -0.04 (- z 0.09)))) '(-1.2 -1.5 -1.8))
	(mech-pipe s +mech_metal 0.16 8 '(0.0 -0.04 -2.9) '(0.0 -0.04 -3.3)) (mech-pipe s +mech_glow 0.09 8 '(0.0 -0.04 -3.2) '(0.0 -0.04 -3.36))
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
	; (mech-design design) -> (hips body gun rack (thigh shin foot) gun_at rack_at lamp_at legs knees stride pace size)
	;a design: the meshes of its hips, body, gun and what is over its
	;shoulder, and of a leg; where its guns are on its body, across, up and along,
	;that, and its beacon; its legs, how long the thigh and the shin at least, how far apart
	;and their girth and what the edges of their plates are of; its knees ahead, 1, or back, -1, and its stride; how
	;fast it goes, gets up to it, turns its legs and its body; and how big
	;it is, all its lengths times that
	(defq legs_of (list (const mech-thigh) (const mech-shin) (const mech-foot)))
	(case design
		(+design_scout (list (const scout-hips) (const scout-body) (const scout-gun) (const scout-mast) legs_of '(1.6 0.45 -0.3) '(0.0 1.75 1.0) '(0.0 2.55 1.0)
			(list 3.5 3.8 1.1 0.72 +mech_coat) '(-1.0 5.6) '(9.0 7.0 2.2 2.6) 0.5))
		(+design_walker (list (const mech-hips) (const mech-body) (const mech-arm) (const mech-rack) legs_of '(2.45 1.65 0.1) '(1.15 2.6 0.5) '(-0.5 2.75 0.3)
			(list 3.0 3.1 1.45 1.0 +mech_second) '(-1.0 4.2) '(6.5 2.5 0.8 1.1) 0.77))
		(:t (list (const brawler-hips) (const brawler-body) (const brawler-arm) (const brawler-racks) (list (const brawler-thigh) (const brawler-shin) (const brawler-foot)) '(2.75 2.2 0.0) '(0.0 3.3 0.6) '(0.0 3.95 -0.3)
			(list 2.9 2.9 1.75 1.3 +mech_second) '(1.0 3.8) '(5.0 1.8 0.5 0.7) 1.04))))

(defun mech-mouths (design)
	; (mech-mouths design) -> (((bone at) ...) ((bone at) ...))
	;where a mech's bolts leave its barrels, and its missiles their tubes,
	;each on its bone, in the order they are fired: an arm then the other,
	;a walker's both upper barrels before the lower, and round the six of
	;a brawler's; round a box, a brawler's two boxes in turn. The same
	;places its meshes are made with
	(defq big (n2d (last (mech-design design)))
		placed (lambda (bone at) (list bone (nums-scale (apply (const vec3-of) at) big)))
		arms (lambda (mouths) (reduce (lambda (out at) (push out (placed :arm_l at) (placed :arm_r at))) mouths (list))))
	(case design
		(+design_scout (list (arms '((0.0 -0.04 -3.36))) '()))
		(+design_walker (list (arms '((0.0 0.22 -3.53) (0.0 -0.26 -3.53))) (map (# (placed :rack %0)) (apply (const mech-tubes) +mech_rack))))
		(:t (bind '(left right) (map (lambda (x) (map (# (placed :rack %0)) (apply (const mech-tubes) (cat (list x) +brawler_rack)))) +brawler_racks))
			(list (arms (brawler-barrels)) (apply (const cat) (map (const list) left right))))))

(defun mech-part (what solid_verts)
	; (mech-part what solid_verts) -> floats
	;a mesh of a machine, made the once: what it is, a str, and a function
	;of none that gives its vertices, a floats. Kept on disk with all Armour
	;makes, lib/files/cache.inc, and one of it in memory, for all that
	;have it
	(defq code +mech_code)
	(memoize what (push (floats) (cache-made "armour" (cat "machine " what) (cache-imports code)
		(# (shader-verts-str (solid_verts))) +cache_kept)) 31))

(defun mech-grown (s big)
	; (mech-grown s big) -> floats
	;a solid's vertices, its places, the first three of each, times big
	(defq v (solid-verts s) n (doubles big big big +double_1 +double_1 +double_1 +double_1 +double_1))
	(nums-convert (nums-mul v (apply (const cat) (map (lambda (&ignore) n) (str-alloc (/ (length v) +mech_vert_size))))) (floats)))

(defun mech-make (seed &optional design)
	; (mech-make seed [design]) -> (bones meshes apart high stride ankle knees pace)
	;a mech of its seed, of a +design, or its seed's: its skeleton, each
	;bone's mesh, ((bone floats) ...), a limb's the same either side, how far its legs are apart either
	;way, its hips high over its ankles and those over the ground, its
	;stride, its knees ahead, 1, or back, -1, and its pace, (fast quick turn
	;swing)
	(bind '(a b c) (rnd-picks seed 3))
	(setd design (min +design_mech_last (n2i (* c (const (n2d (inc +design_mech_last)))))))
	(bind '(hips body gun rack (thigh_of shin_of foot_of) (ax ay az) (rx ry rz) (lx ly lz) (thigh shin apart girth edge) (knees stride) pace size)
		(mech-design design))
	(defq more +double_1/2 big (n2d size) grown (# (nums-scale %0 big)) thigh (+ thigh (n2q (* more a))) shin (+ shin (n2q (* more b))) ankle 0.62
		joint (lambda (name parent x y z) (list name parent (grown (vec3-of x y z))))
		bones (bones-make (list (joint :hips :nil 0.0 0.0 0.0) (joint :body :hips 0.0 0.7 0.0)
			(joint :arm_l :body (neg ax) ay az) (joint :arm_r :body ax ay az) (joint :rack :body rx ry rz) (joint :lamp :body lx ly lz)
			(joint :thigh_l :hips (neg apart) 0.0 0.0) (joint :shin_l :thigh_l 0.0 (neg thigh) 0.0) (joint :foot_l :shin_l 0.0 (neg shin) 0.0)
			(joint :thigh_r :hips apart 0.0 0.0) (joint :shin_r :thigh_r 0.0 (neg thigh) 0.0) (joint :foot_r :shin_r 0.0 (neg shin) 0.0)))
		;a design's part, and one that is its seed's as well, a limb, kept
		part (lambda (names what solid_of) (list names (mech-part (cat "mech " (str design) " " what) (# (mech-grown (solid_of) big)))))
		limb (lambda (names what solid_of) (part names (cat what " " (str seed)) solid_of))
		meshes (list (part '(:hips) "hips" hips) (part '(:body) "body" body) (part '(:arm_l :arm_r) "gun" gun)
			(part '(:rack) "rack" rack) (part '(:lamp) "lamp" (const mech-beacon))
			(limb '(:thigh_l :thigh_r) "thigh" (# (thigh_of thigh girth edge))) (limb '(:shin_l :shin_r) "shin" (# (shin_of shin girth edge)))
			(part '(:foot_l :foot_r) "foot" (# (foot_of ankle)))))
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
(export-symbols '(+mech_coat +mech_second +mech_metal +mech_glass +mech_glow +mech_nose +mech_lamp mech-hull mech-pipe mech-part mech-mouths mech-make mech-pose))
(env-pop)
