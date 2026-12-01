;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive's circuits: a closed road made of a seed, and what lies along it.
;
; The road is one closed smooth line, a centripetal Catmull-Rom spline
; through control points round a loop, or round a knot that crosses
; itself, a Lissajous figure of so many lobes, one crossing fewer: two a
; figure of eight, three or four a knot of two or three crossings, all in
; a line across its middle; or a ring, twice round a middle as far out as
; it swells and shrinks 3 or 5 times, crossing itself as often, the
; crossings round the ring, each crossing at a steep enough angle to
; bridge. All of it a smooth function of how far
; along it is: its plan, its height, its bank. So there is no step in it
; anywhere, onto a crest or over a bridge. It is sampled every
; +circuit_step metres or a little less, a whole number of them round,
; and what is asked of it is asked of the samples.
;
; Its height is the ground's under it, land.shader, which Lisp asks too,
; smoothed along it till it is within the circuit's grade: so it rides
; the hills, a little under them in a cutting, a little over a dip on a
; bank, and far under a crest in a tunnel or far over a valley on a
; bridge. At a crossing a bump up for the road over and one down for the
; road under, so the one clears the other. The land of a circuit is as
; high as its hills, its noise moved by its seed. Its bank leans
; it into its bends, by how sharp they are, but for a few, off camber.
;
; Along it: kerbs where it bends, chevron boards outside its sharp bends,
; gravel traps outside them where a car that does not make the bend runs
; off, deepest at the turn in, on the line it came in on, and narrowing to
; the exit, the deeper the longer the straight before, and the straights.
; A circuit that is not as it should be, a bend too tight, two parts of it
; too near that do not cross, or one that crosses where it should not, is
; made again of the next seed.
;
; A circuit is made of a name, any words: in lower case, one space between
; them, its CRC-32 is the seed, and of the seed all of it, what kind of
; circuit it is too, a loop, a figure of eight or a knot, tight or flowing, flat
; or hilly. So "round the bend" is the one circuit every time and on every
; machine, and the circuits the app names are names found to make good ones.
;
; Plan x and z, height y, in metres, doubles. Its samples are doubles
; arrays, s the sample's number: :xs :zs the middle of the road, :txs :tzs
; the way along it, of length 1, :ks how sharp it bends, 1 over its radius,
; plus to the left, :hs its height and :banks its lean, plus to the left
; side up.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/surface.inc")
(import "lib/math/trig.inc")
(import "lib/hash/sums.inc")
(import "lib/gpu/shader.inc")
(import "lib/gpu/vp.inc")

;module
(env-push)

;the share of circuits that are rings of three or five crossings, and
;with them those that are knots of three or four lobes, and with them
;those that are figures of eight; of
;how tight a circuit is, from flowing to tight, how many control points,
;how far out, how much that varies, how wide the road and its least
;radius of bend; of how hilly, from flat to hilly, its hills at most and
;its grade at most; how much smaller a figure of eight's loops are than
;a loop, and a knot's; how far a knot's lobes may be out of step, as a
;turn of their sideways wave, either way of the most open; how much wider
;than high a knot is; how many control points it has a lobe at least,
;and its least radius of bend, a knot's lobes turning at their tips; how
;big a ring is of a loop, as it goes round twice, the share of rings of
;three crossings, how much one of three and of five swells and shrinks
;of its radius, and how many control points it has a crossing at least
(defq +rings (n2d 0.15) +knots (n2d 0.3) +eights (n2d 0.5)
	+ring_size (n2d 0.62) +ring_threes (n2d 0.7) +ring_swell_3 (n2d 0.42) +ring_swell_5 (n2d 0.28) +ring_points 6
	+tight_points ''(9 17) +tight_radius ''(620 320) +tight_spread ''(0.2 0.42) +tight_width ''(14 11) +tight_least ''(75 20)
	+hilly_hills ''(3 28) +hilly_grade ''(0.04 0.12) +eight_size (n2d 0.58) +knot_size (n2d 0.62) +knot_skew (n2d 0.15)
	+knot_wide (n2d 2.4) +knot_points 4 +lobe_least (n2d 22)
	;how far apart the samples are at most; how many steps of the spline to
	;a segment at least, and how far apart at most, as the samples are taken
	;along the straights between them and a long segment's few steps put a
	;zigzag of centimetres into a tight bend, which a car following the road
	;shook to; how many seeds are tried
	+circuit_step (n2d 2) +circuit_fine 40 +circuit_fine_most +double_1/4 +circuit_tries 40
	;how many picks a knot is tried with before it steps down a lobe
	+lobe_tries 6
	;how far either way the sharpness is smoothed, in samples; how far a
	;control point's angle may wander, of the step between them; the least
	;step of a knot; the least height and slope a profile is scaled by;
	;how steep a bump is of its height over its width; the size of a cell
	;of the grid the samples are found by
	+circuit_smooth 12 +control_wander (n2d 0.35) +knot_least (n2d 0.0001)
	+height_least (n2d 0.001) +slope_least (/ +double_1 (n2d 1000000)) +bump_slope (n2d 0.86)
	+grid_cell (n2d 50)
	;the most a step may turn from the one before, its cos: past it a kink,
	;the line doubling back on itself, that the smoothed sharpness misses
	+kink_cos (n2d 0.7)
	;how far either way the ground under the road is first smoothed, in
	;samples, how much more each time it is still too steep, how many
	;times, and how many passes of the box make one smoothing; how far the
	;land's noise is moved by a seed at most
	+ground_smooth 20 +ground_more (n2d 1.5) +ground_tries 8 +ground_passes 3 +land_shift (n2d 20000)
	;a bank's lean of a sharpness, radians to 1 over metres, and at most
	+bank_gain (n2d 15) +bank_max (n2d 0.12)
	;of the bends that are kerbed, the share leant the other way, off
	;camber, and at most how many, how much the other way, of a bend's lean,
	;how far either way the lean turns over, in samples, how many passes of
	;the box that is, and what its picks are seeded from, past the seed
	+reverse_share (n2d 0.2) +reverse_most 2 +reverse_lean (n2d -0.6) +reverse_ease 12 +reverse_passes 2
	+reverse_seed 104729
	;how far one road clears another where it crosses over it, and how
	;much of the grade the bumps that make it may take; how deep the ground
	;over the road is for a tunnel, chunk.inc, and how far the road over
	;clears one in a tunnel, its tube's crown and the land kept over it, the
	;land cut under the road over, and a metre for the grade of the road
	;over across the tube's width; and how near a tunnel a crossing is
	;along the road under, in samples, for it to be over the tunnel,
	;chunk.inc making the tunnel reach past it
	+cross_clear (n2d 7.5) +cross_grade (n2d 0.3) +tunnel_deep (n2d 12) +cross_tube (n2d 10)
	+cross_tunnel_near 25
	;how steep a crossing must be, the sine of its angle at least
	+cross_steep (n2d 0.57)
	;how near two parts may come that are not where it crosses, in road
	;widths, and how far along from a crossing that is not asked
	+clear_widths (n2d 3) +clear_far (n2d 150) +cross_near (n2d 70)
	;how deep a trap is at least, of the straight before, and at most, and
	;how deep at its exit
	+gravel_least (n2d 20) +gravel_of_straight (n2d 0.12) +gravel_most (n2d 60) +gravel_exit (n2d 6)
	;how far either way the gentlest stretch is looked for, where a circuit
	;with no straight starts
	+start_span 25
	;the radius under which a bend is kerbed, is sharp, chevrons and gravel
	;outside it, and over which the road is a straight, and how long one is
	;at least; how far apart chevrons are, in samples
	+kerb_radius (n2d 220) +sharp_radius (n2d 100) +straight_radius (n2d 700) +straight_long (n2d 250)
	+chevron_apart 6
		)

;;;;;;;;;;;;;;;;
; the plan
;;;;;;;;;;;;;;;;

(defun circuit-controls (shape lobes n radius spread skew picks)
	; (circuit-controls shape lobes n radius spread skew picks) -> ((x z) ...)
	;the control points, in turn round the loop, or round a knot, a
	;Lissajous figure, x across twice radius by its turn, z of lobes times
	;the turn, so many lobes up and down, one crossing fewer; skew moves the
	;two out of step, a quarter turn the most open. A knot's points are
	;moved the less near its middle, where it crosses, so it still does.
	;Or round a ring, twice round as far out as radius, swelling and
	;shrinking so many times, lobes, crossing itself as often; skew turns
	;it, its points moved half as much out and in
	(defq out (list) lobes (n2d lobes) turns (if (eql shape :ring) +double_2 +double_1))
	(times n
		(defq i (!) t (* turns +double_2pi (/ (+ (n2d i) (* (- (elem-get picks (* 2 i)) +double_1/2) +control_wander)) (n2d n)))
			k (+ +double_1 (* spread (- (* +double_2 (elem-get picks (inc (* 2 i)))) +double_1))))
		(cond
			((eql shape :loop)
				(push out (list (* radius k (cos t)) (* radius k (sin t)))))
			((eql shape :ring)
				(defq r (* radius (+ +double_1 (* (- k +double_1) +double_1/2))
						(+ +double_1 (* (if (= lobes +double_3) +ring_swell_3 +ring_swell_5) (cos (* lobes t +double_1/2))))))
				(push out (list (* r (cos (+ t skew))) (* r (sin (+ t skew))))))
			(:t (defq x (* +knot_wide radius (sin (+ t skew))) z (* radius (sin (* lobes t)))
					w (min +double_1 (/ (abs x) radius)) k (+ +double_1 (* (- k +double_1) w)))
				(push out (list (* x k) (* z k))))))
	out)

(defun circuit-knot (a b)
	;the step of a centripetal knot, the root of the distance
	(bind '(ax az) a)
	(bind '(bx bz) b)
	(defq dx (- bx ax) dz (- bz az))
	(max +knot_least (sqrt (sqrt (+ (* dx dx) (* dz dz))))))

(defun circuit-lerp (a b ta tb t)
	;a point between two at knots ta tb, at knot t
	(bind '(ax az) a)
	(bind '(bx bz) b)
	(defq u (/ (- t ta) (- tb ta)) v (- +double_1 u))
	(list (+ (* v ax) (* u bx)) (+ (* v az) (* u bz))))

(defun circuit-dense (controls)
	; (circuit-dense controls) -> (xs zs)
	;the closed spline through the control points, +circuit_fine points of
	;each segment at least, none more than +circuit_fine_most apart along
	;it, centripetal so it neither loops nor cusps
	(defq n (length controls) xs (doubles) zs (doubles))
	(times n
		(defq i (!) p0 (elem-get controls (% (+ i n -1) n)) p1 (elem-get controls i)
			p2 (elem-get controls (% (inc i) n)) p3 (elem-get controls (% (+ i 2) n))
			t0 +double_0 t1 (+ t0 (circuit-knot p0 p1)) t2 (+ t1 (circuit-knot p1 p2)) t3 (+ t2 (circuit-knot p2 p3))
			fine (max +circuit_fine (inc (n2i (/ (* (- t2 t1) (- t2 t1)) +circuit_fine_most)))))
		(times fine
			(defq t (+ t1 (* (- t2 t1) (/ (n2d (!)) (n2d fine))))
				a1 (circuit-lerp p0 p1 t0 t1 t) a2 (circuit-lerp p1 p2 t1 t2 t) a3 (circuit-lerp p2 p3 t2 t3 t)
				b1 (circuit-lerp a1 a2 t0 t2 t) b2 (circuit-lerp a2 a3 t1 t3 t))
			(bind '(x z) (circuit-lerp b1 b2 t1 t2 t))
			(push xs x)
			(push zs z)))
	(list xs zs))

(defun circuit-resample (xs zs)
	; (circuit-resample xs zs) -> (xs zs step)
	;the closed line at a whole number of samples round, each step apart
	(defq n (length xs) lens (doubles +double_0) total +double_0)
	(times n
		(defq i (!) j (% (inc i) n) dx (- (elem-get xs j) (elem-get xs i)) dz (- (elem-get zs j) (elem-get zs i)))
		(setq total (+ total (sqrt (+ (* dx dx) (* dz dz)))))
		(push lens total))
	(defq m (n2i (/ total +circuit_step)) step (/ total (n2d m)) oxs (doubles) ozs (doubles) at 0)
	(times m
		(defq s (* step (n2d (!))))
		(while (> s (elem-get lens (inc at))) (setq at (inc at)))
		(defq j (% (inc at) n) l0 (elem-get lens at) u (/ (- s l0) (- (elem-get lens (inc at)) l0)))
		(push oxs (+ (elem-get xs at) (* u (- (elem-get xs j) (elem-get xs at)))))
		(push ozs (+ (elem-get zs at) (* u (- (elem-get zs j) (elem-get zs at))))))
	(list oxs ozs step))

(defun circuit-ways (xs zs step)
	; (circuit-ways xs zs step) -> (txs tzs ks)
	;the way along at each sample, of length 1, and how sharp it bends,
	;smoothed over +circuit_smooth samples either way
	(defq n (length xs) txs (doubles) tzs (doubles) raw (doubles) ks (doubles))
	(times n
		(defq i (!) a (% (+ i n -1) n) b (% (inc i) n)
			dx (- (elem-get xs b) (elem-get xs a)) dz (- (elem-get zs b) (elem-get zs a))
			l (sqrt (+ (* dx dx) (* dz dz))))
		(push txs (/ dx l))
		(push tzs (/ dz l)))
	(times n
		(defq i (!) a (% (+ i n -1) n) b (% (inc i) n))
		;the turn from the way before to the way after, over two steps
		(push raw (/ (- (* (elem-get txs a) (elem-get tzs b)) (* (elem-get tzs a) (elem-get txs b)))
			(* +double_2 step))))
	(defq w +circuit_smooth span (n2d (inc (* 2 w))))
	(times n
		(defq i (!) sum +double_0)
		(each! (lambda () (setq sum (+ sum (elem-get raw (% (+ i n (!)) n))))) '() (neg w) (inc w))
		(push ks (/ sum span)))
	(list txs tzs ks))

;;;;;;;;;;;;;;;;
; where it crosses, and where it comes too near
;;;;;;;;;;;;;;;;

(defun circuit-smooth? (xs zs)
	; (circuit-smooth? xs zs) -> :t | :nil
	;no step turns more than +kink_cos from the one before
	(defq n (length xs) i -1 good :t)
	(while (and good (< (setq i (inc i)) n))
		(defq a (% (+ i n -1) n) b (% (inc i) n)
			ax (- (elem-get xs i) (elem-get xs a)) az (- (elem-get zs i) (elem-get zs a))
			bx (- (elem-get xs b) (elem-get xs i)) bz (- (elem-get zs b) (elem-get zs i)))
		(if (< (+ (* ax bx) (* az bz)) (* +kink_cos (sqrt (* (+ (* ax ax) (* az az)) (+ (* bx bx) (* bz bz))))))
			(setq good :nil))
		(if (= (logand i 255) 0) (task-slice)))
	good)

(defun circuit-apart (i j n)
	;how many samples apart two are, round the loop
	(defq d (abs (- i j)))
	(min d (- n d)))

(defun circuit-grid (xs zs cell)
	; (circuit-grid xs zs cell) -> Fmap
	;the samples in each cell of a grid of that size, by "cx cz"
	(defq grid (Fmap 101))
	(times (length xs)
		(defq key (cat (str (n2i (floor (/ (elem-get xs (!)) cell)))) " " (str (n2i (floor (/ (elem-get zs (!)) cell))))))
		(. grid :update key (# (push (ifn %0 (list)) (!)))))
	grid)

(defun circuit-near (grid cell x z)
	; (circuit-near grid cell x z) -> (i ...)
	;the samples of the cells round a place
	(defq cx (n2i (floor (/ x cell))) cz (n2i (floor (/ z cell))) out (list))
	(each! (lambda ()
			(defq dx (!))
			(each! (lambda ()
					(if (defq is (. grid :find (cat (str (+ cx dx)) " " (str (+ cz (!))))))
						(setq out (cat out is))))
				'() -1 2))
		'() -1 2)
	out)

(defun circuit-steep? (txs tzs crosses)
	; (circuit-steep? txs tzs crosses) -> :t | :nil
	;does each crossing cross steeply enough to be bridged, the sine of its
	;angle at least +cross_steep
	(every (lambda ((i j))
			(>= (abs (- (* (elem-get txs i) (elem-get tzs j)) (* (elem-get tzs i) (elem-get txs j)))) +cross_steep))
		crosses))

(defun circuit-crosses (xs zs grid cell far)
	; (circuit-crosses xs zs grid cell far) -> ((i j) ...)
	;where the road crosses itself, each pair of segments that cross, i
	;the less, of parts at least far samples apart
	(defq n (length xs) out (list))
	(times n
		;the node's other tasks a turn, the music's player may be one
		(if (= (logand (!) 63) 0) (task-slice))
		(defq i (!) i1 (% (inc i) n) ax (elem-get xs i) az (elem-get zs i)
			bx (elem-get xs i1) bz (elem-get zs i1))
		(each (lambda (j)
				(when (and (> j i) (> (circuit-apart i j n) far))
					(defq j1 (% (inc j) n) cx (elem-get xs j) cz (elem-get zs j)
						dx (elem-get xs j1) dz (elem-get zs j1)
						rx (- bx ax) rz (- bz az) sx (- dx cx) sz (- dz cz)
						den (- (* rx sz) (* rz sx)))
					(when (/= den +double_0)
						(defq qx (- cx ax) qz (- cz az)
							u (/ (- (* qx sz) (* qz sx)) den) v (/ (- (* qx rz) (* qz rx)) den))
						(and (>= u +double_0) (< u +double_1) (>= v +double_0) (< v +double_1)
							(notany (lambda ((a b)) (and (< (circuit-apart a i n) far) (< (circuit-apart b j n) far))) out)
							(push out (list i j))))))
			(circuit-near grid cell ax az)))
	out)

(defun circuit-clear? (xs zs grid cell gap far crosses near)
	; (circuit-clear? xs zs grid cell gap far crosses near) -> :t | :nil
	;do no two parts of the road far apart along it come nearer than gap,
	;but within near samples of where it crosses
	(defq n (length xs) gap2 (* gap gap) ok :t)
	(times n
		(if (= (logand (!) 63) 0) (task-slice))
		(when ok
			(defq i (!) x (elem-get xs i) z (elem-get zs i))
			(unless (some (lambda ((a b)) (or (< (circuit-apart a i n) near) (< (circuit-apart b i n) near))) crosses)
				(each (lambda (j)
						(when (> (circuit-apart i j n) far)
							(defq dx (- (elem-get xs j) x) dz (- (elem-get zs j) z))
							(if (< (+ (* dx dx) (* dz dz)) gap2) (setq ok :nil))))
					(circuit-near grid cell x z)))))
	ok)

;;;;;;;;;;;;;;;;
; the land, height and bank
;;;;;;;;;;;;;;;;

;the ground's height at a place, of land.shader, (land p shift height)
;where land.shader is, by this file
(defq +land_file (cat (path-to-file) "land.shader"))

(defun circuit-ground (x z land)
	; (circuit-ground x z land) -> height
	;how high the ground is at a place, of a circuit's land, (shift height
	;ground woods), its ground and woods land.shader's, made native the once
	(bind '(shift height ground &ignore) land)
	(ground (doubles x z) shift height))

(defun circuit-woods (x z land)
	; (circuit-woods x z land) -> double
	;how much of the woods there is at a place, 0 to near 1, land.shader's
	(bind '(shift & & woods) land)
	(woods (doubles x z) shift))

(defun circuit-box (hs w)
	; (circuit-box hs w) -> doubles
	;each the mean of those w either way of it, round the loop, by a sum
	;that runs along it
	(defq n (length hs) out (doubles) sum +double_0 span (n2d (inc (* 2 w))))
	(each! (lambda () (setq sum (+ sum (elem-get hs (% (+ (!) n) n))))) '() (neg w) (inc w))
	(times n
		(push out (/ sum span))
		(setq sum (+ sum (- (elem-get hs (% (+ (!) w 1) n)) (elem-get hs (% (+ (!) n (neg w)) n))))))
	out)

(defun circuit-steepest (hs step)
	; (circuit-steepest hs step) -> grade
	(defq n (length hs) most +double_0)
	(times n
		(setq most (max most (abs (/ (- (elem-get hs (% (inc (!)) n)) (elem-get hs (% (+ (!) n -1) n))) (* +double_2 step))))))
	most)

(defun circuit-deep-near (ground hs i)
	; (circuit-deep-near ground hs i) -> :t | :nil
	;the ground over the road by +tunnel_deep or more within
	;+cross_tunnel_near samples of sample i, a tunnel there or near
	(defq n (length hs) k (- i +cross_tunnel_near) deep :nil)
	(while (and (not deep) (<= k (+ i +cross_tunnel_near)))
		(defq m (% (+ k n n) n))
		(setq deep (> (- (elem-get ground m) (elem-get hs m)) +tunnel_deep) k (inc k)))
	deep)

(defun circuit-heights (xs zs step grade land crosses)
	; (circuit-heights xs zs step grade land crosses) -> doubles
	;the ground under the road, smoothed along it, more each time it is
	;steeper than what of the grade the crossings' bumps leave, then the
	;bumps that make the road over clear the road under by +cross_clear
	(defq n (length xs) ground (doubles) w +ground_smooth tries 0 hs :nil
		base_grade (* grade (- +double_1 (if (nempty? crosses) +cross_grade +double_0))))
	(times n
		(push ground (circuit-ground (elem-get xs (!)) (elem-get zs (!)) land))
		(if (= (logand (!) 255) 0) (task-slice)))
	(while (and (< tries +ground_tries) (or (not hs) (> (circuit-steepest hs step) base_grade)))
		(setq hs ground)
		(times +ground_passes (setq hs (circuit-box hs w)))
		(setq w (n2i (* (n2d w) +ground_more)) tries (inc tries)))
	;still too steep, its rise and fall made less about its mean
	(when (> (defq steep (circuit-steepest hs step)) base_grade)
		(defq mean (/ (reduce (const +) hs +double_0) (n2d n)) f (/ base_grade steep))
		(times n (elem-set hs (!) (+ mean (* f (- (elem-get hs (!)) mean))))))
	;each crossing: the higher of the two over, the bump each way half of
	;what it lacks of clear, as wide as the grade that is left lets
	(defq bump (lambda (clear deep_only)
		(each (lambda ((i j))
				(bind '(over under) (if (>= (elem-get hs i) (elem-get hs j)) (list i j) (list j i)))
				(defq lack (- clear (- (elem-get hs over) (elem-get hs under))))
				(when (and (> lack +double_0)
						(or (not deep_only) (circuit-deep-near ground hs under)))
					(defq a (* lack +double_1/2) w (/ (* +bump_slope a) (* grade +cross_grade)))
					(times n
						(defq k (!) da (/ (* step (n2d (circuit-apart k over n))) w)
							db (/ (* step (n2d (circuit-apart k under n))) w))
						(elem-set hs k (+ (elem-get hs k) (* a (exp (neg (* da da)))) (neg (* a (exp (neg (* db db))))))))))
			crosses)))
	(bump +cross_clear :nil)
	;then over a road that is in a tunnel there or near, now the road under
	;is as low as it is, clear of its tube, so no land cut under the road
	;over hangs into it; one near is made to reach under it, chunk.inc
	(bump +cross_tube :t)
	hs)

;;;;;;;;;;;;;;;;
; what lies along it
;;;;;;;;;;;;;;;;

(defun circuit-runs (ks test)
	; (circuit-runs ks test) -> ((i0 i1) ...)
	;the runs of samples for which the test of their sharpness holds, i1
	;past the last, a run over the start joined up, its i1 then past n
	(defq n (length ks) out (list) at :nil)
	(times n
		(cond
			((test (elem-get ks (!))) (unless at (setq at (!))))
			(at (push out (list at (!))) (setq at :nil))))
	(when at
		(if (and (nempty? out) (= (first (first out)) 0))
			(elem-set out 0 (list at (+ n (second (first out)))))
			(push out (list at n))))
	out)

(defun circuit-dress (ks step width)
	; (circuit-dress ks step width) -> (kerbs chevrons gravel straights)
	;kerbs (i0 i1 side) where it bends, both sides; chevrons (i side) along
	;the outside of a sharp bend, side -1 the right, 1 the left; gravel
	;traps (i0 i1 side deep) outside a sharp bend, deep at the turn in by
	;how long the straight before is, (circuit-gravel-depth); and the
	;straights (i0 i1)
	(defq n (length ks) kerbs (list) chevrons (list) gravel (list)
		k_kerb (/ +double_1 +kerb_radius) k_sharp (/ +double_1 +sharp_radius) k_straight (/ +double_1 +straight_radius)
		long (n2i (/ +straight_long step))
		straights (filter (lambda ((i0 i1)) (>= (- i1 i0) long)) (circuit-runs ks (# (< (abs %0) k_straight)))))
	(each (lambda ((i0 i1))
			(defq side (if (> (elem-get ks (% (/ (+ i0 i1) 2) n)) +double_0) 1 -1))
			(push kerbs (list (- i0 4) (+ i1 4) side) (list (- i0 4) (+ i1 4) (neg side))))
		(circuit-runs ks (# (> (abs %0) k_kerb))))
	(each (lambda ((i0 i1))
			;the straight before it, by how far back the bend before ends
			(defq side (if (> (elem-get ks (% (/ (+ i0 i1) 2) n)) +double_0) -1 1) back 0)
			(while (and (< back n) (< (abs (elem-get ks (% (+ (- i0 back) n n) n))) k_sharp)) (setq back (inc back)))
			(each! (lambda () (if (= 0 (% (- (!) i0) +chevron_apart)) (push chevrons (list (% (!) n) side)))) '() i0 i1)
			(push gravel (list (- i0 6) (+ i1 8) side
				(min +gravel_most (+ +gravel_least (* +gravel_of_straight step (n2d back)))))))
		(circuit-runs ks (# (> (abs %0) k_sharp))))
	(list kerbs chevrons gravel straights))

(defun circuit-banks (ks seed)
	; (circuit-banks ks seed) -> doubles
	;the road leant into its bends, the inside low, plus to the left side
	;up; but a few of its bends, of the seed, the other way, off camber, at
	;most +reverse_most and each kerbed bend so by +reverse_share, the lean
	;turning over smoothly into and out of each
	(defq n (length ks) flip (fill (doubles) n +double_1) picks (iso-picks (+ seed +reverse_seed) 64)
		reversed 0 banks (doubles))
	(each (lambda ((i0 i1))
			(when (and (< reversed +reverse_most) (< (elem-get picks (% (!) 64)) +reverse_share))
				(setq reversed (inc reversed))
				(each! (lambda () (elem-set flip (% (!) n) +reverse_lean)) '() i0 i1)))
		(circuit-runs ks (# (> (abs %0) (const (/ +double_1 +kerb_radius))))))
	(times +reverse_passes (setq flip (circuit-box flip +reverse_ease)))
	(each (lambda (k f) (push banks (* f (max (neg +bank_max) (min +bank_max (* +bank_gain (neg k))))))) ks flip)
	banks)

(defun circuit-gravel-depth (trap i n)
	; (circuit-gravel-depth trap i n) -> depth
	;how deep a trap is at sample i, deepest at its turn in and narrowing to
	;its exit, 0 outside it
	(bind '(i0 i1 & deep) trap)
	(defq at (% (+ (- i i0) n n) n) span (- i1 i0))
	(cond
		((> at span) +double_0)
		(:t (defq u (/ (n2d at) (n2d span)))
			(+ +gravel_exit (* (- deep +gravel_exit) (- +double_1 (* u u)))))))

;;;;;;;;;;;;;;;;
; a circuit
;;;;;;;;;;;;;;;;

(defun circuit-key (name)
	; (circuit-key name) -> str
	;a name as its seed is made of: in lower case, one space between words
	(join (split (to-lower name) " ") " "))

(defun circuit-pick (range u)
	;a number of a range (lo hi) of how far along it u is, 0 to 1
	(bind '(lo hi) range)
	(+ (n2d lo) (* u (- (n2d hi) (n2d lo)))))

(defun circuit-seed (name)
	; (circuit-seed name) -> num
	;the seed of a name, the CRC-32 of its key
	(crc32 (circuit-key name)))

(defun circuit-size (shape lobes)
	; (circuit-size shape lobes) -> double
	;how big a circuit of a shape of so many lobes is, of a loop's size
	(cond ((eql shape :ring) +ring_size) ((= lobes 0) +double_1) ((= lobes 2) +eight_size) (+knot_size)))

(defun circuit-crossings (shape lobes)
	; (circuit-crossings shape lobes) -> num
	;how many times a circuit of a shape of so many lobes crosses itself: a
	;ring as many, a knot one fewer
	(if (eql shape :ring) lobes (max 0 (dec lobes))))

(defun circuit-spec (seed)
	; (circuit-spec seed) -> (seed shape lobes points radius spread skew hills grade width least)
	;what kind of circuit a seed makes: a loop, a figure of eight, two
	;lobes, a knot of three or four, or a ring of three or five crossings,
	;how tight and how hilly
	(defq picks (iso-picks seed 5)
		kind (elem-get picks 0) tight (elem-get picks 1) hilly (elem-get picks 2)
		shape (cond ((< kind +rings) :ring) ((< kind +eights) :knot) (:loop))
		lobes (cond
			((eql shape :ring) (if (< (elem-get picks 3) +ring_threes) 3 5))
			((< kind +knots) (if (< (elem-get picks 3) +double_1/2) 3 4))
			((eql shape :knot) 2) (0))
		size (circuit-size shape lobes))
	(list seed shape lobes
		(if (eql shape :ring)
			(max (* +ring_points lobes) (* 2 (n2i (circuit-pick +tight_points tight))))
			(max (* +knot_points lobes) (n2i (circuit-pick +tight_points tight))))
		(* size (circuit-pick +tight_radius tight)) (circuit-pick +tight_spread tight)
		(* +double_hpi (+ +double_1 (* +knot_skew (- (* +double_2 (elem-get picks 4)) +double_1))))
		(circuit-pick +hilly_hills hilly) (circuit-pick +hilly_grade hilly)
		(circuit-pick +tight_width tight)
		(if (> lobes 2) (min +lobe_least (circuit-pick +tight_least tight)) (circuit-pick +tight_least tight))))

(defun circuit-land (shift hills)
	; (circuit-land shift hills) -> land
	;the land of a circuit, its noise moved by shift and as high as its
	;hills, and the native functions of its ground and its woods,
	;land.shader. A circuit sent from a child has its shift and hills,
	;:land_of, and the functions are made again where it comes
	(defq prog (shader-load +land_file))
	(list shift hills (shader-vp-func prog 'ground) (shader-vp-func prog 'woods)))

(defun circuit-make (seed)
	; (circuit-make seed) -> :nil | circuit
	;the circuit of a seed, a name's, (circuit-seed), of its picks or of
	;the next picks that make one as it should be; :nil if none of
	;+circuit_tries does. A knot that +lobe_tries picks have not made
	;steps down a lobe, to a figure of eight, then to a loop, which is
	;soon made, and a ring down to one of three, then to a knot of three: every name has a circuit, and quickly, the app waiting on
	;it. All of it is of the seed, so it is the same circuit made
	;anywhere, by the app or a child of its farm
	(progn
		(bind '(seed shape lobes points radius spread skew hills grade width least) (circuit-spec seed))
		(defq tries 0 out :nil)
		(while (and (not out) (< tries +circuit_tries))
			;each step a turn of the node's other tasks between, the music's
			;player may be one of them
			(defq picks (iso-picks (+ seed (* tries 7919)) (+ 12 (* 2 points))))
			(bind '(xs zs) (circuit-dense (circuit-controls shape lobes points radius spread skew (slice picks 12 -1))))
			(task-slice)
			(bind '(xs zs step) (circuit-resample xs zs))
			(task-slice)
			(bind '(txs tzs ks) (circuit-ways xs zs step))
			(task-slice)
			(defq n (length xs) cell +grid_cell grid (circuit-grid xs zs cell)
				far (n2i (/ +clear_far step)) crosses (circuit-crosses xs zs grid cell far)
				sharpest (reduce (# (max %0 (abs %1))) ks +double_0))
			(task-slice)
			(when (and (<= sharpest (/ +double_1 least))
					(circuit-smooth? xs zs)
					(= (length crosses) (circuit-crossings shape lobes))
					(circuit-steep? txs tzs crosses)
					(circuit-clear? xs zs grid cell (* +clear_widths width) far crosses (n2i (/ +cross_near step))))
				(defq land (circuit-land (doubles (* +land_shift (elem-get picks 0)) (* +land_shift (elem-get picks 1))) hills)
					hs (circuit-heights xs zs step grade land crosses))
				(bind '(kerbs chevrons gravel straights) (circuit-dress ks step width))
				;it starts in the middle of its longest straight, or with none
				;on the gentlest stretch of it
				(defq start 0)
				(cond
					((nempty? straights)
						(bind '(i0 i1) (reduce (lambda (a b) (if (> (- (second b) (first b)) (- (second a) (first a))) b a)) straights))
						(setq start (% (/ (+ i0 i1) 2) n)))
					(:t (defq best :nil)
						(times n
							(defq i (!) sum +double_0)
							(each! (lambda () (setq sum (+ sum (abs (elem-get ks (% (+ i n (!)) n))))))
								'() (neg +start_span) (inc +start_span))
							(when (or (not best) (< sum best)) (setq best sum start i)))))
				(setq out (scatter (Emap) :seed seed :tries tries :shape shape :lobes lobes
					:n n :step step :length (* step (n2d n)) :width width :start start
					:xs xs :zs zs :txs txs :tzs tzs :ks ks :hs hs :banks (circuit-banks ks seed)
					:land land :crosses crosses :kerbs kerbs :chevrons chevrons :gravel gravel :straights straights)))
			(setq tries (inc tries))
			;a knot that will not be made a lobe fewer, a ring a step less, its
			;size of that
			(when (and (not out) (> lobes 0) (= 0 (% tries +lobe_tries)))
				(bind '(to fewer) (cond
					((eql shape :ring) (list (if (> lobes 3) :ring :knot) 3))
					((> lobes 2) (list :knot (dec lobes)))
					((list :loop 0))))
				(setq radius (* radius (/ (circuit-size to fewer) (circuit-size shape lobes)))
					lobes fewer shape to)))
		out))

;module
(export-symbols '(+tunnel_deep +cross_tunnel_near circuit-crossings circuit-make circuit-land circuit-key circuit-seed circuit-spec circuit-apart circuit-smooth? circuit-gravel-depth circuit-ground circuit-woods))
(env-pop)
