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
; Its height is its own, of the seed, not the land's: waves along it,
; each a whole number of times round, the longer the higher, as high as
; the circuit's hills, within its grade and with no crest or dip too
; sharp. At a crossing a bump up for the road over and one down for the
; road under, so the one clears the other by room for a bridge. The
; track is made first and never changes; the land is made after, to fit
; it. The land of a circuit is as high as its hills, its noise moved by
; its seed. Its bank leans it into its bends, by how sharp they are, but
; a few by a lean of their own, of the seed, between +lean_least, off
; camber, and +lean_most, most of them nearer that, as off camber hides
; a bend from the driver coming to it.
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

(import "lib/mesh/surface.inc")
(import "lib/math/curve.inc")
(import "lib/math/profile.inc")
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
	+tight_points ''(9 17) +tight_radius ''(620 320) +tight_spread ''(0.2 0.42) +tight_width ''(20 16) +tight_least ''(75 20)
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
	;control point's angle may wander, of the step between them; how steep
	;a bump is of its height over its width; the size of a cell of the grid
	;the samples are found by
	+circuit_smooth 12 +control_wander (n2d 0.35) +bump_slope (n2d 0.86)
	+grid_cell (n2d 50)
	;the most a step may turn from the one before, its cos: past it a kink,
	;the line doubling back on itself, that the smoothed sharpness misses
	+kink_cos (n2d 0.7)
	;the least radius a sample may turn at, where the spline puts all of a
	;hairpin's turn at its control point, a corner the smoothed sharpness
	;misses; how far either side of a run of them the line is eased, in
	;samples; how many passes it is eased between looks, and at most
	+round_least (n2d 15) +round_span 60 +round_look 8 +round_passes 4000
	;the height's waves: how many at most, the shortest, in metres, how
	;high it rises and falls of the hills, the gentlest a crest or dip may
	;be, its least radius, and what its picks are seeded from, past the
	;seed; how far the land's noise is moved by a seed at most
	+profile_waves 12 +profile_shortest (n2d 500) +profile_rise (n2d 8) +profile_radius (n2d 600)
	;the sharpest a crest or dip may be with the crossings' bumps, its least
	;radius, how much less high the waves are made a time it is not, and
	;how many times at most
	+profile_crest (n2d 500) +profile_less (n2d 0.8) +profile_tries 12
	;how much over its grade a circuit's rounding of waves may make it
	+profile_room (n2d 1.001)
	+profile_seed 15485863 +land_shift (n2d 20000)
	;a bank's lean of a sharpness, radians to 1 over metres, and at most
	+bank_gain (n2d 15) +bank_max (n2d 0.12)
	;of the bends that are kerbed, the share leant a lean of their own,
	;and at most how many; how much of a bend's lean each has, of the seed,
	;1 as any, 0 flat, below 0 the other way, off camber: at least and at
	;most, and the power of the pick taken, under 1 nearer the most, the
	;least pick taken so, as its log is; how far either way the lean turns
	;over, in samples, how many passes of the box that is, and what its
	;picks are seeded from, past the seed
	+reverse_share (n2d 0.2) +reverse_most 2 +reverse_ease 12 +reverse_passes 2
	+lean_least (n2d -0.3) +lean_most +double_1 +lean_bias +double_1/2 +lean_floor (n2d 0.001)
	+reverse_seed 104729
	;how far one road clears another where it crosses over it, a bridge's
	;deck and the room under it, and how much of the grade the bumps that
	;make it may take
	+cross_clear (n2d 7.5) +cross_grade (n2d 0.3)
	;a crossing that is a bridge over a tunnel: the share of those that may
	;be, how far its roads are apart, the tube's crown and roof and the
	;bridge's girder sitting on it, and how far its tunnel reaches either
	;way of it, in samples, how far from it no trap, other crossing or
	;start is, and how squarely it crosses at least, the sine of its angle
	+stack_share (n2d 0.5) +stack_clear (n2d 10.5) +stack_span 30 +stack_room 45 +stack_steep (n2d 0.85)
	;how steep a crossing must be, the sine of its angle at least
	+cross_steep (n2d 0.57)
	;how near two parts may come that are not where it crosses, in road
	;widths, and how far along from a crossing that is not asked
	+clear_widths (n2d 3) +clear_far (n2d 150) +cross_near (n2d 70)
	;how deep a trap is at least, of the straight before, and at most, how
	;deep at its exit, and how far it eases in and out, in samples
	+gravel_least (n2d 20) +gravel_of_straight (n2d 0.12) +gravel_most (n2d 60) +gravel_exit (n2d 6)
	+gravel_in 20 +gravel_out 8
	;how far either way the gentlest stretch is looked for, where a circuit
	;with no straight starts
	+start_span 25
	;the radius under which a bend is kerbed, is sharp, chevrons and gravel
	;outside it, and over which the road is a straight, and how long one is
	;at least; how far apart chevrons are, in samples; how wide a kerb is,
	;for the road drawn and the cars on it
	+kerb_wide (n2d 1.2) +kerb_radius (n2d 220) +sharp_radius (n2d 100) +straight_radius (n2d 700) +straight_long (n2d 250)
	+chevron_apart 6
	;the tunnels and bridges along it of the seed: how many of each at
	;most, the share of those there, how long one is, in samples, at least
	;and at most, how far it keeps from a crossing, the start, a trap and
	;another, in samples, and what its picks are seeded from, past the seed
	+structures_most 2 +structure_share (n2d 0.6) +tunnel_long ''(100 200) +bridge_long ''(50 100)
	+structure_clear 50 +structure_seed 32452843
		)

;;;;;;;;;;;;;;;;
; where it crosses
;;;;;;;;;;;;;;;;

(defun circuit-steep? (txs tzs crosses)
	; (circuit-steep? txs tzs crosses) -> :t | :nil
	;does each crossing cross steeply enough to be bridged, the sine of its
	;angle at least +cross_steep
	(every (lambda ((i j)) (>= (curve-sine txs tzs i j) +cross_steep)) crosses))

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

(defun circuit-heights (n step hills grade crosses kinds seed)
	; (circuit-heights n step hills grade crosses kinds seed) -> doubles
	;the road's height, its own, of the seed, (profile-make): waves along
	;it rising and falling +profile_rise its hills, no steeper than its
	;grade less what the crossings' bumps take, +cross_grade of it, and no
	;crest or dip sharper than +profile_radius; then the bumps that make the
	;road over clear the road under at each crossing by just so much,
	;whatever the waves had there: +cross_clear, a bridge's kinds, or
	;+stack_clear, a bridge over a tunnel, its deck sitting on the tube's
	;roof, as wide as +bump_slope steep, and the waves less high,
	;+profile_less a time, if the bumps make it steeper or sharper than
	;+profile_crest
	(profile-make n step (* hills +profile_rise) grade crosses
		(map (# (if (eql %0 :stack) +stack_clear +cross_clear)) kinds)
		(iso-picks (+ seed +profile_seed) (* 2 +profile_waves))
		(list +profile_waves +profile_shortest +profile_radius +profile_crest
			+profile_less +profile_tries +profile_room +cross_grade +bump_slope)))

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
	;up; but a few of its bends, of the seed, a lean of their own, between
	;+lean_least and +lean_most of it, nearer the most by +lean_bias, at
	;most +reverse_most and each kerbed bend so by +reverse_share, the lean
	;turning over smoothly into and out of each
	(defq n (length ks) flip (fill (doubles) n +double_1) picks (iso-picks (+ seed +reverse_seed) 64)
		leans (iso-picks (+ seed +reverse_seed 1) 64) reversed 0 banks (doubles))
	(each (lambda ((i0 i1))
			(when (and (< reversed +reverse_most) (< (elem-get picks (% (!) 64)) +reverse_share))
				(setq reversed (inc reversed))
				(defq lean (+ +lean_least (* (- +lean_most +lean_least)
					(exp (* +lean_bias (log (max (elem-get leans (% (!) 64)) +lean_floor)))))))
				(each! (lambda () (elem-set flip (% (!) n) lean)) '() i0 i1)))
		(circuit-runs ks (# (> (abs %0) (const (/ +double_1 +kerb_radius))))))
	(times +reverse_passes (setq flip (profile-box flip +reverse_ease)))
	(each (lambda (k f) (push banks (* f (max (neg +bank_max) (min +bank_max (* +bank_gain (neg k))))))) ks flip)
	banks)

(defun circuit-gravel-depth (trap i n)
	; (circuit-gravel-depth trap i n) -> depth
	;how deep a trap is at sample i, deepest at its turn in and narrowing to
	;its exit, 0 outside it, easing in from 0 over +gravel_in samples and
	;out to 0 over +gravel_out, so what stands on its edge curves round it
	(bind '(i0 i1 & deep) trap)
	(defq at (% (+ (- i i0) n n) n) span (- i1 i0))
	(cond
		((> at span) +double_0)
		(:t (defq u (/ (n2d at) (n2d span))
				ease (min +double_1 (/ (n2d at) (n2d +gravel_in)) (/ (n2d (- span at)) (n2d +gravel_out))))
			(* (* ease ease (- +double_3 (* +double_2 ease)))
				(+ +gravel_exit (* (- deep +gravel_exit) (- +double_1 (* u u))))))))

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

;what each crossing of a circuit is, of its seed: :bridge, the road over
;on a bridge and the road under between walls, or :stack, the road over
;on a bridge and the road under in a tunnel; :stack only where no trap,
;other crossing or start is within +stack_room either way of it on
;either road, its tunnel's room, and where it crosses as squarely as
;+stack_steep, the sine of its angle, a shallower one a bridge over the
;road with its columns further apart
(defun circuit-cross-kinds (n txs tzs start crosses gravel seed)
	; (circuit-cross-kinds n txs tzs start crosses gravel seed) -> (:bridge | :stack ...)
	(defq picks (iso-picks (+ seed +structure_seed 1) (max 1 (length crosses)))
		near (lambda (a b) (< (curve-apart a b n) +stack_room))
		near_run (lambda (a (g0 g1 &ignore))
			(defq len (- g1 g0) d (% (+ (- a g0) n n) n))
			(or (<= d len) (< (min (- d len) (- n d)) +stack_room))))
	(map (lambda ((i j))
			(defq at (!))
			(if (and (< (elem-get picks at) +stack_share) (>= (curve-sine txs tzs i j) +stack_steep)
					(notany (lambda (r)
							(or (near r start)
								(some (lambda ((a b)) (and (/= a i) (or (near r a) (near r b)))) crosses)
								(some (# (near_run r %0)) gravel)))
						(list i j)))
				:stack :bridge))
		crosses))

;the tunnels and bridges of a circuit, of its seed, where nothing else is
(defun circuit-structures (n start crosses gravel seed)
	; (circuit-structures n start crosses gravel seed) -> ((kind i0 i1) ...)
	;up to +structures_most tunnels and as many bridges, :tunnel or :bridge,
	;from sample i0 to i1, i1 past n if it runs over the loop's start: each
	;at a place of the seed or the first after it with room for it, kept
	;+structure_clear from the crossings, the start, the traps and each
	;other; one with no room nowhere
	(defq busy (fill (doubles) n +double_0) out (list) picks (iso-picks (+ seed +structure_seed) (* 6 +structures_most))
		mark (lambda (i0 i1)
			(each! (lambda () (elem-set busy (% (+ (!) n n) n) +double_1)) '() (- i0 +structure_clear) (+ i1 +structure_clear 1))))
	(each (lambda ((i j)) (mark i i) (mark j j)) crosses)
	(mark start start)
	(each (lambda ((i0 i1 &ignore)) (mark i0 i1)) gravel)
	(times (* 2 +structures_most)
		(defq s (!) kind (if (< s +structures_most) :tunnel :bridge)
			long (n2i (circuit-pick (if (eql kind :tunnel) +tunnel_long +bridge_long) (elem-get picks (+ s (* 2 +structures_most)))))
			from (n2i (* (n2d n) (elem-get picks (+ s (* 4 +structures_most))))) runs (fill (list) n 0) run 0)
		(when (< (elem-get picks s) +structure_share)
			;how many free samples from each on, round the loop
			(defq k (* 2 n))
			(while (> k 0)
				(setq k (dec k) run (if (> (elem-get busy (% k n)) +double_0) 0 (min n (inc run))))
				(elem-set runs (% k n) run))
			(while (and (< k n) (< (elem-get runs (% (+ from k) n)) long)) (setq k (inc k)))
			(when (< k n)
				(defq i0 (% (+ from k) n) i1 (+ i0 long -1))
				(push out (list kind i0 i1))
				(mark i0 i1))))
	out)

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
			(bind '(xs zs) (curve-dense (curve-controls shape lobes points radius spread skew (slice picks 12 -1)
				+control_wander +knot_wide (if (= lobes 3) +ring_swell_3 +ring_swell_5)) +circuit_fine +circuit_fine_most))
			(task-slice)
			(bind '(xs zs step) (curve-resample xs zs +circuit_step))
			(task-slice)
			(bind '(xs zs step) (curve-round xs zs step +circuit_step +round_least +round_span +round_look +round_passes))
			(task-slice)
			(bind '(txs tzs ks) (curve-ways xs zs step +circuit_smooth))
			(task-slice)
			(defq n (length xs) cell +grid_cell grid (curve-grid xs zs cell)
				far (n2i (/ +clear_far step)) crosses (curve-crosses xs zs grid cell far)
				sharpest (reduce (# (max %0 (abs %1))) ks +double_0))
			(task-slice)
			(when (and (<= sharpest (/ +double_1 least))
					(curve-smooth? xs zs +kink_cos)
					(= (length crosses) (circuit-crossings shape lobes))
					(circuit-steep? txs tzs crosses)
					(curve-clear? xs zs grid cell (* +clear_widths width) far crosses (n2i (/ +cross_near step))))
				(defq land (circuit-land (doubles (* +land_shift (elem-get picks 0)) (* +land_shift (elem-get picks 1))) hills))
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
				;each crossing a bridge, or a bridge over a tunnel, its roads
				;further apart, then its heights to clear them
				(defq kinds (circuit-cross-kinds n txs tzs start crosses gravel (+ seed (* tries 7919)))
					hs (circuit-heights n step hills grade crosses kinds (+ seed (* tries 7919))))
				(setq out (scatter (Emap) :seed seed :tries tries :shape shape :lobes lobes
					:n n :step step :length (* step (n2d n)) :width width :start start
					:xs xs :zs zs :txs txs :tzs tzs :ks ks :hs hs :banks (circuit-banks ks seed)
					:land land :crosses crosses :cross_kinds kinds :kerbs kerbs :chevrons chevrons :gravel gravel :straights straights
					:structures (circuit-structures n start crosses gravel (+ seed (* tries 7919))))))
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
(export-symbols '(+cross_clear +stack_clear +clear_far +kink_cos +stack_span +structure_clear circuit-structures circuit-crossings circuit-make circuit-land circuit-key circuit-seed circuit-spec circuit-gravel-depth circuit-ground circuit-woods +kerb_wide))
(env-pop)
