;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive's chunks, and the job a child of its farm does to make one. Each
; is of the circuit's seed and its place alone, circuit.inc, so it is the
; same made by any child, in any order, and again after it was let go of.
;
; A chunk of land is a square of the world at a level of detail, its
; level, +chunk_cells cells each way: +chunk_base across at level 0, each
; level twice as big and as coarse, so the land near the eye is fine and
; that to the horizon a few big chunks. Its heights are the ground's,
; land.shader, carved to the road: under it and its shoulders just under
; it, flat gravel in its traps, and past them a cutting's slope down to it
; or a bank's up to it, no steeper than +cut_slope and +fill_slope; under
; a bridge the land is left as it is, only kept under the deck. A skirt
; hangs from its edges, so where it meets a coarser chunk there is no
; crack to see through.
;
; A piece of the road is +road_piece samples of it, the road and its
; kerbs, and where it stands high over the land a bridge: the deck's
; sides and under it, and columns down to the ground.
;
; Each is sent back with its bounds, a box, for the app to draw only
; what is in view, lib/math/view.inc. A child gives way to the other
; tasks of its node often, (task-slice), a row or a sample at a time:
; a node's tasks take turns, and the music's player may be one of them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/consts/numbers.inc")
(import "./circuit.inc")
(import "./trees.inc")

;a chunk for a child to make: the app's number of it, a land or a road
;piece, the level of a land, the circuit's seed, and where: a land's
;place in its level's grid, or the number of a road piece
(structure +chunk +job_size
	(uint id kind level seed)
	(int x z))

;its answer: how many bytes its mesh is; then the box it is in, six
;doubles, least x y z then most, its mesh as the shaders want it, and a
;land's trees, all of them one mesh, as theirs want it
(structure +chunk_reply +job_reply_size
	(uint id mesh)
	(offset data))

(defq +chunk_land 0 +chunk_road 1
	;the cells of a chunk each way, how big one is at level 0, and how many
	;levels, the last a few chunks to the horizon
	+chunk_cells 32 +chunk_base (n2d 128) +chunk_levels 7
	;the samples of a piece of the road
	+road_piece 64
	;the levels of land that have trees, their meshes the finer the nearer;
	;past them the land is the colour of the woods, land_lit.shader
	+tree_levels 2
	;a vertex of the land: x y z 1, its normal, and how much it is gravel
	;and verge; of the road: x y z 1, its normal, how far along and across
	;the road, and 1 for concrete
	+land_floats 9 +road_floats 10)

;module
(env-push)

;the shoulder past the road's edge, how far under the road the land is
;kept under it and the shoulders, under its gravel, and under a deck; a
;cutting's slope and a bank's, the rise of a metre across; how far past
;the shoulders and the gravel they may reach
(defq +shoulder (n2d 1.5) +under (n2d 0.3) +gravel_under (n2d 0.4) +deck_under (n2d 2.5)
	;how much further under the road the land of a coarser chunk is, a
	;metre of its cell over the finest's
	+under_cell (n2d 0.06) +under_fine (n2d 4) +cut_slope (n2d 1.2) +fill_slope (n2d 0.7) +slope_reach (n2d 24)
	;how deep a skirt hangs, in cells
	+skirt_cells (n2d 1.5)
	;how wide a kerb is; how deep a deck's girder, how far apart its
	;columns, in samples, and how wide one is
	+kerb_wide (n2d 1.2) +deck_deep (n2d 2) +column_apart 12 +column_half (n2d 1.1)
	;a bridge's parapet: how far past the kerb's place, how thick, how high
	+wall_gap (n2d 0.6) +wall_thick (n2d 0.4) +wall_high (n2d 0.9)
	;how far down its outer face the parapet's paint goes, the rest the
	;girder's concrete; and a vertex's kind past the road, concrete or the
	;parapet's blocks
	+wall_band (n2d 0.3) +concrete +double_1 +painted +double_2
	;how high over the land the road is a bridge at least, lower it is on a
	;bank of earth, as a circuit's would be
	+bridge_least (n2d 6)
	;how far either way of a crossing the road over is a bridge, and has no
	;column, in samples; how far into the ground a column goes, under the
	;land of any chunk, however coarse
	+cross_span 25 +cross_open 9 +column_sink (n2d 12)
	;how far from a bridge's end its parapet and girder take to rise to
	;their full height, in samples, and the least depth of its girder
	+ramp_samples 10 +deck_least (n2d 0.05)
	;the trees: how far apart their spots are, how far into its spot a tree
	;may be and how far it wanders, the range of a hash, how thick the woods
	;are from and how quickly, how likely a tree where they are thickest and
	;where there are none, how steep a slope may be, how far its foot is
	;sunk, and how tall each kind is, least and most
	+tree_cell (n2d 13) +tree_jitter (n2d 0.1) +tree_spread (n2d 0.8) +hash_range (n2d 16777216)
	+woods_from (n2d 0.42) +woods_gain (n2d 5) +woods_most (n2d 0.85) +lone_trees (n2d 0.02)
	+tree_steep (n2d 0.6) +tree_sink (n2d 0.3) +tree_heights ''((10 20) (8 15) (14 22) (3 6))
	;of the woods' trees, the share up to each of conifers, broadleaves and
	;poplars, the rest bushes; and of the lone trees, broadleaves and poplars
	+woods_conifer (n2d 0.45) +woods_broadleaf (n2d 0.85) +woods_poplar (n2d 0.95)
	+lone_broadleaf +double_1/2 +lone_poplar (n2d 0.7)
	;how far a bush, a broadleaf's crown with no trunk, is sat down, of its
	;height, the foot of its crown on the land
	+bush_sit (n2d 0.35)
	;how far along a sample's slab reaches, of its step, more by how far out
	;it is in its bend; how far into the bend's inside, of its radius
	+slab_spread (n2d 0.55) +bend_inside (n2d 0.9)
	;the bounds of a height not carved
	+no_lo (n2d -1000000) +no_hi (n2d 1000000))

(defun chunk-side-runs (c key runs)
	; (chunk-side-runs c key runs) -> (left right)
	;of runs (i0 i1 side ...) of the circuit, each sample's on each side, a
	;doubles of 1 for in one or 0, kept in the circuit by key; for gravel
	;its depth there
	(unless (defq out (. c :find key))
		(defq n (. c :find :n) left (fill (doubles) n +double_0) right (fill (doubles) n +double_0))
		(each (lambda (run)
				(bind '(i0 i1 side &ignore) run)
				(defq at (if (> side 0) left right))
				(each! (lambda ()
						(defq i (% (+ (!) n n) n)
							v (if (eql key :gravel_sides) (circuit-gravel-depth run i n) +double_1))
						(elem-set at i (max (elem-get at i) v)))
					'() i0 (inc i1)))
			runs)
		(. c :insert key (setq out (list left right))))
	out)

(defun chunk-grounds (c)
	; (chunk-grounds c) -> doubles
	;the ground under each sample of the road, kept in the circuit
	(unless (defq out (. c :find :grounds))
		(defq land (. c :find :land) xs (. c :find :xs) zs (. c :find :zs) out (doubles))
		(times (length xs)
			(push out (circuit-ground (elem-get xs (!)) (elem-get zs (!)) land))
			(if (= (logand (!) 255) 0) (task-slice)))
		(. c :insert :grounds out))
	out)

(defun chunk-bridges (c)
	; (chunk-bridges c) -> doubles
	;each sample of the road a bridge or not, kept in the circuit: 0 not, 1
	;a bridge, 2 a bridge with no column under it. A bridge where the road
	;is +bridge_least or more over the land, lower it is on a bank, and the
	;road over at a crossing
	;+cross_span samples either way of it whatever its height, no column
	;in the middle +cross_open of them, where the road under goes. Under a
	;bridge the land is never banked up to the road, only kept under its
	;deck, so nothing dams the road under
	(unless (defq out (. c :find :bridges))
		(defq hs (. c :find :hs) grounds (chunk-grounds c) n (length hs) out (doubles))
		(times n (push out (if (> (- (elem-get hs (!)) (elem-get grounds (!))) +bridge_least) +double_1 +double_0)))
		(each (lambda ((i j))
				(defq over (if (>= (elem-get hs i) (elem-get hs j)) i j))
				(each! (lambda ()
						(defq k (% (+ (!) n n) n))
						(elem-set out k (if (<= (abs (- (!) over)) +cross_open) +double_2 (max (elem-get out k) +double_1))))
					'() (- over +cross_span) (+ over +cross_span 1)))
			(. c :find :crosses))
		(. c :insert :bridges out))
	out)

(defun chunk-ramps (c)
	; (chunk-ramps c) -> doubles
	;how much of its full height a bridge's parapet and girder have at each
	;sample, kept in the circuit: 0 off a bridge, rising from 0 at its ends
	;to 1 +ramp_samples in, so they angle up out of the ground at one end
	;and down into it at the other
	(unless (defq out (. c :find :ramps))
		(defq bridges (chunk-bridges c) n (length bridges) out (fill (doubles) n +double_0) start :nil)
		;a run starting at the loop's start is found from where one ends
		(defq from (some (# (if (= %0 +double_0) (!))) bridges))
		(when from
			(each! (lambda ()
					(defq k (% (!) n) on (> (elem-get bridges k) +double_0))
					(cond
						((and on (not start)) (setq start (!)))
						((and (not on) start)
							(defq len (- (!) start))
							(each! (lambda ()
									(defq d (min (- (!) start) (- (+ start len -1) (!))))
									(elem-set out (% (!) n) (min +double_1 (/ (n2d d) (n2d +ramp_samples)))))
								'() start (!))
							(setq start :nil))))
				'() (inc from) (+ from n 1)))
		(. c :insert :ramps out))
	out)

(defun chunk-carve (c x0 z0 cell v los his gravels verges)
	; (chunk-carve c x0 z0 cell v los his gravels verges)
	;the bounds of the heights of a grid of v by v places, the first at x0
	;z0, cell apart, that the road wants: each sample of the road that may
	;reach it, and of its slab across the road, the places in it
	(bind '(xs zs txs tzs ks hs banks) (map (# (. c :find %0)) '(:xs :zs :txs :tzs :ks :hs :banks)))
	(bind '(gl gr) (chunk-side-runs c :gravel_sides (. c :find :gravel)))
	(defq n (length xs) step (. c :find :step) hw (* (. c :find :width) +double_1/2) e (+ hw +shoulder)
		ramps (chunk-ramps c) far (* cell (n2d (dec v))) last (dec v)
		;the coarser the chunk the further under the road its land, so far
		;off neither its slopes between its places nor the depth's grain
		;bring it up through the road
		under (+ +under (* +under_cell (max +double_0 (- cell +under_fine))))
		gravel_under (+ +gravel_under (- under +under)))
	(times n
		(defq i (!) x (elem-get xs i) z (elem-get zs i)
			reach (+ e (max (elem-get gl i) (elem-get gr i)) cell +slope_reach))
		(when (and (> x (- x0 reach)) (< x (+ x0 far reach)) (> z (- z0 reach)) (< z (+ z0 far reach)))
			;a node's tasks take turns: the music's player may be on this one
			(task-slice)
			(defq tx (elem-get txs i) tz (elem-get tzs i) nx (neg tz) nz tx k (elem-get ks i) ak (abs k)
				h (elem-get hs i) bank (elem-get banks i)
				;a bridge's ends sit on the bank: the land is banked up under them
				;as under the road, and left alone only where its parapet and
				;girder are whole, (chunk-ramps)
				bridge (>= (elem-get ramps i) +double_1)
				;the places of the grid its slab may hold
				rx (+ (* (abs nx) reach) step) rz (+ (* (abs nz) reach) step)
				i0 (max 0 (n2i (floor (/ (- x rx x0) cell)))) i1 (min last (n2i (ceil (/ (+ (- x x0) rx) cell))))
				j0 (max 0 (n2i (floor (/ (- z rz z0) cell)))) j1 (min last (n2i (ceil (/ (+ (- z z0) rz) cell)))))
			(each! (lambda ()
					(defq j (!) dz (- (+ z0 (* (n2d j) cell)) z))
					(each! (lambda ()
							(defq dx (- (+ x0 (* (n2d (!)) cell)) x)
								a (+ (* dx tx) (* dz tz)) d (+ (* dx nx) (* dz nz)) ad (abs d))
							;in this sample's slab, not past the middle of its bend
							(when (and (<= ad reach) (<= (abs a) (* step (+ +slab_spread (* ak ad))))
									(or (<= (* d k) +double_0) (< (* ad ak) +bend_inside)))
								(defq q (+ (* j v) (!)) hr (+ h (* bank (max (neg hw) (min hw d))))
									g (if (> d +double_0) (elem-get gl i) (elem-get gr i)))
								(cond
									((<= ad e)
										(elem-set verges q +double_1)
										(cond
											(bridge (elem-set his q (min (elem-get his q) (- hr +deck_under))))
											(:t (defq to (- hr under))
												(elem-set his q (min (elem-get his q) to))
												(elem-set los q (max (elem-get los q) to)))))
									((<= ad (+ e g))
										(elem-set gravels q +double_1)
										(defq to (- hr gravel_under))
										(elem-set his q (min (elem-get his q) to))
										(unless bridge (elem-set los q (max (elem-get los q) to))))
									;flat a cell more, so no triangle from under the road to the
									;slope rises through its edge
									((<= ad (+ e g cell))
										(defq to (- hr under))
										(elem-set his q (min (elem-get his q) to))
										(unless bridge (elem-set los q (max (elem-get los q) to))))
									(:t (defq off (- ad e g cell) to (- hr under))
										(elem-set his q (min (elem-get his q) (+ to (* off +cut_slope))))
										(unless bridge (elem-set los q (max (elem-get los q) (- to (* off +fill_slope)))))))))
						'() i0 (inc i1)))
				'() j0 (inc j1)))))

(defun chunk-hash (h)
	; (chunk-hash h) -> num
	;the next hash of a hash, 0 to 0x7fffffff
	(logand (+ (* (logand h 0x7fffffff) 1103515245) 12345) 0x7fffffff))

(defun chunk-trees (c x0 z0 size cell v hs los his)
	; (chunk-trees c x0 z0 size cell v hs los his) -> (places top)
	;the trees of a chunk of land, each kind's a floats, (x y z size cos sin
	;tint 0) a tree, for trees.shader, and the highest top of them. A spot
	;of the world every +tree_cell each way, its own of the seed, so the
	;same tree at every level: a tree there by chance, the more likely the
	;thicker the woods, land.shader, its place in its spot, kind, size,
	;turn and tint of chance too. None on what the road carved, nor where
	;the land is steep, as the chunk's heights hs of v by v places cell
	;apart from a cell before x0 z0 have it. Its foot on the ground, a
	;little sunk
	(defq land (. c :find :land) seed (. c :find :seed) gx (- x0 cell) gz (- z0 cell) last (- v 2)
		places (map! (lambda () (floats)) '() 0 +tree_kinds) top +no_lo
		i0 (n2i (ceil (/ x0 +tree_cell))) i1 (n2i (ceil (/ (+ x0 size) +tree_cell)))
		j0 (n2i (ceil (/ z0 +tree_cell))) j1 (n2i (ceil (/ (+ z0 size) +tree_cell))))
	(each! (lambda ()
			(defq j (!))
			(each! (lambda ()
					(defq h (chunk-hash (logxor (* (!) 73856093) (* j 19349663) seed)) picks (list))
					(times 6 (push picks (/ (n2d (>> (setq h (chunk-hash h)) 7)) +hash_range)))
					(bind '(rx rz rt rk rs ry) picks)
					(defq px (* (+ (n2d (!)) +tree_jitter (* rx +tree_spread)) +tree_cell)
						pz (* (+ (n2d j) +tree_jitter (* rz +tree_spread)) +tree_cell)
						w (circuit-woods px pz land) thick (max +double_0 (min +double_1 (* (- w +woods_from) +woods_gain))))
					(when (< rt (+ +lone_trees (* thick +woods_most)))
						(defq fx (/ (- px gx) cell) fz (/ (- pz gz) cell)
							ix (max 1 (min last (n2i (floor fx)))) iz (max 1 (min last (n2i (floor fz))))
							q (+ (* iz v) ix) ax (- fx (n2d ix)) az (- fz (n2d iz))
							sx (- (elem-get hs (inc q)) (elem-get hs (dec q))) sz (- (elem-get hs (+ q v)) (elem-get hs (- q v))))
						(when (and (= (elem-get los q) +no_lo) (= (elem-get his q) +no_hi)
								(= (elem-get los (inc q)) +no_lo) (= (elem-get his (+ q v 1)) +no_hi)
								(< (+ (* sx sx) (* sz sz)) (* +tree_steep +tree_steep +double_4 cell cell)))
							;its foot on this chunk's land, which it is drawn with and no
							;other, on the triangle of the cell the mesh has there, not the
							;ground of the noise, which the triangles of a coarse cell are
							;over in a dip and under on a rise
							(defq h00 (elem-get hs q) h11 (elem-get hs (+ q v 1))
								y (if (>= ax az)
									(+ h00 (* ax (- (elem-get hs (inc q)) h00)) (* az (- h11 (elem-get hs (inc q)))))
									(+ h00 (* az (- (elem-get hs (+ q v)) h00)) (* ax (- h11 (elem-get hs (+ q v))))))
								kind (cond
									((> thick +double_1/2)
										(cond ((< rk +woods_conifer) +tree_conifer) ((< rk +woods_broadleaf) +tree_broadleaf)
											((< rk +woods_poplar) +tree_poplar) (+tree_bush)))
									((< rk +lone_broadleaf) +tree_broadleaf) ((< rk +lone_poplar) +tree_poplar) (+tree_bush)))
							(bind '(lo hi) (elem-get +tree_heights kind))
							(defq high (+ (n2d lo) (* rs (n2d (- hi lo)))) a (* ry +double_2pi))
							;a bush is a crown with no trunk, sat down on the land
							(if (= kind +tree_bush) (setq y (- y (* high +bush_sit))))
							(push (elem-get places kind) (n2f px) (n2f (- y +tree_sink)) (n2f pz) (n2f (* high +double_1/2))
								(n2f (cos a)) (n2f (sin a)) (n2f rx) +float_0)
							(setq top (max top (+ y high))))))
				'() i0 i1)
			(task-slice))
		'() j0 j1)
	(list places top))

(defun chunk-land (c level cx cz)
	; (chunk-land c level cx cz) -> (box verts places)
	;a chunk of land, its box and its mesh, and its trees if it is one of
	;the nearer levels, (chunk-trees), else none
	(defq size (* +chunk_base (n2d (<< 1 level))) cells +chunk_cells cell (/ size (n2d cells))
		x0 (* (n2d cx) size) z0 (* (n2d cz) size) v (+ cells 3) vv (* v v) land (. c :find :land)
		;one place more all round, for the slopes at the edges
		gx (- x0 cell) gz (- z0 cell) hs (doubles)
		los (fill (doubles) vv +no_lo) his (fill (doubles) vv +no_hi)
		gravels (fill (doubles) vv +double_0) verges (fill (doubles) vv +double_0))
	(times v (defq z (+ gz (* (n2d (!)) cell)))
		(times v (push hs (circuit-ground (+ gx (* (n2d (!)) cell)) z land)))
		(task-slice))
	(chunk-carve c gx gz cell v los his gravels verges)
	(times vv (elem-set hs (!) (min (max (elem-get hs (!)) (elem-get los (!))) (elem-get his (!)))))
	;the mesh: two triangles a cell, then the skirts, each place its height,
	;its normal of the slope across it, its gravel and verge
	(defq out (cap (* (+ (* cells cells) (* 4 cells)) 6 +land_floats) (doubles)) lo +no_hi hi +no_lo
		two (* +double_2 cell) skirt (* cell +skirt_cells))
	(defq put (lambda (i j drop)
		(defq q (+ (* (inc j) v) (inc i)) y (elem-get hs q)
			sx (- (elem-get hs (dec q)) (elem-get hs (inc q))) sz (- (elem-get hs (- q v)) (elem-get hs (+ q v)))
			s (recip (sqrt (+ (* sx sx) (* two two) (* sz sz)))))
		(push out (+ x0 (* (n2d i) cell)) (- y drop) (+ z0 (* (n2d j) cell)) +double_1
			(* sx s) (* two s) (* sz s) (elem-get gravels q) (elem-get verges q))))
	(times cells (defq j (!))
		(times cells (defq i (!))
			(put i j +double_0) (put (inc i) j +double_0) (put (inc i) (inc j) +double_0)
			(put i j +double_0) (put (inc i) (inc j) +double_0) (put i (inc j) +double_0))
		(task-slice))
	(times cells (defq k (!))
		(each (lambda ((ai aj bi bj))
				(put ai aj +double_0) (put bi bj +double_0) (put bi bj skirt)
				(put ai aj +double_0) (put bi bj skirt) (put ai aj skirt))
			(list (list k 0 (inc k) 0) (list k cells (inc k) cells) (list 0 k 0 (inc k)) (list cells k cells (inc k)))))
	(times (inc cells) (defq j (!))
		(times (inc cells) (defq y (elem-get hs (+ (* (inc j) v) (inc (!)))))
			(setq lo (min lo y) hi (max hi y))))
	(bind '(places top) (if (< level +tree_levels)
		(chunk-trees c x0 z0 size cell v hs los his)
		(list (list) +no_lo)))
	(list (doubles x0 (- lo skirt) z0 (+ x0 size) (max hi top) (+ z0 size)) out places))

(defun chunk-road (c piece)
	; (chunk-road c piece) -> (box verts)
	;a piece of the road: the road and its kerbs, a strip across it at each
	;sample; and a bridge's deck and columns where it stands high
	(bind '(xs zs txs tzs hs banks) (map (# (. c :find %0)) '(:xs :zs :txs :tzs :hs :banks)))
	(bind '(kl kr) (chunk-side-runs c :kerb_sides (. c :find :kerbs)))
	(defq n (length xs) step (. c :find :step) hw (* (. c :find :width) +double_1/2) grounds (chunk-grounds c)
		bridges (chunk-bridges c) ramps (chunk-ramps c)
		s0 (* piece +road_piece) s1 (min n (+ s0 +road_piece)) out (doubles) lo (doubles) hi (doubles)
		box_lo (doubles +no_hi +no_hi +no_hi) box_hi (doubles +no_lo +no_lo +no_lo))
	(defq at (lambda (i d drop)
		;the place across the road at sample i, d to the left, so far under
		;it, and its normal
		(defq i (% i n) tx (elem-get txs i) tz (elem-get tzs i) bank (elem-get banks i)
			grade (/ (- (elem-get hs (% (inc i) n)) (elem-get hs (% (+ i n -1) n))) (* +double_2 step))
			p (doubles (- (elem-get xs i) (* tz d)) (- (+ (elem-get hs i) (* bank (max (neg hw) (min hw d)))) drop)
				(+ (elem-get zs i) (* tx d)))
			up (vector-norm (doubles (+ (* bank tz) (neg (* grade tx))) +double_1 (- (neg (* bank tx)) (* grade tz)))))
		(setq box_lo (nums-min box_lo p) box_hi (nums-max box_hi p))
		(list p up)))
	(defq put (lambda ((p up) along across concrete)
		(push out (first p) (second p) (third p) +double_1 (first up) (second up) (third up) along across concrete)))
	(defq side-way (lambda (i side)
		;the way out of the road's side at sample i, level
		(defq i (% i n))
		(doubles (* (n2d side) (neg (elem-get tzs i))) +double_0 (* (n2d side) (elem-get txs i)))))
	(defq face (lambda (a b c2 d2 n0 n1 along0 along1 kind)
		;a face of a bridge, its normal its own, n0 at sample i and n1 at i1,
		;kind +concrete or +painted
		(quad (list (first a) n0) (list (first b) n0) (list (first c2) n1) (list (first d2) n1)
			along0 along1 +double_0 +double_0 kind)))
	(defq quad (lambda (a b c2 d2 along0 along1 across0 across1 concrete)
		(put a along0 across0 concrete) (put b along0 across1 concrete) (put c2 along1 across1 concrete)
		(put a along0 across0 concrete) (put c2 along1 across1 concrete) (put d2 along1 across0 concrete)))
	(each! (lambda ()
			(task-slice)
			(defq i (!) i1 (inc i) a0 (* (n2d i) step) a1 (* (n2d i1) step)
				;the road's columns across, the kerbs' outer edges where there are
				;kerbs, else on the road's edges
				cols0 (list (neg (+ hw (* +kerb_wide (elem-get kr (% i n))))) (neg hw) hw (+ hw (* +kerb_wide (elem-get kl (% i n)))))
				cols1 (list (neg (+ hw (* +kerb_wide (elem-get kr (% i1 n))))) (neg hw) hw (+ hw (* +kerb_wide (elem-get kl (% i1 n))))))
			(each! (lambda ()
					(defq k (!) d0 (elem-get cols0 k) e0 (elem-get cols0 (inc k)) d1 (elem-get cols1 k) e1 (elem-get cols1 (inc k)))
					(quad (at i d0 +double_0) (at i e0 +double_0) (at i1 e1 +double_0) (at i1 d1 +double_0)
						a0 a1 d0 e0 +double_0))
				'() 0 3)
			;a deck where the road is high over the land: past each kerb a strip
			;of concrete to a parapet wall, its face to the road, its top, and
			;its outer face down the girder's depth, and the girder's underside
			(when (and (> (elem-get bridges (% i n)) +double_0) (> (elem-get bridges (% i1 n)) +double_0))
				;the parapet's height, its paint's band and the girder's depth at
				;each end, less near a bridge's ends, (chunk-ramps)
				(defq wi (+ hw +kerb_wide +wall_gap) wo (+ wi +wall_thick) down (doubles +double_0 +double_-1 +double_0)
					f0 (elem-get ramps (% i n)) f1 (elem-get ramps (% i1 n))
					up0 (* f0 (neg +wall_high)) up1 (* f1 (neg +wall_high)) band0 (* f0 +wall_band) band1 (* f1 +wall_band)
					deep0 (max +deck_least (* f0 +deck_deep)) deep1 (max +deck_least (* f1 +deck_deep)))
				(each (lambda (side)
						(defq sd (n2d side) si (* sd wi) so (* sd wo)
							;the way out of this side, at each end
							out0 (side-way i side) out1 (side-way i1 side)
							in0 (nums-scale out0 +double_-1) in1 (nums-scale out1 +double_-1)
							k0 (if (> side 0) (last cols0) (first cols0))
							k1 (if (> side 0) (last cols1) (first cols1)))
						(quad (at i k0 +double_0) (at i si +double_0) (at i1 si +double_0) (at i1 k1 +double_0)
							a0 a1 k0 si +concrete)
						(face (at i si +double_0) (at i si up0) (at i1 si up1) (at i1 si +double_0) in0 in1 a0 a1 +painted)
						(quad (at i si up0) (at i so up0) (at i1 so up1) (at i1 si up1)
							a0 a1 si so +painted)
						(face (at i so up0) (at i so band0) (at i1 so band1) (at i1 so up1) out0 out1 a0 a1 +painted)
						(face (at i so band0) (at i so deep0) (at i1 so deep1) (at i1 so band1) out0 out1 a0 a1 +concrete))
					'(1 -1))
				(face (at i wo deep0) (at i (neg wo) deep0) (at i1 (neg wo) deep1) (at i1 wo deep1) down down
					a0 a1 +concrete)
				;a column down to the ground, a square one, under the middle
				(when (and (= 0 (% i +column_apart)) (< (elem-get bridges (% i n)) +double_2))
					(defq m (% i n) tx (elem-get txs m) tz (elem-get tzs m) cx (elem-get xs m) cz (elem-get zs m)
						top (- (elem-get hs m) +deck_deep) foot (- (elem-get grounds m) +column_sink)
						corners (map (lambda ((u w))
								(list (+ cx (* tx u) (neg (* tz w))) (+ cz (* tz u) (* tx w))))
							(list (list (neg +column_half) (neg +column_half)) (list +column_half (neg +column_half))
								(list +column_half +column_half) (list (neg +column_half) +column_half))))
					(each (lambda ((ax az) (bx bz))
							(defq outward (vector-norm (doubles (- bz az) +double_0 (- ax bx))))
							(quad (list (doubles ax top az) outward) (list (doubles ax foot az) outward)
								(list (doubles bx foot bz) outward) (list (doubles bx top bz) outward)
								top foot +double_0 +column_half +concrete)
							(setq box_lo (nums-min box_lo (doubles ax foot az))))
						corners (cat (rest corners) (list (first corners)))))))
		'() s0 s1)
	(list (cat box_lo box_hi) out))

;module
(export-symbols '(chunk-land chunk-road))
(env-pop)
