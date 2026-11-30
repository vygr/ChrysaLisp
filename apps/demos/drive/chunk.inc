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
; crack to see through. Each of its places has too the height and the
; normal its coarser chunk, the level up, has there, for the land's
; vertex shader to bring it to as it goes off towards where the two
; change places, so it never changes shape at once.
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

;a chunk for a child to make: the app's number of it, a land, a road
;piece or a land's shade, the level of a land, the circuit's seed, and
;where: a land's place in its level's grid, or the number of a road
;piece; and for a shade, the way to the sun, each of it times
;+sun_scale
(structure +chunk +job_size
	(uint id kind level seed)
	(int x z sun_x sun_y sun_z))

;its answer: how many bytes its mesh is; then the box it is in, six
;doubles, least x y z then most, its mesh as the shaders want it, and a
;land's trees, all of them one mesh, as theirs want it
(structure +chunk_reply +job_reply_size
	(uint id mesh)
	(offset data))

(defq +chunk_land 0 +chunk_road 1 +chunk_shade 2 +sun_scale (n2d 1000000)
	;the cells of a chunk each way, how big one is at level 0, and how many
	;levels, the last a few chunks to the horizon
	+chunk_cells 32 +chunk_base (n2d 128) +chunk_levels 7
	;the samples of a piece of the road
	+road_piece 64
	;the levels of land that have trees, their meshes the finer the nearer;
	;past them the land is the colour of the woods, land_lit.shader
	+tree_levels 3
	;a vertex of the land: x y z 1, its normal, and how much it is gravel
	;and verge; of the road: x y z 1, its normal, how far along and across
	;the road, and 1 for concrete
	+land_floats 13 +road_floats 10)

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
	;how high over the land the road is a bridge at least, and for how many
	;samples, lower or shorter it is on a bank of earth, as a circuit's
	;would be: long enough that its parapets, rising +ramp_samples at each
	;end, stand whole for a stretch, not two stubs
	+bridge_least (n2d 6) +bridge_shortest 30
	;how far either way of a crossing the road over is a bridge, and has no
	;column, in samples; how far under the lower of the ground and the road
	;a column goes, under the land of any chunk, however coarse or carved
	+cross_span 25 +cross_open 9 +column_sink (n2d 25)
	;how far from a bridge's end its parapet and girder take to rise to
	;their full height, in samples, and the least depth of its girder
	+ramp_samples 10 +deck_least (n2d 0.4)
	;the tunnels: how deep the ground over the road is for one, how near two
	;are joined and how long one is at least, in samples; the tube, how far
	;its walls are past the kerbs' place, how high its walls, how high its
	;arch over them, and how much land is kept over it; the levels of land
	;a portal's mouth is a hole in
	+tunnel_deep (n2d 12) +tunnel_gap 15 +tunnel_least 12
	+tube_side (n2d 1) +tube_wall (n2d 4.5) +tube_arch (n2d 2.5) +tube_crown (n2d 7) +tube_cover (n2d 1.5)
	+mouth_levels 2
	;the arch's steps; a road vertex's kind in a tunnel, its own more this;
	;a portal: its band of blocks round the arch, how far out to its sides
	;from the middle, how far over the arch at most, the least of its face
	;over the band, and how far over the land its top is, and how far down
	;into the land; how many samples of the road either way of a
	;portal its cutting is kept from cutting behind its face, and its tunnel
	;from keeping the land up in front of it
	+portal_guard 20
	;how far behind a portal's face the land its top comes up to is taken,
	;the row cut out at its line, a cell of the finest land, the land seen
	;near it
	+portal_behind (n2d 4)
	+tube_segs 8 +inside (n2d 4) +portal_band (n2d 0.8) +portal_wide (n2d 22) +portal_over (n2d 12) +portal_lip (n2d 0.3)
	+portal_deep (n2d 4)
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
	;the trees' shade on the land, a strip each: a vertex's floats, x y z 1,
	;where on its strip it is, -1 to 1 along and across, the shader making
	;it round and soft at its edge, and the normal of what it lies on, so
	;none is seen from under it; how high up a kind's crown its middle is and how
	;wide it is, of its height; how far over the land it is laid; how low
	;the sun is that
	;casts none, its height of the way to it; and how much longer its shade
	;is at most, as the sun goes down
	+shade_floats 9 +shade_crowns ''((0.45 0.22) (0.6 0.32) (0.62 0.16) (0.5 0.5))
	+shade_lift (n2d 0.12)
	;how many cells past a chunk's edge its land is carved for its shade, so
	;a strip that runs off it lies on the land as it is there; a bridge's
	;shade, across it how far out from its middle its edge is of the soft
	;edge the shader makes, and how many pieces it is cut into across, so
	;it follows what it falls on across as well as along; the most a quad
	;of a shade may be over or under what is under it and be kept, or that
	;of its length if more; a portal's, how far out at its far end, so it
	;is darkest at the face, and how many samples long at most; how many
	;steps down a ray along the sun at most, each a cell across, and how
	;many times the last is halved; how far under what casts a shade a road
	;must be to take it
	+shade_border 8 +shade_deck_edge (n2d 1) +shade_deck_cuts 4 +shade_hung (n2d 0.5) +shade_bow (n2d 0.04) +shade_face_edge (n2d 1) +shade_face_most 40 +shade_falls 64 +shade_halves 5 +shade_under (n2d 0.5) +shade_low (n2d 0.08) +shade_long (n2d 4)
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

(defun chunk-tunnels (c)
	; (chunk-tunnels c) -> (flags portals)
	;the road's tunnels, kept in the circuit: each sample 1 in one or 0,
	;and each tunnel's two portals, (i way), the sample at its end and the
	;way into it along the road, 1 or -1. A tunnel where the ground stands
	;over the road by +tunnel_deep or more, two that are nearly one joined,
	;one too short a cutting
	(unless (defq out (. c :find :tunnels))
		(defq hs (. c :find :hs) grounds (chunk-grounds c) n (length hs) runs (list) at :nil
			deep (map (# (> (- %0 %1) +tunnel_deep)) grounds hs)
			from (some (# (unless %0 (!))) deep))
		(when from
			;the runs of the loop, from a sample that is not in one, so none
			;is cut in two by the loop's start
			(each! (lambda ()
					(defq on (elem-get deep (% (!) n)))
					(cond
						((and on (not at)) (setq at (!)))
						((and (not on) at) (push runs (list at (dec (!)))) (setq at :nil))))
				'() (inc from) (+ from n 1))
			;those nearly one joined, then those too short dropped
			(defq joined (list))
			(each (lambda ((s e))
					(if (and (nempty? joined) (< (- s (second (last joined))) +tunnel_gap))
						(elem-set (last joined) 1 e)
						(push joined (list s e))))
				runs)
			(setq runs (filter (lambda ((s e)) (>= (- e s) +tunnel_least)) joined)))
		(defq flags (fill (doubles) n +double_0) portals (list))
		(each (lambda ((s e))
				(each! (lambda () (elem-set flags (% (!) n) +double_1)) '() s (inc e))
				(push portals (list (% s n) 1) (list (% e n) -1)))
			runs)
		(. c :insert :tunnels (setq out (list flags portals))))
	out)

(defun chunk-bridges (c)
	; (chunk-bridges c) -> doubles
	;each sample of the road a bridge or not, kept in the circuit: 0 not, 1
	;a bridge, 2 a bridge with no column under it. A bridge where the road
	;is +bridge_least or more over the land for +bridge_shortest samples or
	;more, lower or shorter it is on a bank, and the road over at a
	;crossing
	;+cross_span samples either way of it whatever its height, no column
	;in the middle +cross_open of them, where the road under goes, unless
	;the road under is in a tunnel there, the road over on the ground.
	;Under a bridge the land is never banked up to the road, only kept
	;under its deck, so nothing dams the road under
	(unless (defq out (. c :find :bridges))
		(defq hs (. c :find :hs) grounds (chunk-grounds c) n (length hs) out (fill (doubles) n +double_0)
			tunnels (first (chunk-tunnels c))
			high (map (# (> (- %0 %1) +bridge_least)) hs grounds)
			from (some (# (unless %0 (!))) high) at :nil)
		;the runs high enough, from a sample that is not in one, so none is
		;cut in two by the loop's start, those long enough bridges
		(when from
			(each! (lambda ()
					(defq on (elem-get high (% (!) n)))
					(cond
						((and on (not at)) (setq at (!)))
						((and (not on) at)
							(if (>= (- (!) at) +bridge_shortest)
								(each! (lambda () (elem-set out (% (!) n) +double_1)) '() at (!)))
							(setq at :nil))))
				'() (inc from) (+ from n 1)))
		(each (lambda ((i j))
				(defq over (if (>= (elem-get hs i) (elem-get hs j)) i j) under (if (= over i) j i))
				(if (= (elem-get tunnels under) +double_0) (each! (lambda ()
						(defq k (% (+ (!) n n) n))
						(elem-set out k (if (<= (abs (- (!) over)) +cross_open) +double_2 (max (elem-get out k) +double_1))))
					'() (- over +cross_span) (+ over +cross_span 1))))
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

(defun chunk-carve (c x0 z0 cell v los his gravels verges holes)
	; (chunk-carve c x0 z0 cell v los his gravels verges holes)
	;the bounds of the heights of a grid of v by v places, the first at x0
	;z0, cell apart, that the road wants: each sample of the road that may
	;reach it, and of its slab across the road, the places in it. Over a
	;tunnel the land is kept over its roof and not cut; round each portal
	;the places of its mouth are holes, 1, a cell of the land with one of
	;them not drawn, so it slopes not across the mouth, which the portal's
	;face covers, if holes is given
	(bind '(xs zs txs tzs ks hs banks) (map (# (. c :find %0)) '(:xs :zs :txs :tzs :ks :hs :banks)))
	(bind '(gl gr) (chunk-side-runs c :gravel_sides (. c :find :gravel)))
	(defq n (length xs) step (. c :find :step) hw (* (. c :find :width) +double_1/2) e (+ hw +shoulder)
		ramps (chunk-ramps c) far (* cell (n2d (dec v))) last (dec v)
		tunnels (first (chunk-tunnels c)) portals (second (chunk-tunnels c))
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
			(defq tx (elem-get txs i) tz (elem-get tzs i) nx (neg tz) nz tx k (elem-get ks i)
				ia (% (+ i n -1) n) ib (% (inc i) n)
				;how sharp it bends here, the smoothed sharpness or the turn
				;from the way before to the way after, whichever is sharper: a
				;tight bend's slabs, fanned by the smoothed alone, fall short
				;of each other on its outside, and leave places of the land
				;standing uncut there
				ak (max (abs k) (abs (/ (- (* (elem-get txs ia) (elem-get tzs ib)) (* (elem-get tzs ia) (elem-get txs ib)))
					(* +double_2 step))))
				h (elem-get hs i) bank (elem-get banks i)
				;a bridge's ends sit on the bank: the land is banked up under them
				;as under the road, and left alone only where its parapet and
				;girder are whole, (chunk-ramps)
				bridge (>= (elem-get ramps i) +double_1)
				tunnel (> (elem-get tunnels i) +double_0)
				over (+ h +tube_crown +tube_cover)
				;the portal nearest it, if near, its place and the way into the
				;tunnel: the cutting's samples cut and bank no place behind its
				;face, so the land stands whole over the face's top, and the
				;tunnel's cut those in front of it as the cutting's, keeping none
				;up in the mouth. The nearest only, as past the far end of a short
				;tunnel is behind its other portal too
				near +portal_guard guard :nil)
			(each (lambda ((p way))
					(when (< (defq apart (circuit-apart i p n)) near)
						(setq near apart guard (list (elem-get xs p) (elem-get zs p)
							(* (n2d way) (elem-get txs p)) (* (n2d way) (elem-get tzs p))))))
				portals)
			(defq
				;the places of the grid its slab may hold
				rx (+ (* (abs nx) reach) step) rz (+ (* (abs nz) reach) step)
				i0 (max 0 (n2i (floor (/ (- x rx x0) cell)))) i1 (min last (n2i (ceil (/ (+ (- x x0) rx) cell))))
				j0 (max 0 (n2i (floor (/ (- z rz z0) cell)))) j1 (min last (n2i (ceil (/ (+ (- z z0) rz) cell)))))
			;none if its slab is all off the grid, (each!) would go back from
			;past its edge
			(and (<= i0 i1) (<= j0 j1) (each! (lambda ()
					(defq j (!) dz (- (+ z0 (* (n2d j) cell)) z))
					(each! (lambda ()
							(defq dx (- (+ x0 (* (n2d (!)) cell)) x)
								a (+ (* dx tx) (* dz tz)) d (+ (* dx nx) (* dz nz)) ad (abs d))
							;how far past the portal's face into its tunnel, if near one
							(defq inward (if guard
								(progn (bind '(gx gz gtx gtz) guard)
									(+ (* (- (+ x dx) gx) gtx) (* (- (+ z dz) gz) gtz)))
								+double_0))
							;in this sample's slab, not past the middle of its bend, nor
							;the cutting's behind a portal's face
							(when (and (<= ad reach) (<= (abs a) (* step (+ +slab_spread (* ak ad))))
									(or (<= (* d k) +double_0) (< (* ad ak) +bend_inside))
									(or tunnel (<= inward +double_0)))
								(defq q (+ (* j v) (!)) hr (+ h (* bank (max (neg hw) (min hw d))))
									g (if (> d +double_0) (elem-get gl i) (elem-get gr i)))
								(cond
									;over a tunnel, the land kept over its roof, not cut
									((and tunnel (>= inward +double_0))
										(if (<= ad (+ e cell)) (elem-set los q (max (elem-get los q) over))))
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
	;the mouth of each portal, the places of the grid near it across the
	;tube and a cell more, marked 1 in front of the portal and 2 behind it:
	;a cell with both, that slopes across the mouth from the cutting up to
	;the land kept over the tube's roof, is a hole, (chunk-land); none
	;wholly in front, the cutting's floor beside the road, nor wholly
	;behind, the land over the tunnel
	(when holes
		(defq wide (+ hw +kerb_wide +tube_side cell) long (+ cell step) r (+ wide long))
		(each (lambda ((i way))
				(defq x (elem-get xs i) z (elem-get zs i) tx (elem-get txs i) tz (elem-get tzs i)
					i0 (max 0 (n2i (floor (/ (- x r x0) cell)))) i1 (min last (n2i (ceil (/ (+ (- x x0) r) cell))))
					j0 (max 0 (n2i (floor (/ (- z r z0) cell)))) j1 (min last (n2i (ceil (/ (+ (- z z0) r) cell)))))
				(and (<= i0 i1) (<= j0 j1) (each! (lambda ()
						(defq j (!) dz (- (+ z0 (* (n2d j) cell)) z))
						(each! (lambda ()
								(defq dx (- (+ x0 (* (n2d (!)) cell)) x))
								(defq a (* (n2d way) (+ (* dx tx) (* dz tz))))
								(and (>= a (neg long)) (<= a cell) (<= (abs (- (* dz tx) (* dx tz))) wide)
									(elem-set holes (+ (* j v) (!)) (if (> a +double_0) +double_2 +double_1))))
							'() i0 (inc i1)))
					'() j0 (inc j1))))
			portals)))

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

(defun land-grid (c gx gz cell v holes)
	; (land-grid c gx gz cell v holes) -> (hs los his gravels verges)
	;the heights of a grid of v by v places, the first at gx gz, cell
	;apart: the ground's, carved to the road, (chunk-carve)
	(defq vv (* v v) land (. c :find :land) hs (doubles)
		los (fill (doubles) vv +no_lo) his (fill (doubles) vv +no_hi)
		gravels (fill (doubles) vv +double_0) verges (fill (doubles) vv +double_0))
	(times v (defq z (+ gz (* (n2d (!)) cell)))
		(times v (push hs (circuit-ground (+ gx (* (n2d (!)) cell)) z land)))
		(task-slice))
	(chunk-carve c gx gz cell v los his gravels verges holes)
	(times vv (elem-set hs (!) (min (max (elem-get hs (!)) (elem-get los (!))) (elem-get his (!)))))
	(list hs los his gravels verges))

(defun land-normals (hs v cell)
	; (land-normals hs v cell) -> doubles
	;of a grid with a place more all round, each inner place's height and
	;its normal of the slope across it, four doubles each, row by row
	(defq out (doubles) two (* +double_2 cell))
	(each! (lambda ()
			(defq j (!))
			(each! (lambda ()
					(defq q (+ (* j v) (!)) sx (- (elem-get hs (dec q)) (elem-get hs (inc q)))
						sz (- (elem-get hs (- q v)) (elem-get hs (+ q v))) s (recip (sqrt (+ (* sx sx) (* two two) (* sz sz)))))
					(push out (elem-get hs q) (* sx s) (* two s) (* sz s)))
				'() 1 (dec v)))
		'() 1 (dec v))
	out)

(defun chunk-land (c level cx cz)
	; (chunk-land c level cx cz) -> (box verts places)
	;a chunk of land, its box and its mesh, and its trees if it is one of
	;the nearer levels, (chunk-trees), else none. Each place has too what
	;the chunk a level up has there: on one of its places, its height and
	;normal; between two, along a row, a column or the diagonal its cells
	;are cut on, their mean, as its triangles have it. The top level has
	;none up, its own
	(defq size (* +chunk_base (n2d (<< 1 level))) cells +chunk_cells cell (/ size (n2d cells))
		x0 (* (n2d cx) size) z0 (* (n2d cz) size) v (+ cells 3)
		holes (if (< level +mouth_levels) (fill (doubles) (* v v) +double_0)))
	;one place more all round, for the slopes at the edges
	(bind '(hs los his gravels verges) (land-grid c (- x0 cell) (- z0 cell) cell v holes))
	(defq fine (land-normals hs v cell) up (< level (dec +chunk_levels)) half (/ cells 2) cw (inc half)
		coarse (if up (land-normals (first (land-grid c (- x0 (* +double_2 cell)) (- z0 (* +double_2 cell))
			(* +double_2 cell) (+ half 3) :nil)) (+ half 3) (* +double_2 cell))))
	;the mesh: two triangles a cell, then the skirts. Each place's vertex
	;made the once, its height, its normal, its gravel and verge, and the
	;height and normal up, and one under it for a skirt at the edges; then
	;the triangles' corners joined in one, (cat)
	(defq skirt (* cell +skirt_cells) w (inc cells) last cells lo +no_hi hi +no_lo
		verts (list) skirts (list))
	(times w (defq j (!))
		(times w (defq i (!) q (* 4 (+ (* j w) i)) g (+ (* (inc j) v) (inc i)))
			(bind '(cy cnx cny cnz) (if up
				(progn (defq a (* 4 (+ (* (>> j 1) cw) (>> i 1))) b (* 4 (+ (* (+ (>> j 1) (logand j 1)) cw) (+ (>> i 1) (logand i 1)))))
					(map (# (* +double_1/2 (+ (elem-get coarse (+ a %0)) (elem-get coarse (+ b %0))))) '(0 1 2 3)))
				(map (# (elem-get fine (+ q %0))) '(0 1 2 3))))
			(defq x (+ x0 (* (n2d i) cell)) z (+ z0 (* (n2d j) cell)) y (elem-get fine q)
				nx (elem-get fine (inc q)) ny (elem-get fine (+ q 2)) nz (elem-get fine (+ q 3)) gr (elem-get gravels g) ve (elem-get verges g))
			(push verts (doubles x y z +double_1 nx ny nz gr ve cy cnx cny cnz))
			(push skirts (if (or (= i 0) (= j 0) (= i last) (= j last))
				(doubles x (- y skirt) z +double_1 nx ny nz gr ve (- cy skirt) cnx cny cnz)))))
	(defq corners (list) put (lambda (i j) (push corners (elem-get verts (+ (* j w) i))))
		hang (lambda (i j) (push corners (elem-get skirts (+ (* j w) i)))))
	(times cells (defq j (!))
		(times cells (defq i (!))
			;a cell across a portal's line left out, the portal's face over it
			(unless (and holes (defq q (+ (* (inc j) v) (inc i))
						marks (map (# (elem-get holes %0)) (list q (inc q) (+ q v) (+ q v 1))))
					(find +double_1 marks) (find +double_2 marks))
				(put i j) (put (inc i) j) (put (inc i) (inc j))
				(put i j) (put (inc i) (inc j)) (put i (inc j)))))
	(times cells (defq k (!))
		(each (lambda ((ai aj bi bj))
				;none from the edge of a portal's mouth, it would hang across it
				(unless (and holes (or (> (elem-get holes (+ (* (inc aj) v) (inc ai))) +double_0)
							(> (elem-get holes (+ (* (inc bj) v) (inc bi))) +double_0)))
					(put ai aj) (put bi bj) (hang bi bj)
					(put ai aj) (hang bi bj) (hang ai aj)))
			(list (list k 0 (inc k) 0) (list k cells (inc k) cells) (list 0 k 0 (inc k)) (list cells k cells (inc k)))))
	(task-slice)
	(defq out (apply (const cat) corners))
	;its box holds the land, fine and as it is brought to the level up
	(each! (lambda () (defq y (elem-get fine (* 4 (!)))) (setq lo (min lo y) hi (max hi y)))
		'() 0 (* (inc cells) (inc cells)))
	(if up (each! (lambda () (defq y (elem-get coarse (* 4 (!)))) (setq lo (min lo y) hi (max hi y)))
		'() 0 (* cw cw)))
	(bind '(places top) (if (< level +tree_levels)
		(chunk-trees c x0 z0 size cell v hs los his)
		(list (list) +no_lo)))
	(list (doubles x0 (- lo skirt) z0 (+ x0 size) (max hi top) (+ z0 size)) out places))

(defun chunk-shade (c level cx cz sun)
	; (chunk-shade c level cx cz sun) -> (box verts)
	;the shade on a chunk's land and road, the sun the way sun, a unit
	;doubles to it, none with the sun low. Each tree's from its trunk's
	;foot away from the sun, to the far end of its crown's shadow, its
	;middle cast down along the sun onto what it lands on, a quad as wide
	;as its crown, longer the lower the sun; and each piece of a bridge's
	;deck, cast down along the sun, cut across. Each point on what is under
	;what casts it, a little over it: the land, carved, or a road, or a
	;bridge's deck, the road laid on the chunk's grid first, its lowest and
	;highest over each place; and where on its strip it is, for the shader
	;to make it round and soft. A quad not whole on what is under it, over
	;a drop, or over a tunnel, left out whole
	(defq size (* +chunk_base (n2d (<< 1 level))) cells +chunk_cells cell (/ size (n2d cells))
		x0 (* (n2d cx) size) z0 (* (n2d cz) size) v (+ cells 3) vv (* v v) out (doubles)
		lo (doubles +no_hi +no_hi +no_hi) hi (doubles +no_lo +no_lo +no_lo))
	(bind '(sx sy sz) sun)
	(when (> sy +shade_low)
		(bind '(hs los his &ignore) (land-grid c (- x0 cell) (- z0 cell) cell v :nil))
		(bind '(places &ignore) (chunk-trees c x0 z0 size cell v hs los his))
		(bind '(xs zs rhs txs tzs banks) (map (# (. c :find %0)) '(:xs :zs :hs :txs :tzs :banks)))
		;the land, carved, +shade_border cells past the chunk's edges
		(defq v (+ cells 1 (* 2 +shade_border)) vv (* v v) gx (- x0 (* (n2d +shade_border) cell)) gz (- z0 (* (n2d +shade_border) cell)))
		(bind '(hs &ignore) (land-grid c gx gz cell v :nil))
		(defq land (. c :find :land) n (length xs) step (. c :find :step)
			hw (* (. c :find :width) +double_1/2) wr (+ hw +kerb_wide) wo (+ hw +kerb_wide +wall_gap +wall_thick)
			bridges (chunk-bridges c) grounds (chunk-grounds c) margin (+ wo step cell) frees (list)
			rlo (fill (doubles) vv +no_hi) rhi (fill (doubles) vv +no_lo) ilo (fill (list) vv -1) ihi (fill (list) vv -1)
			tunnels (first (chunk-tunnels c)) tw (+ hw +kerb_wide +tube_side cell) tubes (fill (list) vv :nil)
			in (lambda (x z m) (and (> x (- x0 m)) (< x (+ x0 size m)) (> z (- z0 m)) (< z (+ z0 size m)))))
		;the road laid on the grid: the lowest and highest road over each place,
		;and the sample of each; and the places over a tunnel, as wide as the
		;hole the land has at its portals
		(times n
			(defq i (!) x (elem-get xs i) z (elem-get zs i))
			(when (in x z margin)
				(defq tx (elem-get txs i) tz (elem-get tzs i) h (elem-get rhs i) bank (elem-get banks i)
					wide (if (> (elem-get bridges i) +double_0) wo wr) tube (= (elem-get tunnels i) 1)
					r (+ (if tube tw wide) step)
					i0 (max 0 (n2i (floor (/ (- x r gx) cell)))) i1 (min (dec v) (n2i (ceil (/ (+ (- x gx) r) cell))))
					j0 (max 0 (n2i (floor (/ (- z r gz) cell)))) j1 (min (dec v) (n2i (ceil (/ (+ (- z gz) r) cell)))))
				(each! (lambda ()
						(defq j (!) dz (- (+ gz (* (n2d j) cell)) z))
						(each! (lambda ()
								(defq dx (- (+ gx (* (n2d (!)) cell)) x) a (+ (* dx tx) (* dz tz)) d (- (* dz tx) (* dx tz)))
								(and tube (<= (abs a) step) (<= (abs d) tw) (elem-set tubes (+ (* j v) (!)) :t))
								(when (and (<= (abs a) step) (<= (abs d) wide))
									(defq q (+ (* j v) (!)) y (+ h (* bank (max (neg hw) (min hw d)))))
									(when (< y (elem-get rlo q)) (elem-set rlo q y) (elem-set ilo q i))
									(when (> y (elem-get rhi q)) (elem-set rhi q y) (elem-set ihi q i))))
							'() i0 (inc i1)))
					'() j0 (inc j1))))
		(task-slice)
		(defq
			;the land there, carved, of the chunk's grid where it is in it
			ground (lambda (x z)
				(defq fi (/ (- x gx) cell) fj (/ (- z gz) cell) i (n2i (floor fi)) j (n2i (floor fj)))
				(if (and (>= i 0) (>= j 0) (< i (dec v)) (< j (dec v)))
					;on the triangle of the cell the land draws there, its cells cut
					;on the diagonal from a place to the next along and across
					(progn (defq u (- fi (n2d i)) w (- fj (n2d j)) q (+ (* j v) i)
							h (elem-get hs q) h11 (elem-get hs (+ q v 1)))
						(if (>= u w)
							(+ h (* u (- (elem-get hs (inc q)) h)) (* w (- h11 (elem-get hs (inc q)))))
							(+ h (* w (- (elem-get hs (+ q v)) h)) (* u (- h11 (elem-get hs (+ q v)))))))
					(circuit-ground x z land)))
			;the road of sample i at a place, its height there of its slope along
			;and its lean across, if it is over it
			road (lambda (i x z)
				(defq dx (- x (elem-get xs i)) dz (- z (elem-get zs i)) tx (elem-get txs i) tz (elem-get tzs i)
					d (- (* dz tx) (* dx tz)) a (+ (* dx tx) (* dz tz))
					grade (/ (- (elem-get rhs (% (inc i) n)) (elem-get rhs (% (+ i n -1) n))) (* +double_2 step)))
				(if (<= (abs d) (if (> (elem-get bridges i) +double_0) wo wr))
					(+ (elem-get rhs i) (* grade a) (* (elem-get banks i) (max (neg hw) (min hw d))))
					+no_lo))
			;what is under a shade there, cast from no lower than below: the
			;land, or the highest road under below over the nearest place, of its
			;own height just there
			surface (lambda (x z below)
				(defq best (ground x z) i (n2i (floor (+ (/ (- x gx) cell) +double_1/2)))
					j (n2i (floor (+ (/ (- z gz) cell) +double_1/2))))
				(when (and (>= i 0) (>= j 0) (< i v) (< j v))
					(defq q (+ (* j v) i))
					(cond
						((and (>= (elem-get ihi q) 0) (< (elem-get rhi q) below))
							(setq best (max best (road (elem-get ihi q) x z))))
						((and (>= (elem-get ilo q) 0) (< (elem-get rlo q) below))
							(setq best (max best (road (elem-get ilo q) x z))))))
				best)
			;the normal of the land at the nearest place, its slope across it
			slope (lambda (x z)
				(defq i (max 1 (min (- v 2) (n2i (floor (+ (/ (- x gx) cell) +double_1/2)))))
					j (max 1 (min (- v 2) (n2i (floor (+ (/ (- z gz) cell) +double_1/2))))) q (+ (* j v) i))
				(vector-norm (doubles (- (elem-get hs (dec q)) (elem-get hs (inc q))) (* +double_2 cell)
					(- (elem-get hs (- q v)) (elem-get hs (+ q v))))))
			put (lambda (x z below u w) (lay x (surface x z below) z u w))
			;a point of a strip laid on what is there at a height, its normal
			;up on a road, the land's slope on the land
			lay (lambda (x y z u w) (push out (vert x y z u w)))
			vert (lambda (x y z u w)
				(defq p (doubles x (+ y +shade_lift) z)
					n (if (> y (+ (ground x z) +shade_lift)) (doubles +double_0 +double_1 +double_0) (slope x z)))
				(setq lo (nums-min lo p) hi (nums-max hi p))
				(doubles x (second p) z +double_1 u w (first n) (second n) (third n)))
			hl (sqrt (+ (* sx sx) (* sz sz))) ax (if (> hl +double_0) (/ (neg sx) hl) +double_0)
			az (if (> hl +double_0) (/ (neg sz) hl) +double_0) reach (/ hl sy) stretch (min +shade_long (/ +double_1 sy))
			;the plane of the road of sample j, its height at a place of its slope
			;along and its lean across, out past its edges
			plane (lambda (j x z)
				(defq dx (- x (elem-get xs j)) dz (- z (elem-get zs j)) tx (elem-get txs j) tz (elem-get tzs j)
					grade (/ (- (elem-get rhs (% (inc j) n)) (elem-get rhs (% (+ j n -1) n))) (* +double_2 step)))
				(+ (elem-get rhs j) (* grade (+ (* dx tx) (* dz tz)))
					(* (elem-get banks j) (max (neg hw) (min hw (- (* dz tx) (* dx tz)))))))
			;the plane of the road under a crossing's bridge at a place, of its
			;sample nearest it, within +cross_span of the crossing's, j, so it
			;follows the road round a bend under it
			under-plane (lambda (j x z)
				(defq best j far +no_hi)
				(each! (lambda ()
						(defq k (% (+ (!) n n) n) dx (- x (elem-get xs k)) dz (- z (elem-get zs k)) d (+ (* dx dx) (* dz dz)))
						(if (< d far) (setq far d best k)))
					'() (- j +cross_span) (+ j +cross_span 1))
				(plane best x z))
			;a point cast down along the sun from a height, where it lands, and
			;how high what is there is: onto the plane of the road under it, if
			;under, the road a crossing's bridge is over, out past its edges, or
			;what is there; where it lands found twice, the second of where the
			;first landed
			cast (lambda (x y z under)
				(defq below (- y +shade_under)
					onto (lambda (x z) (if under (under-plane under x z) (surface x z below))))
				(bind '(qx qz) (fall x y z onto))
				(defq off :nil)
				(if under (bind '(qx qz off) (on-road under qx qz)))
				(list qx qz below (onto qx qz) off))
			;a place held to the road of the sample nearest it within
			;+cross_span of j, no further across it than its edge, and whether
			;it was off it
			on-road (lambda (j x z)
				(defq best j far +no_hi)
				(each! (lambda ()
						(defq k (% (+ (!) n n) n) dx (- x (elem-get xs k)) dz (- z (elem-get zs k)) d (+ (* dx dx) (* dz dz)))
						(if (< d far) (setq far d best k)))
					'() (- j +cross_span) (+ j +cross_span 1))
				(defq k best tx (elem-get txs k) tz (elem-get tzs k) dx (- x (elem-get xs k)) dz (- z (elem-get zs k))
					a (+ (* dx tx) (* dz tz)) e (- (* dz tx) (* dx tz)) d (max (neg wr) (min wr e)))
				(list (+ (elem-get xs k) (* tx a) (neg (* tz d))) (+ (elem-get zs k) (* tz a) (* tx d)) (/= d e)))
			;where a ray down along the sun from a place meets what is there, of
			;onto, its height at a place: stepped down it a cell across at a
			;time till under it, then the last step halved, so it is found on
			;any slope
			fall (lambda (x y z onto)
				(defq dh (/ cell (max reach +double_1/10)) h +double_0 far (* dh (n2d +shade_falls))
					under? (lambda (h) (<= (- y h) (onto (+ x (* ax h reach)) (+ z (* az h reach))))))
				(until (or (under? h) (>= h far)) (setq h (+ h dh)))
				(when (> h +double_0)
					(defq lo (max +double_0 (- h dh)))
					(times +shade_halves
						(defq m (* +double_1/2 (+ lo h)))
						(if (under? m) (setq h m) (setq lo m))))
				(list (+ x (* ax h reach)) (+ z (* az h reach))))
			;the road under each piece of a crossing's bridge, its sample, by
			;the bridge's sample
			unders (Fmap 11))
		(each (lambda ((i j))
				(defq over (if (>= (elem-get rhs i) (elem-get rhs j)) i j) under (if (= over i) j i))
				(each! (lambda () (. unders :insert (% (+ (!) n n) n) under)) '() (- over +cross_span) (+ over +cross_span 1)))
			(. c :find :crosses))
		;the trees'
		(each (lambda (trees (up wide))
				(defq k 0 up (n2d up) wide (n2d wide))
				(while (< k (length trees))
					;from its trunk's foot to the far end of its crown's shadow, as
					;wide as its crown, a quad: its crown's middle cast
					;down along the sun onto what is where it lands, so a tree up a
					;bank throws its shade down onto the road below
					(defq tx (n2d (elem-get trees k)) tz (n2d (elem-get trees (+ k 2))) high (* +double_2 (n2d (elem-get trees (+ k 3))))
						foot (n2d (elem-get trees (+ k 1))) top (+ foot high) mid (+ foot (* up high))
						drop (bind '(qx qz) (fall tx mid tz (lambda (x z) (surface x z top))))
						drop (+ (* (- qx tx) ax) (* (- qz tz) az))
						r (* wide high) far (+ (max +double_0 drop) (* r stretch)) half (* +double_1/2 far)
						cx (+ tx (* ax half)) cz (+ tz (* az half)) rl (max r half)
						at (lambda (u w) (put (+ cx (* ax u rl) (neg (* az w r))) (+ cz (* az u rl) (* ax w r)) top u w)))
					(at +double_-1 +double_-1) (at +double_1 +double_-1) (at +double_1 +double_1)
					(at +double_-1 +double_-1) (at +double_1 +double_1) (at +double_-1 +double_1)
					(push frees :nil)
					(setq k (+ k 8))
					(if (= (logand k 255) 0) (task-slice))))
			places +shade_crowns)
		;the bridges', each piece of a deck in the chunk cast down along the sun
		(times n
			(defq i (!) i1 (% (inc i) n))
			(when (and (in (elem-get xs i) (elem-get zs i) +double_0)
					(> (elem-get bridges i) +double_0) (> (elem-get bridges i1) +double_0))
				(defq edge (lambda (k d)
					(list (- (elem-get xs k) (* (elem-get tzs k) d))
						(+ (elem-get rhs k) (* (elem-get banks k) (max (neg hw) (min hw d))))
						(+ (elem-get zs k) (* (elem-get txs k) d)))))
				;its two ends cast across in pieces, and where across each is
				(defq under (. unders :find i) across (list)
					at (lambda ((x z below y &ignore) w) (lay x y z +double_0 w)))
				(times (inc +shade_deck_cuts) (push across (- (* +double_2 (/ (n2d (!)) (n2d +shade_deck_cuts))) +double_1)))
				(defq row0 (map (lambda (f) (apply cast (push (edge i (* f wo)) under))) across)
					row1 (map (lambda (f) (apply cast (push (edge i1 (* f wo)) under))) across))
				(times +shade_deck_cuts
					(defq c (!) a0 (elem-get row0 c) b0 (elem-get row0 (inc c)) a1 (elem-get row1 c) b1 (elem-get row1 (inc c))
						wa (* (elem-get across c) +shade_deck_edge) wb (* (elem-get across (inc c)) +shade_deck_edge))
					;none of a crossing's deck whose shadow falls wholly off the
					;road under it
					(unless (every (# (elem-get %0 4)) (list a0 b0 a1 b1))
						(at a0 wa) (at a1 wa) (at b1 wb) (at a0 wa) (at b1 wb) (at b0 wb)
						(push frees (if under :t :nil))))))
		;the portals', with the sun over the hill behind a face, its shadow
		;on the road before it, as wide as the road, along it as far as the
		;face's shadow reaches out along it, on the road's own samples, so it
		;lies on the track, darkest at the face
		(each (lambda ((p way))
				(defq px (elem-get xs p) pz (elem-get zs p) ox (* (n2d (neg way)) (elem-get txs p)) oz (* (n2d (neg way)) (elem-get tzs p))
					out_sun (+ (* ax ox) (* az oz))
					face (max (+ +tube_wall +tube_arch) (min (+ +tube_wall +tube_arch +portal_over) (- (elem-get grounds p) (elem-get rhs p)))))
				(when (and (in px pz +double_0) (> out_sun +double_0))
					(defq long (* face reach out_sun) m (max 1 (min +shade_face_most (n2i (ceil (/ long step)))))
						across (list) rows (list)
						edge (lambda (k d)
							(list (- (elem-get xs k) (* (elem-get tzs k) d))
								(+ (elem-get rhs k) (* (elem-get banks k) (max (neg hw) (min hw d))))
								(+ (elem-get zs k) (* (elem-get txs k) d)))))
					(times (inc +shade_deck_cuts) (push across (- (* +double_2 (/ (n2d (!)) (n2d +shade_deck_cuts))) +double_1)))
					(times (inc m)
						(defq k (% (+ p (* (neg way) (!)) n n) n))
						(push rows (map (lambda (f) (edge k (* f wr))) across)))
					(times m
						(defq r0 (elem-get rows (!)) r1 (elem-get rows (inc (!)))
							u0 (* +shade_face_edge (/ (n2d (!)) (n2d m))) u1 (* +shade_face_edge (/ (n2d (inc (!))) (n2d m))))
						(times +shade_deck_cuts
							(defq c (!) wa (* (elem-get across c) +shade_deck_edge) wb (* (elem-get across (inc c)) +shade_deck_edge)
								at (lambda ((x y z) u w) (lay x y z u w)))
							(at (elem-get r0 c) u0 wa) (at (elem-get r1 c) u1 wa) (at (elem-get r1 (inc c)) u1 wb)
							(at (elem-get r0 c) u0 wa) (at (elem-get r1 (inc c)) u1 wb) (at (elem-get r0 (inc c)) u0 wb)
							(push frees :t)))))
			(second (chunk-tunnels c)))
		;none of a quad, a tree's or a piece of a deck's over land, but whole
		;on what is under it: its corners', its middle's and its sides'
		;middles each no more over or under it than +shade_hung, or +shade_bow
		;of its length if more, and none over a tunnel, where it would hang in
		;its mouth or lie on the hill over it, nor partly on a bridge's deck
		;and partly on the land, too far under it for one quad to lie on
		;both; else left out whole, so every
		;shade drawn keeps its soft edge. One on the track, a crossing's deck's
		;or a portal's, kept
		(defq kept (list) by +shade_hung
			flat? (lambda ((x y z &ignore)) (<= (neg by) (- y (surface x z (+ y by))) (+ +shade_lift by)))
			tube? (lambda ((x & z &ignore))
				(defq i (n2i (floor (+ (/ (- x gx) cell) +double_1/2))) j (n2i (floor (+ (/ (- z gz) cell) +double_1/2))))
				(and (>= i 0) (>= j 0) (< i v) (< j v) (elem-get tubes (+ (* j v) i))))
			deck? (lambda ((x & z &ignore))
				(defq i (n2i (floor (+ (/ (- x gx) cell) +double_1/2))) j (n2i (floor (+ (/ (- z gz) cell) +double_1/2))))
				(and (>= i 0) (>= j 0) (< i v) (< j v) (>= (defq k (elem-get ihi (+ (* j v) i))) 0)
					(> (elem-get bridges k) +double_0)))
			half (lambda (a b) (nums-scale (nums-add a b) +double_1/2)))
		(times (/ (length out) +shade_floats 6)
			(defq at (* (!) +shade_floats 6)
				vs (map (lambda (k) (slice out (+ at (* k +shade_floats)) (+ at (* (inc k) +shade_floats)))) '(0 1 2 3 4 5))
				ps (cat vs (list (half (elem-get vs 0) (elem-get vs 1)) (half (elem-get vs 1) (elem-get vs 2))
					(half (elem-get vs 2) (elem-get vs 5)) (half (elem-get vs 5) (elem-get vs 0)) (half (elem-get vs 0) (elem-get vs 2))))
				d (nums-sub (slice (elem-get vs 2) 0 3) (slice (elem-get vs 0) 0 3))
				by (max +shade_hung (* +shade_bow (sqrt (nums-dot d d)))))
			(and (or (elem-get frees (!)) (and (every flat? ps) (notany tube? ps) (or (notany deck? ps) (every deck? ps))))
				(push kept (slice out at (+ at (* +shade_floats 6))))))
		(setq out (if (empty? kept) (doubles) (apply (const cat) kept))))
	(if (empty? out) (setq lo (doubles x0 +double_0 z0) hi (doubles (+ x0 size) +double_0 (+ z0 size))))
	(list (cat lo hi) out))

(defun tube-profile (tw)
	; (tube-profile tw) -> ((d y nd ny) ...)
	;the tube across, from its right foot up its wall, over its arch and
	;down its left wall: each point across and up of the road's middle, and
	;the way in there, across and up
	(defq out (list (list (neg tw) +double_0 +double_1 +double_0) (list (neg tw) +tube_wall +double_1 +double_0)))
	(each! (lambda ()
			(defq a (* +double_pi (- +double_1 (/ (n2d (!)) (n2d +tube_segs)))) c (cos a) s (sin a))
			(push out (list (* tw c) (+ +tube_wall (* +tube_arch s)) (neg c) (neg s))))
		'() 1 +tube_segs)
	(push out (list tw +tube_wall +double_-1 +double_0) (list tw +double_0 +double_-1 +double_0)))

(defun tube-way (txs tzs i nd ny)
	; (tube-way txs tzs i nd ny) -> doubles
	;a way in the tube at sample i, across and up, in the world
	(defq i (% i (length txs)))
	(vector-norm (doubles (* nd (neg (elem-get tzs i))) ny (* nd (elem-get txs i)))))

(defun portal-out (d y by)
	; (portal-out d y by) -> (d y)
	;a point of the tube's edge pushed out by so far, from the middle of its
	;arch, for the band round it
	(defq my (- y +tube_wall) l (sqrt (+ (* d d) (* my my))))
	(if (> l +double_0) (list (+ d (* by (/ d l))) (+ y (* by (/ (max my +double_0) l)))) (list d y)))

(defun portal-rim (d y top)
	; (portal-rim d y top) -> (d y)
	;where a point of the tube's edge goes out to on the portal's rectangle,
	;as high as top, from the middle of the arch, its feet straight out to
	;the sides
	(cond
		((<= y +double_0) (list (if (< d +double_0) (neg +portal_wide) +portal_wide) y))
		(:t (defq my (- y +tube_wall)
				s (min (if (/= d +double_0) (/ +portal_wide (abs d)) +no_hi)
					(if (> my +double_0) (/ (- top +tube_wall) my) +no_hi)))
			(if (< y +tube_wall)
				(list (if (< d +double_0) (neg +portal_wide) +portal_wide) y)
				(list (* d s) (+ +tube_wall (* my s)))))))

(defun chunk-road (c piece)
	; (chunk-road c piece) -> (box verts)
	;a piece of the road: the road and its kerbs, a strip across it at each
	;sample; and a bridge's deck and columns where it stands high
	(bind '(xs zs txs tzs hs banks) (map (# (. c :find %0)) '(:xs :zs :txs :tzs :hs :banks)))
	(bind '(kl kr) (chunk-side-runs c :kerb_sides (. c :find :kerbs)))
	(defq n (length xs) step (. c :find :step) hw (* (. c :find :width) +double_1/2) grounds (chunk-grounds c)
		land (. c :find :land) bridges (chunk-bridges c) ramps (chunk-ramps c)
		tunnels (first (chunk-tunnels c)) portals (second (chunk-tunnels c))
		tw (+ hw +kerb_wide +tube_side) profile (tube-profile tw)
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
	(defq portal-face (lambda (p way)
		;a portal at sample p, the tunnel on along the road's way way: the
		;arch's edge, a band of blocks round it, and concrete out to a big
		;rectangle, its top brought to the land across it, so none of it
		;stands square against the sky where the land falls away, and as
		;high as the land just behind it, so the row of the land cut out at
		;the portal's line is never seen over it; all facing out of the
		;tunnel; and under the walls' feet out to its sides, down into the
		;land
		(defq out_n (nums-scale (doubles (elem-get txs p) +double_0 (elem-get tzs p)) (n2d (neg way)))
			band (map (lambda ((d y &ignore)) (portal-out d y +portal_band)) profile)
			edge (map (lambda ((d y &ignore)) (portal-out d y +double_0)) profile)
			top (+ +tube_wall +tube_arch +portal_over)
			px (elem-get xs p) pz (elem-get zs p) ptx (elem-get txs p) ptz (elem-get tzs p) ph (elem-get hs p)
			ix (* (n2d way) ptx +portal_behind) iz (* (n2d way) ptz +portal_behind)
			rim (map (lambda ((d y &ignore) (bd by))
					(bind '(rd ry) (portal-rim d y top))
					(if (> ry +tube_wall)
						(list rd (max +tube_wall (+ by +portal_lip)
							(min ry (- (max (circuit-ground (- px (* ptz rd)) (+ pz (* ptx rd)) land)
									(circuit-ground (- (+ px ix) (* ptz rd)) (+ pz iz (* ptx rd)) land))
								ph (neg +portal_lip)))))
						(list rd ry)))
				profile band)
			arc +double_0)
		(each (lambda (ea eb ba bb ra rb)
				(bind '(ead eay) ea) (bind '(ebd eby) eb) (bind '(bad bay) ba) (bind '(bbd bby) bb)
				(bind '(rad ray) ra) (bind '(rbd rby) rb)
				(defq next (+ arc (sqrt (+ (* (- ebd ead) (- ebd ead)) (* (- eby eay) (- eby eay))))))
				(portal-quad p out_n ead eay ebd eby bbd bby bad bay arc next +painted)
				(portal-quad p out_n bad bay bbd bby rbd rby rad ray arc next +concrete)
				(setq arc next))
			edge (rest edge) band (rest band) rim (rest rim))
		;under the face, from the road's edge, under the walkway and the
		;wall's foot, out to the face's side, and down
		(each (lambda (side)
				(defq sd (n2d side) d0 (* sd hw) d1 (* sd +portal_wide))
				(portal-quad p out_n d0 +double_0 d1 +double_0 d1 (neg +portal_deep) d0 (neg +portal_deep)
					+double_0 +double_0 +concrete))
			'(1 -1))))
	(defq portal-quad (lambda (p out_n d0 y0 d1 y1 d2 y2 d3 y3 a0 a1 kind)
		;a quad of a portal's face, corners across and up of its sample p
		(defq c0 (at p d0 (neg y0)) c1 (at p d1 (neg y1)) c2 (at p d2 (neg y2)) c3 (at p d3 (neg y3)))
		(put (list (first c0) out_n) a0 d0 kind) (put (list (first c1) out_n) a1 d1 kind) (put (list (first c2) out_n) a1 d2 kind)
		(put (list (first c0) out_n) a0 d0 kind) (put (list (first c2) out_n) a1 d2 kind) (put (list (first c3) out_n) a0 d3 kind)))
	(each! (lambda ()
			(task-slice)
			(defq i (!) i1 (inc i) a0 (* (n2d i) step) a1 (* (n2d i1) step)
				;the road's columns across, the kerbs' outer edges where there are
				;kerbs, else on the road's edges
				cols0 (list (neg (+ hw (* +kerb_wide (elem-get kr (% i n))))) (neg hw) hw (+ hw (* +kerb_wide (elem-get kl (% i n)))))
				cols1 (list (neg (+ hw (* +kerb_wide (elem-get kr (% i1 n))))) (neg hw) hw (+ hw (* +kerb_wide (elem-get kl (% i1 n))))))
			;in a tunnel the road is lit by its lamps, not the day, +inside more
			(defq inside (and (> (elem-get tunnels (% i n)) +double_0) (> (elem-get tunnels (% i1 n)) +double_0))
				road_kind (if inside +inside +double_0))
			(each! (lambda ()
					(defq k (!) d0 (elem-get cols0 k) e0 (elem-get cols0 (inc k)) d1 (elem-get cols1 k) e1 (elem-get cols1 (inc k)))
					(quad (at i d0 +double_0) (at i e0 +double_0) (at i1 e1 +double_0) (at i1 d1 +double_0)
						a0 a1 d0 e0 road_kind))
				'() 0 3)
			;the tube, its walls and arch round the road, facing in, and a
			;walkway each side from the kerbs' place to its walls
			(when inside
				(quad (at i (last cols0) +double_0) (at i tw +double_0) (at i1 tw +double_0) (at i1 (last cols1) +double_0)
					a0 a1 (last cols0) tw (+ +inside +concrete))
				(quad (at i (neg tw) +double_0) (at i (first cols0) +double_0) (at i1 (first cols1) +double_0) (at i1 (neg tw) +double_0)
					a0 a1 (neg tw) (first cols0) (+ +inside +concrete))
				(each (lambda ((da ya na ma) (db yb nb mb))
						(defq pa0 (at i da (neg ya)) pb0 (at i db (neg yb)) pa1 (at i1 da (neg ya)) pb1 (at i1 db (neg yb)))
						(put (list (first pa0) (tube-way txs tzs i na ma)) a0 da (+ +inside +concrete))
						(put (list (first pb0) (tube-way txs tzs i nb mb)) a0 db (+ +inside +concrete))
						(put (list (first pb1) (tube-way txs tzs i1 nb mb)) a1 db (+ +inside +concrete))
						(put (list (first pa0) (tube-way txs tzs i na ma)) a0 da (+ +inside +concrete))
						(put (list (first pb1) (tube-way txs tzs i1 nb mb)) a1 db (+ +inside +concrete))
						(put (list (first pa1) (tube-way txs tzs i1 na ma)) a1 da (+ +inside +concrete)))
					profile (rest profile)))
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
				;a column down to the ground, a square one, under the middle, up to
				;the girder's underside, less deep near a bridge's ends, its foot
				;under the lower of the ground and the road, a cutting of the road
				;under a crossing carving the land deep
				(when (and (= 0 (% i +column_apart)) (< (elem-get bridges (% i n)) +double_2))
					(defq m (% i n) tx (elem-get txs m) tz (elem-get tzs m) cx (elem-get xs m) cz (elem-get zs m)
						top (- (elem-get hs m) (max +deck_least (* (elem-get ramps m) +deck_deep))) foot (- (min (elem-get grounds m) (elem-get hs m)) +column_sink)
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
	;the portals of this piece's samples, a face across the cutting with the
	;tube's arch through it
	(each (lambda ((p way))
			(and (>= p s0) (< p s1) (portal-face p way)))
		portals)
	(list (cat box_lo box_hi) out))

;module
(export-symbols '(chunk-land chunk-road chunk-shade chunk-tunnels chunk-bridges))
(env-pop)
