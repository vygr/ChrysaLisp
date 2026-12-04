;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive's chunks, and the job a child of its farm does to make one. Each
; is of the circuit's seed and its place alone, circuit.inc, so it is the
; same made by any child, in any order, and again after it was let go of.
;
; A chunk of land is a square of the world at a level of detail, its
; level, +chunk_cells cells each way: +chunk_base across at level 0, each
; level twice as big and as coarse, so the land near the eye is fine and
; that to the horizon a few big chunks. The track and all its furniture
; are made first, of the seed alone, and the land after, to fit them: its
; heights are the ground's, land.shader, kept to what the track wants,
; the same at every place whatever the level, so every level is the same
; land: just inside the solid track under all of it, its gravel and its
; stands too, level with it a berm more, then a cutting's slope down to
; it or a bank's up to it, no steeper than +cut_slope and +fill_slope;
; under a bridge's deck a valley, over a tunnel its earth, and behind the
; walls by a road under a crossing what the road over wants. A skirt
; hangs from its edges, so where it meets a coarser chunk there is no
; crack to see through. Each of its places has too the height and the
; normal its coarser chunk, the level up, has there, for the land's
; vertex shader to bring it to as it goes off towards where the two
; change places, so it never changes shape at once.
;
; A piece of the road is +road_piece samples of it, a solid: the road and
; its kerbs, its flat edges and bed, and its furniture, traps, barriers,
; stands, bridges, tunnels and the walls at crossings.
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
;place in its level's grid, or the number of a road piece; or the mesh of
;a kind of tree at a level of detail, x the kind, trees.inc
(structure +chunk +job_size
	(uint id kind level seed)
	(int x z))

;its answer: how many bytes its mesh is, and each kind's trees; then the
;box it is in, six doubles, least x y z then most, its mesh as the
;shaders want it, and a land's trees, each kind's instances in turn,
;each tree x y z, its size, the cosine and sine of its turn, its tint,
;its kind, how wide it is of its height, and how far it leans across of
;up, for the kind's mesh to be drawn as each, tree_vertex.shader
(structure +chunk_reply +job_reply_size
	(uint id mesh trees_0 trees_1 trees_2 trees_3)
	(offset data))

(defq +chunk_land 0 +chunk_road 1 +chunk_unit 2 +chunk_circuit 3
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

;how far inside the solid track its land is; how far past the track the
;land is level with it, a berm, before a slope, a cell and a half of the
;finest land, so a triangle of it touching the track's edge, or a wall's,
;is level, none rising through it to a slope's corner; how far under a
;deck's girder the land is kept, and how far over a tunnel's roof; a
;cutting's slope and a bank's, the rise of a metre across; how far past the berm
;they reach at least, and more past where they meet the ground
(defq +under (n2d 0.3) +berm (n2d 6) +bridge_room (n2d 4) +land_cover (n2d 0.5)
	+cut_slope (n2d 1.2) +fill_slope (n2d 0.7) +slope_reach (n2d 24) +slope_more (n2d 10)
	;how deep a skirt hangs, in cells
	+skirt_cells (n2d 1.5)
	;how far in height the ground eases onto a cutting's slope at its top,
	;so the crease is a shoulder a couple of cells across that the grid
	;follows, not a line it steps along; and no
	;more than this share of how far apart the two slopes are, so it fades
	;to none where they meet at the berm and the land there is as it was
	+crease_soft (n2d 12) +crease_share +double_1/2
	;how wide a kerb is and how far proud of the road it stands; how far past the road's edge the track's flat
	;edge reaches and how deep its bed is; how deep a deck's girder, how far apart its
	;columns, in samples, and how wide one is
	+kerb_wide (n2d 1.2) +kerb_lift (n2d 0.04) +bed_edge (n2d 3) +bed_deep (n2d 1) +deck_deep (n2d 2) +column_apart 12 +column_half (n2d 1.1)
	;a bridge's parapet, on its deck's edge where a barrier stands on the
	;track's: how thick, how high
	+wall_thick (n2d 0.4) +wall_high (n2d 0.9)
	;how far down its outer face the parapet's paint goes, the rest the
	;girder's concrete; and a vertex's kind past the road, concrete or the
	;parapet's blocks, or a trap's gravel
	+wall_band (n2d 0.3) +concrete +double_1 +painted +double_2 +gravel (n2d 3)
	;a barrier, as high and thick as a parapet: how far its height takes to
	;rise at its ends, how far either way of the start it runs, how long a
	;gap between two on a side is filled, joining them, and how long one
	;is at least, in samples
	+barrier_ease 15 +barrier_start 100 +barrier_join 62 +barrier_least 20 +barrier_lead 20
	;a stand of the crowds, past the barrier: how far past the track's
	;outer edge, how many steps, how deep and how high each, how far its
	;end and back walls stand over the steps' edges, how long one
	;is and how far before what it looks at, in samples, how far either way
	;of the start, and a vertex's kind on its steps, and on an aisle's
	;treads
	+stand_gap (n2d 1) +stand_steps 5 +stand_tread (n2d 1.6) +stand_rise (n2d 0.8) +stand_rail (n2d 0.8)
	+stand_long 30 +stand_before 6 +stand_start 40 +crowd (n2d 4) +rubber (n2d 5)
	;how far either way of a crossing the road over has no column, in
	;samples, at least, more the shallower the crossing, (chunk-cross-reach),
	;and how much more room it leaves the road under, in metres; how far
	;past that the road over is a bridge and the walls by the road under
	;may reach, in samples; how far under the road a column goes, under
	;the land of any chunk
	+cross_open 9 +cross_room (n2d 2) +cross_past 16 +column_sink (n2d 25)
	;how far from a bridge's end its parapet and girder take to rise to
	;their full height, in samples, and the least depth of its girder
	+ramp_samples 15 +deck_least (n2d 0.4)
	;a tunnel's tube: how far its walls are past the kerbs' place, how high
	;its walls, how high its arch over them, how thick its roof, and how
	;thick its sides; how thick the walls by a road under a crossing
	+tube_side (n2d 1) +tube_wall (n2d 4.5) +tube_arch (n2d 2.5) +tube_crown (n2d 7) +tube_cover (n2d 1.5)
	+tube_shell (n2d 1.5) +under_thick (n2d 0.6)
	;the arch's steps; a road vertex's kind in a tunnel, its own more this;
	;how many samples of the road either way of a portal its cutting is
	;kept from cutting behind its face, and its tunnel from keeping the
	;land up in front of it
	+tube_segs 8 +inside (n2d 8) +portal_guard 20
	;a portal, a solid block with the bore through it: its band of blocks
	;round the arch; how far it reaches along the road out of the tunnel
	;and into it, in metres and in samples, and out past the tube's sides,
	;so the land's step from
	;the cutting up to the tunnel's earth is behind it; how far over the
	;tube's roof its top is; and how far down into the land
	+portal_band (n2d 0.8) +portal_reach (n2d 6) +portal_k 3 +portal_side (n2d 6) +portal_lip (n2d 0.3)
	+portal_deep (n2d 4)
	;how far across a portal's face the land is cut along it, and how far
	;in front and behind the land's heights there are taken
	+face_reach (n2d 40) +face_eps (n2d 0.05)
	;how far from a portal no tree stands, past its block, so no crown
	;comes through it
	+portal_trees (n2d 8)
	;the trees: how far apart their spots are, how far into its spot a tree
	;may be and how far it wanders, the range of a hash, how thick the woods
	;are from and how quickly, how likely a tree where they are thickest and
	;where there are none, how steep a slope may be, how far its foot is
	;sunk, and how tall each kind is, least and most
	+tree_cell (n2d 13) +tree_jitter (n2d 0.1) +tree_spread (n2d 0.8) +hash_range (n2d 16777216)
	+woods_from (n2d 0.42) +woods_gain (n2d 5) +woods_most (n2d 0.85) +lone_trees (n2d 0.02)
	+tree_steep (n2d 0.6) +tree_sink (n2d 0.3) +tree_heights ''((10 20) (8 15) (14 22) (2 7))
	;how wide a tree of each kind is, of its kind's mesh at its height, at
	;least, and how much more it may be, so trees of a kind are not all one
	;shape: a bush the most, low and spreading or tall and round
	+tree_wides ''((0.85 0.3) (0.8 0.4) (0.85 0.3) (0.8 0.8))
	;how far a tree of each kind leans at most, a way of chance, across of
	;up, a conifer the least; and how much of the slope of the land it
	;leans down it too
	+tree_leans ''(0.035 0.09 0.05 0.1) +tree_downhill (n2d 0.15)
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

(defun chunk-lift (c)
	; (chunk-lift c) -> metres
	;how far the ground is moved up, kept in the circuit: the track's
	;height is its own, so the ground is set as high as the track on the
	;whole, its mean along the track the track's mean, the land rising and
	;falling about the track, not burying it nor leaving it high
	(unless (defq out (. c :find :lift))
		(defq hs (. c :find :hs) n (n2d (length hs)))
		(. c :insert :lift (setq out (- (/ (reduce (const +) hs +double_0) n)
			(/ (reduce (const +) (chunk-grounds c) +double_0) n)))))
	out)

(defun chunk-tunnels (c)
	; (chunk-tunnels c) -> (flags portals)
	;the road's tunnels, kept in the circuit: each sample 1 in one or 0,
	;and each tunnel's two portals, (i way), the sample at its end and the
	;way into it along the road, 1 or -1. Each is the circuit's, of its
	;seed, circuit.inc's (circuit-structures), the land made to fit it,
	;and the road under at a crossing that is a bridge over a tunnel,
	;+stack_span samples either way of it
	(unless (defq out (. c :find :tunnels))
		(defq n (. c :find :n) hs (. c :find :hs) flags (fill (doubles) n +double_0) portals (list)
			tunnel (lambda (i0 i1)
				(each! (lambda () (elem-set flags (% (+ (!) n n) n) +double_1)) '() i0 (inc i1))
				(push portals (list (% (+ i0 n) n) 1) (list (% (+ i1 n) n) -1))))
		(each (lambda ((kind i0 i1)) (if (eql kind :tunnel) (tunnel i0 i1))) (. c :find :structures))
		(each (lambda ((i j) kind)
				(when (eql kind :stack)
					(defq under (if (< (elem-get hs i) (elem-get hs j)) i j))
					(tunnel (- under +stack_span) (+ under +stack_span))))
			(. c :find :crosses) (. c :find :cross_kinds))
		(. c :insert :tunnels (setq out (list flags portals))))
	out)

;how far either way of a crossing along a road, in samples, the other
;road reaches, half wide and +cross_room more each side, the shallower
;the crossing the further, and how far the furniture of it reaches past
;that, tapering, in samples
(defun chunk-cross-reach (c i j half)
	; (chunk-cross-reach c i j half) -> samples
	(max +cross_open (n2i (ceil (/ (+ half +cross_room)
		(* (circuit-sine (. c :find :txs) (. c :find :tzs) i j) (. c :find :step)))))))

(defun chunk-bridges (c)
	; (chunk-bridges c) -> doubles
	;each sample of the road a bridge or not, kept in the circuit: 0 not, 1
	;a bridge, 2 a bridge with no column under it. The circuit's bridges,
	;(circuit-structures), and the road over at each crossing: no column
	;as far either way as the road under and its walls reach, or its
	;tunnel's tube, the further the shallower the crossing,
	;(chunk-cross-reach), and a bridge +cross_past further
	(unless (defq out (. c :find :bridges))
		(defq hs (. c :find :hs) n (length hs) out (fill (doubles) n +double_0) hw (* (. c :find :width) +double_1/2))
		(each (lambda ((kind i0 i1))
				(if (eql kind :bridge) (each! (lambda () (elem-set out (% (!) n) +double_1)) '() i0 (inc i1))))
			(. c :find :structures))
		(each (lambda ((i j) kind)
				(defq over (if (>= (elem-get hs i) (elem-get hs j)) i j)
					open (chunk-cross-reach c i j (if (eql kind :stack) (+ hw +kerb_wide +tube_side +tube_shell) (+ hw +bed_edge +under_thick)))
					span (+ open +cross_past))
				(each! (lambda ()
						(defq k (% (+ (!) n n) n))
						(elem-set out k (if (<= (abs (- (!) over)) open) +double_2 (max (elem-get out k) +double_1))))
					'() (- over span) (+ over span 1)))
			(. c :find :crosses) (. c :find :cross_kinds))
		(. c :insert :bridges out))
	out)

(defun chunk-cross-zones (c)
	; (chunk-cross-zones c) -> doubles
	;each sample of the road by a crossing, kept in the circuit: the
	;crossing's number from 1, both its roads as far either way as the
	;road over is a bridge, (chunk-bridges), and a berm more, or 0 none
	(unless (defq out (. c :find :cross_zones))
		(defq hs (. c :find :hs) n (length hs) out (fill (doubles) n +double_0) hw (* (. c :find :width) +double_1/2)
			more (n2i (ceil (/ (+ hw +bed_edge +berm) (. c :find :step)))))
		(each (lambda ((i j) kind)
				(defq span (+ (chunk-cross-reach c i j (if (eql kind :stack) (+ hw +kerb_wide +tube_side +tube_shell) (+ hw +bed_edge +under_thick)))
						+cross_past more)
					zone (n2d (inc (!))))
				(each (lambda (m) (each! (lambda () (elem-set out (% (+ (!) n n) n) zone)) '() (- m span) (+ m span 1)))
					(list i j)))
			(. c :find :crosses) (. c :find :cross_kinds))
		(. c :insert :cross_zones out))
	out)

(defun chunk-seats (c)
	; (chunk-seats c) -> doubles
	;where a bridge over a tunnel at a crossing sits on the tube's roof,
	;kept in the circuit: at each sample of the road over as far either way
	;of the crossing as the tube reaches, (chunk-cross-reach), the height
	;of the roof under it, else +no_lo, none
	(unless (defq out (. c :find :seats))
		(defq hs (. c :find :hs) n (length hs) out (fill (doubles) n +no_lo) hw (* (. c :find :width) +double_1/2))
		(each (lambda ((i j) kind)
				(when (eql kind :stack)
					(bind '(over under) (if (>= (elem-get hs i) (elem-get hs j)) (list i j) (list j i)))
					(defq y (+ (elem-get hs under) +tube_crown +tube_cover)
						open (chunk-cross-reach c i j (+ hw +kerb_wide +tube_side +tube_shell)))
					(each! (lambda () (elem-set out (% (+ (!) n n) n) y)) '() (- over open) (+ over open 1))))
			(. c :find :crosses) (. c :find :cross_kinds))
		(. c :insert :seats out))
	out)

(defun chunk-underpasses (c)
	; (chunk-underpasses c) -> (left right left_in right_in)
	;the walls each side of the road under a crossing, kept in the circuit:
	;at each sample how high over its edge the underside of the road over's
	;deck is right over the wall, the wall's top, so the deck sits on it
	;whatever the angle, bank and grade; and how far in under the deck the
	;wall is there, the less of its face to the road and its back, the wall
	;ending square where that is 0, its one corner under the deck's side
	;and the other in under the deck, so the deck may overhang it but it
	;never stands out past the deck; none at all where the road under is
	;in a tunnel
	(unless (defq out (. c :find :underpasses))
		(bind '(xs zs txs tzs hs banks) (map (# (. c :find %0)) '(:xs :zs :txs :tzs :hs :banks)))
		(defq n (length hs) hw (* (. c :find :width) +double_1/2) we (+ hw +bed_edge)
			wc (+ we (* +under_thick +double_1/2)) wb (+ we +under_thick) wo (+ we +wall_thick)
			left (fill (doubles) n +double_0) right (fill (doubles) n +double_0)
			left_in (fill (doubles) n +no_lo) right_in (fill (doubles) n +no_lo))
		(each (lambda ((i j) kind)
				(when (eql kind :bridge)
					(bind '(over under) (if (>= (elem-get hs i) (elem-get hs j)) (list i j) (list j i)))
					(defq span (+ (chunk-cross-reach c i j wo) +cross_past))
					(each! (lambda ()
							(defq k (% (+ (!) n n) n))
							(each (lambda (side heights ins)
									;a line of the wall so far out, its place at sample k, the
									;sample of the road over nearest it, how far in under
									;that's deck's side it is, and the deck's underside there
									(defq line (lambda (w)
											(defq px (- (elem-get xs k) (* side w (elem-get tzs k)))
												pz (+ (elem-get zs k) (* side w (elem-get txs k))) best 0 far +no_hi)
											(each! (lambda ()
													(defq q (% (+ (!) n n) n) dx (- px (elem-get xs q)) dz (- pz (elem-get zs q))
														d (+ (* dx dx) (* dz dz)))
													(if (< d far) (setq best q far d)))
												'() (- over span) (+ over span 1))
											(defq off (- (* (- pz (elem-get zs best)) (elem-get txs best)) (* (- px (elem-get xs best)) (elem-get tzs best))))
											(list (- we (abs off))
												(- (+ (elem-get hs best) (* (elem-get banks best) (max (neg hw) (min hw off)))) +deck_deep))))
									;its top as high as the deck's underside over its middle,
									;how far in the less of its face and back
									(defq top (second (line wc)))
									(defq in (min (first (line we)) (first (line wb)))
										u (- top (elem-get hs k) (* (elem-get banks k) side hw)))
									(when (> in (elem-get ins k))
										(elem-set ins k in)
										(elem-set heights k (max +double_0 u))))
								(list +double_1 +double_-1) (list left right) (list left_in right_in)))
						'() (- under span) (+ under span 1))))
			(. c :find :crosses) (. c :find :cross_kinds))
		(. c :insert :underpasses (setq out (list left right left_in right_in))))
	out)

(defun chunk-traps (c)
	; (chunk-traps c) -> ((i0 i1 side deep) ...)
	;the circuit's gravel traps, kept in the circuit, each cut to its
	;longest part +barrier_lead samples or more from any bridge, so no
	;gravel is on a deck and a trap's barrier, out at its full width, is
	;down before a bridge's parapet starts at the deck's edge; one with less
	;than two eases left of it none
	(unless (defq out (. c :find :traps))
		(defq bridges (chunk-bridges c) n (length bridges) out (list)
			off-bridges (lambda (k)
				(defq ok :t)
				(each! (lambda () (if (> (elem-get bridges (% (+ (!) n n) n)) +double_0) (setq ok :nil)))
					'() (- k +barrier_lead) (+ k +barrier_lead 1))
				ok))
		(each (lambda ((i0 i1 side deep))
				(defq from :nil best_from :nil best_len -1)
				(each! (lambda ()
						(cond
							((off-bridges (!))
								(unless from (setq from (!)))
								(when (> (- (!) from) best_len) (setq best_from from best_len (- (!) from))))
							(:t (setq from :nil))))
					'() i0 (inc i1))
				(and best_from (>= best_len (* 2 +barrier_ease))
					(push out (list best_from (+ best_from best_len) side deep))))
			(. c :find :gravel))
		(. c :insert :traps out))
	out)

(defun chunk-barriers (c)
	; (chunk-barriers c) -> (left right)
	;how much of its full height a barrier at the outer edge of the track
	;has at each sample, each side, kept in the circuit, 0 none, rising
	;from 0 over +barrier_ease samples at each end: behind each gravel trap,
	;on the outside of each kerbed bend with no trap, and along both sides
	;+barrier_start samples either way of the start, where the crowds are;
	;two near each other on a side joined into one
	(unless (defq out (. c :find :barriers))
		(defq ks (. c :find :ks) n (length ks) left (fill (doubles) n +double_0) right (fill (doubles) n +double_0)
			tunnels (first (chunk-tunnels c))
			gravel (chunk-traps c)
			run (lambda (i0 i1 side)
				(defq at (if (> side 0) left right) len (- i1 i0))
				(each! (lambda ()
						(defq d (min (- (!) i0) (- i1 (!))) k (% (+ (!) n n) n))
						(elem-set at k (max (elem-get at k) (min +double_1 (/ (n2d d) (n2d +barrier_ease))))))
					'() i0 (inc i1))))
		(each (lambda ((i0 i1 side &ignore)) (run i0 i1 side)) gravel)
		(each (lambda ((i0 i1 side))
				;the kerb on the outside of its bend, the side away from the way
				;it turns, if no trap is there already
				(defq outside (if (> (elem-get ks (% (+ (/ (+ i0 i1) 2) n n) n)) +double_0) -1 1))
				(and (= side outside)
					(notany (lambda ((g0 g1 gs &ignore)) (and (= gs side) (< g0 i1) (< i0 g1))) gravel)
					(run i0 i1 side)))
			(. c :find :kerbs))
		(defq start (. c :find :start))
		(run (- start +barrier_start) (+ start +barrier_start) 1)
		(run (- start +barrier_start) (+ start +barrier_start) -1)
		;two on a side with a gap of no more than +barrier_join between
		;joined, one barrier on through it at its full height
		(each (lambda (at)
				(defq full (filter (# (>= (elem-get at %0) +double_1)) (map! (lambda () (!)) '() 0 n)))
				(when (nempty? full)
					(each (lambda (a b)
							(defq gap (% (+ (- b a) n) n))
							(and (> gap 1) (<= gap (+ +barrier_join (* 2 +barrier_ease)))
								(each! (lambda () (elem-set at (% (!) n) +double_1)) '() a (+ a gap))))
						full (cat (rest full) (list (first full))))
					;then none shorter than +barrier_least, a stub that never
					;stands to its height
					(defq from (some (# (if (= (elem-get at %0) +double_0) %0)) (map! (lambda () (!)) '() 0 n)) run_at :nil)
					(when from
						(each! (lambda ()
								(defq k (% (!) n) on (> (elem-get at k) +double_0))
								(cond
									((and on (not run_at)) (setq run_at (!)))
									((and (not on) run_at)
										(if (< (- (!) run_at) +barrier_least)
											(each! (lambda () (elem-set at (% (!) n) +double_0)) '() run_at (!)))
										(setq run_at :nil))))
							'() from (+ from n 1)))
					;none in a tunnel, then every run, however it came to be,
					;eased down to the track at each end, never a block's end
					(each! (lambda (in_tube) (if (> in_tube +double_0) (elem-set at (!) +double_0))) (list tunnels))
					(when (defq from (some (# (if (= (elem-get at %0) +double_0) %0)) (map! (lambda () (!)) '() 0 n)))
						(defq run_at :nil)
						(each! (lambda ()
								(defq on (> (elem-get at (% (!) n)) +double_0))
								(cond
									((and on (not run_at)) (setq run_at (!)))
									((and (not on) run_at)
										(defq e (dec (!)))
										(each! (lambda ()
												(defq k (% (!) n))
												(elem-set at k (min (elem-get at k)
													(/ (n2d (inc (min (- (!) run_at) (- e (!))))) (n2d +barrier_ease)))))
											'() run_at (inc e))
										(setq run_at :nil))))
							'() from (+ from n 1)))))
			(list left right))
		(. c :insert :barriers (setq out (list left right))))
	out)

(defun chunk-barrier-reach (c)
	; (chunk-barrier-reach c) -> (left right)
	;how far past the track's flat edge a barrier stands at each sample, each
	;side, kept in the circuit: the widest a trap's gravel is within
	;+barrier_lead samples, so a trap's barrier stands straight at its full
	;width from before it rises to after it is down, the gravel tapering in
	;inside it, never swung in across the way as the gravel narrows. The
	;stands stand past it and the land is level to it
	(unless (defq out (. c :find :barrier_reach))
		(bind '(gl gr) (chunk-side-runs c :gravel_sides (chunk-traps c)))
		(defq n (length gl) span (inc (* 2 +barrier_lead))
			out (map (lambda (g)
					(defq r (fill (doubles) n +double_0))
					(each! (lambda ()
							(defq i (!) m +double_0)
							(each! (lambda () (setq m (max m (elem-get g (% (+ i (!) (- n +barrier_lead)) n))))) '() 0 span)
							(elem-set r i m))
						'() 0 n)
					r)
				(list gl gr)))
		(. c :insert :barrier_reach out))
	out)

(defun chunk-stands (c)
	; (chunk-stands c) -> (left right)
	;where the crowds' stands are each side, kept in the circuit, 1 a stand,
	;2 an aisle from that sample to the next, up its middle and at each end
	;by its end walls, or 0, both
	;sides of the road: by the start; by the road under each
	;crossing before its walls; before each bridge; and by each tunnel's
	;mouth, outside it, where the cheers are. Each only of its longest
	;part off any bridge and out of any tunnel, where the road's edge is
	;built, so both its end walls stand; one with less than half a stand's
	;length left none
	(unless (defq out (. c :find :stands))
		(defq hs (. c :find :hs) n (length hs) left (fill (doubles) n +double_0) right (fill (doubles) n +double_0)
			hw (* (. c :find :width) +double_1/2) start (. c :find :start)
			bridges (chunk-bridges c) tunnels (first (chunk-tunnels c))
			run (lambda (i0 i1 side)
				(defq from :nil best_from :nil best_len -1)
				(each! (lambda ()
						(defq k (% (+ (!) n n) n))
						(cond
							((and (<= (elem-get bridges k) +double_0) (<= (elem-get tunnels k) +double_0))
								(unless from (setq from (!)))
								(when (> (- (!) from) best_len) (setq best_from from best_len (- (!) from))))
							(:t (setq from :nil))))
					'() i0 (inc i1))
				(when (and best_from (>= best_len (/ +stand_long 2)))
					(setq i0 best_from i1 (+ best_from best_len))
					(defq at (if (> side 0) left right) mid (% (+ (/ (+ i0 i1) 2) n n) n))
					(each! (lambda () (defq k (% (+ (!) n n) n)) (elem-set at k (max (elem-get at k) +double_1))) '() i0 (inc i1))
					(each (# (elem-set at (% (+ %0 n n) n) +double_2)) (list i0 mid (dec i1)))))
			before (lambda (i way)
				(defq a (- i (* way +stand_before)) b (- i (* way (+ +stand_before +stand_long))))
				(run (min a b) (max a b) 1) (run (min a b) (max a b) -1)))
		(run (- start +stand_start) (+ start +stand_start) 1)
		(run (- start +stand_start) (+ start +stand_start) -1)
		(each (lambda ((i j) kind)
				(defq under (if (< (elem-get hs i) (elem-get hs j)) i j))
				(if (eql kind :bridge)
					(before (- under (chunk-cross-reach c i j (+ hw +bed_edge +wall_thick)) +cross_past) 1)))
			(. c :find :crosses) (. c :find :cross_kinds))
		(each (lambda ((kind i0 &ignore)) (if (eql kind :bridge) (before i0 1))) (. c :find :structures))
		(each (lambda ((p way)) (before p way)) (second (chunk-tunnels c)))
		(. c :insert :stands (setq out (list left right))))
	out)

(defun chunk-stands-held (c)
	; (chunk-stands-held c) -> (left right)
	;where the land is held level by the stands each side, kept in the
	;circuit: 1 where a stand is or a berm along the road from its end, 0
	;not, so no land rises into a stand's first or last steps between two
	;samples, and it rises a berm back from an end wall as from any other
	(unless (defq out (. c :find :stands_held))
		(defq n (. c :find :n) pad (inc (n2i (/ +berm (. c :find :step)))))
		(setq out (map (lambda (at)
				(defq held (fill (doubles) n +double_0))
				(each! (lambda (stood)
						(when (> stood +double_0)
							(defq i (!))
							(each! (lambda () (elem-set held (% (+ i (!) n) n) +double_1)) '() (neg pad) (inc pad))))
					(list at))
				held)
			(chunk-stands c)))
		(. c :insert :stands_held out))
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

(defun chunk-carve (c x0 z0 cell v los his hlo hhi verges roofs)
	; (chunk-carve c x0 z0 cell v los his hlo hhi verges roofs)
	;the bounds of the heights of a grid of v by v places, the first at x0
	;z0, cell apart, that the track wants: each sample of the road that may
	;reach it, and of its slab across the road, the places in it. All of it
	;of a place alone, never of the grid's cell, so every level of land is
	;the same land, and one brought to the level up meets it. Under the
	;track, its gravel and its stands just inside them; a berm level with them; then a cutting's slope or a bank's.
	;Under a bridge's deck no bank, the land kept +bridge_room under its
	;girder; over a tunnel its earth, kept over its roof, the roof's height
	;marked in roofs for a skirt to stop at; and behind a wall by a road
	;under a crossing, nothing of that road, the road over's bank held by
	;the wall. The slopes are soft bounds, los his, giving way to the hard,
	;hlo hhi: the track's own and its berm, a bridge's room and a tunnel's
	;earth; a bridge sitting on a tunnel's roof keeps no room, the land
	;held just under its road, the tunnel's earth under that
	(bind '(xs zs txs tzs ks hs banks) (map (# (. c :find %0)) '(:xs :zs :txs :tzs :ks :hs :banks)))
	(bind '(gl gr) (chunk-side-runs c :gravel_sides (chunk-traps c)))
	(bind '(rl rr) (chunk-barrier-reach c))
	(bind '(sl sr) (chunk-stands-held c))
	;where a wall by a road under a crossing stands each side, how far in
	;under the deck of the road over it is, more than 0 where it stands
	(defq unders (chunk-underpasses c) ul (third unders) ur (elem-get unders 3))
	(defq n (length xs) step (. c :find :step) hw (* (. c :find :width) +double_1/2) we (+ hw +bed_edge)
		stand (+ +stand_gap (* +stand_tread (n2d +stand_steps)))
		ramps (chunk-ramps c) seats (chunk-seats c) far (* cell (n2d (dec v))) last (dec v)
		tunnels (first (chunk-tunnels c)) portals (second (chunk-tunnels c))
		tube (max we (+ hw +kerb_wide +tube_side +tube_shell))
		hide (+ hw +kerb_wide +tube_side +portal_side)
		;how deep a portal's block is, from its face into the tunnel
		deep (* (n2d (* 2 +portal_k)) step)
		grounds (chunk-grounds c) lift (chunk-lift c)
		;the track's level at each place, of the sample of the road nearest
		;it whose track or berm reaches it, and how far from that sample; the
		;first sample that reaches it, and 1 if the other road of the same
		;crossing does too, (chunk-cross-zones), more than +clear_far round
		;from it; and the highest and lowest level of them
		levels (fill (doubles) (* v v) +double_0) nears (fill (doubles) (* v v) +no_hi)
		firsts (fill (doubles) (* v v) +double_-1) mixed (fill (doubles) (* v v) +double_0)
		tops (fill (doubles) (* v v) +no_lo) bottoms (fill (doubles) (* v v) +no_hi)
		zones (chunk-cross-zones c) parts_apart (n2i (/ +clear_far step)))
	(times n
		(defq i (!) x (elem-get xs i) z (elem-get zs i)
			;how far out the track is each side, its gravel and stand too
			el (+ we (max (elem-get gl i) (elem-get rl i)) (if (> (elem-get sl i) +double_0) stand +double_0))
			er (+ we (max (elem-get gr i) (elem-get rr i)) (if (> (elem-get sr i) +double_0) stand +double_0))
			;far enough out for the cutting or bank to meet the land, of how
			;far the ground here is over or under the road
			reach (+ (max el er tube) +berm
				(max +slope_reach (+ +slope_more (/ (abs (- (+ (elem-get grounds i) lift) (elem-get hs i))) +fill_slope)))))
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
				;a bridge's ends sit on the bank, its middle over a valley, but
				;one sitting on a tunnel over that tunnel's earth
				bridge (>= (elem-get ramps i) +double_1)
				seated (> (elem-get seats i) +no_lo)
				tunnel (> (elem-get tunnels i) +double_0)
				over (+ h +tube_crown +tube_cover +land_cover)
				;the portal nearest it, if near, its block's face and the way into
				;the tunnel: behind the face the tunnel's earth, its samples and
				;those of the cutting through the block keeping it there; in front
				;the cutting's, none of it behind. The nearest only, as past the
				;far end of a short tunnel is behind its other portal too. The
				;land is cut along the face, (chunk-faces), so it steps there
				near +portal_guard guard :nil block :nil)
			(each (lambda ((p way))
					(when (< (defq apart (circuit-apart i p n)) near)
						(defq f (% (+ (- p (* way +portal_k)) n n) n))
						(setq near apart block (<= apart +portal_k)
							guard (list (elem-get xs f) (elem-get zs f)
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
								a (+ (* dx tx) (* dz tz)) d (+ (* dx nx) (* dz nz)) ad (abs d)
								left (> d +double_0) e (if left el er))
							;how far past the portal's face into its tunnel, if near one
							;and within its block's width, the face hiding the land's
							;step there; past its sides none, the land the same each
							;side of the face's line, so it slopes on there, no step
							(defq along +double_0 lat +double_0)
							(when guard
								(bind '(gx gz gtx gtz) guard)
								(defq px (- (+ x dx) gx) pz (- (+ z dz) gz))
								(setq along (+ (* px gtx) (* pz gtz)) lat (abs (- (* pz gtx) (* px gtz)))))
							(defq inward (if (<= lat hide) along +double_0))
							;in this sample's slab, not past the middle of its bend, nor
							;the cutting's behind a portal's face, nor behind a wall by
							;a road under a crossing: how far in under the deck the wall
							;is at this place along the road, between this sample and the
							;next its way, as the wall ends between them, under the deck's
							;side, and land past its end is the road's. The berm stays
							;behind a wall too, the land rising past it only, so no
							;triangle of it leans out in front of the wall's face
							(when (and (<= ad reach) (<= (abs a) (* step (+ +slab_spread (* ak ad))))
									(or (<= (* d k) +double_0) (< (* ad ak) +bend_inside))
									(or tunnel block (<= inward +double_0))
									(not (and (> ad (+ e +berm))
										(defq walls (if left ul ur) wall_in (elem-get walls i))
										(> (+ wall_in (* (/ (abs a) step) (- (elem-get walls (if (> a +double_0) ib ia)) wall_in)))
											+double_0))))
								;a deck sitting on a tunnel's roof keeps no room under
								;its girder, the land just under its road as on the
								;ground, the tunnel's earth under that
								(defq q (+ (* j v) (!)) hr (+ h (* bank (max (neg hw) (min hw d))))
									to (- hr (if (and bridge (not seated)) (+ +deck_deep +bridge_room) +under)))
								(cond
									;over a tunnel its earth, kept over its roof, not cut, and
									;banked down from it each side as the road's fill is
									((and (or tunnel block) (>= inward +double_0))
										;behind a portal's face the land meets its block's
										;top: held to the earth over the block, cut back
										;from it past, so no step of a hill higher than the
										;block stands open over the face
										(when (and guard (>= along +double_0))
											(defq past (max (- along deep) (- lat hide)))
											(if (<= past +double_0)
												(elem-set hhi q (min (elem-get hhi q) over))
												(elem-set his q (min (elem-get his q) (+ over (* past +cut_slope))))))
										(cond
											((<= ad (+ tube +berm))
												(elem-set hlo q (max (elem-get hlo q) over))
												(elem-set roofs q (max (elem-get roofs q) (+ h +tube_crown))))
											((elem-set los q (max (elem-get los q) (- over (* (- ad tube +berm) +fill_slope)))))))
									;under the track and a berm past it, level with it
									((<= ad (+ e +berm))
										(if (<= ad e) (elem-set verges q +double_1))
										(cond
											(bridge (elem-set hhi q (min (elem-get hhi q) to)))
											(:t (defq led (elem-get firsts q))
												(cond
													((< led +double_0) (elem-set firsts q (n2d i)))
													((and (> (elem-get zones i) +double_0) (= (elem-get zones i) (elem-get zones (n2i led)))
															(> (circuit-apart i (n2i led) n) parts_apart))
														(elem-set mixed q +double_1)))
												(elem-set tops q (max (elem-get tops q) to))
												(elem-set bottoms q (min (elem-get bottoms q) to))
												(when (< ad (elem-get nears q))
													(elem-set nears q ad)
													(elem-set levels q to)))))
									(:t (defq off (- ad e +berm))
										(elem-set his q (min (elem-get his q) (+ to (* off +cut_slope))))
										(unless bridge (elem-set los q (max (elem-get los q) (- to (* off +fill_slope)))))))))
						'() i0 (inc i1)))
				'() j0 (inc j1)))))
	;level with the nearest road: where the track or berm of one stretch
	;reaches over another's, round a hairpin, by a stretch back the other
	;way or a trap's reach, a road's own land is never held down to the
	;other's; where the two roads of a crossing reach it, as high as the
	;highest and no higher than the lowest, the lowest winning, so no
	;place stands up to the road over among its neighbours
	(times (* v v)
		(when (< (elem-get nears (!)) +no_hi)
			(defq lo (elem-get levels (!)) hi lo)
			(when (> (elem-get mixed (!)) +double_0)
				(setq lo (elem-get tops (!)) hi (elem-get bottoms (!))))
			(elem-set hlo (!) (max (elem-get hlo (!)) lo))
			(elem-set hhi (!) (min (elem-get hhi (!)) hi)))))

(defun chunk-hash (h)
	; (chunk-hash h) -> num
	;the next hash of a hash, 0 to 0x7fffffff
	(logand (+ (* (logand h 0x7fffffff) 1103515245) 12345) 0x7fffffff))

(defun chunk-trees (c x0 z0 size cell v hs los his)
	; (chunk-trees c x0 z0 size cell v hs los his) -> (places top)
	;the trees of a chunk of land, each kind's a floats, (x y z size cos sin
	;tint kind wide lean_x lean_z) a tree, an instance of its kind's mesh, tree_vertex.shader,
	;and the highest top of them. A spot
	;of the world every +tree_cell each way, its own of the seed, so the
	;same tree at every level: a tree there by chance, the more likely the
	;thicker the woods, land.shader, its place in its spot, kind, size,
	;turn and tint of chance too. None on what the road carved, nor where
	;the land is steep, as the chunk's heights hs of v by v places cell
	;apart from a cell before x0 z0 have it, nor by a portal's face. Its
	;foot on the ground, a little sunk
	(bind '(xs zs txs tzs) (map (# (. c :find %0)) '(:xs :zs :txs :tzs)))
	(defq portals (second (chunk-tunnels c))
		wide (+ (* (. c :find :width) +double_1/2) +kerb_wide +tube_side +portal_side +portal_trees)
		by_portal (lambda (px pz)
			(some (lambda ((p &ignore))
					(defq dx (- px (elem-get xs p)) dz (- pz (elem-get zs p))
						tx (elem-get txs p) tz (elem-get tzs p))
					(and (< (abs (+ (* dx tx) (* dz tz))) (+ +portal_reach +portal_trees))
						(< (abs (- (* dx tz) (* dz tx))) wide)))
				portals)))
	(defq land (. c :find :land) seed (. c :find :seed) gx (- x0 cell) gz (- z0 cell) last (- v 2)
		places (map! (lambda () (floats)) '() 0 +tree_kinds) top +no_lo
		i0 (n2i (ceil (/ x0 +tree_cell))) i1 (n2i (ceil (/ (+ x0 size) +tree_cell)))
		j0 (n2i (ceil (/ z0 +tree_cell))) j1 (n2i (ceil (/ (+ z0 size) +tree_cell))))
	(each! (lambda ()
			(defq j (!))
			(each! (lambda ()
					(defq h (chunk-hash (logxor (* (!) 73856093) (* j 19349663) seed)) picks (list))
					(times 9 (push picks (/ (n2d (>> (setq h (chunk-hash h)) 7)) +hash_range)))
					(bind '(rx rz rt rk rs ry rw ra rb) picks)
					(defq px (* (+ (n2d (!)) +tree_jitter (* rx +tree_spread)) +tree_cell)
						pz (* (+ (n2d j) +tree_jitter (* rz +tree_spread)) +tree_cell)
						w (circuit-woods px pz land) thick (max +double_0 (min +double_1 (* (- w +woods_from) +woods_gain))))
					(when (and (< rt (+ +lone_trees (* thick +woods_most))) (not (by_portal px pz)))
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
							(bind '(wide_least wide_more) (elem-get +tree_wides kind))
							;its lean, a way of chance and down the slope it stands on
							(defq lean (* ra (n2d (elem-get +tree_leans kind))) b (* rb +double_2pi)
								down (/ +tree_downhill (* +double_2 cell))
								lx (- (* lean (cos b)) (* down sx)) lz (- (* lean (sin b)) (* down sz)))
							(defq high (+ (n2d lo) (* rs (n2d (- hi lo)))) a (* ry +double_2pi))
							;a bush is a crown with no trunk, sat down on the land
							(if (= kind +tree_bush) (setq y (- y (* high +bush_sit))))
							(push (elem-get places kind) (n2f px) (n2f (- y +tree_sink)) (n2f pz) (n2f (* high +double_1/2))
								(n2f (cos a)) (n2f (sin a)) (n2f rx) (n2f kind) (n2f (+ (n2d wide_least) (* rw (n2d wide_more))))
								(n2f lx) (n2f lz))
							(setq top (max top (+ y high))))))
				'() i0 i1)
			(task-slice))
		'() j0 j1)
	(list places top))

(defun crease-min (a b k)
	; (crease-min a b k) -> double
	;the lower of two heights, eased from one to the other where they are
	;within k, so never higher than either and no crease where they cross
	(defq d (max +double_0 (- k (abs (- a b)))))
	(if (> d +double_0) (- (min a b) (/ (* d d) (* +double_4 k))) (min a b)))

(defun land-grid (c gx gz cell v)
	; (land-grid c gx gz cell v) -> (hs los his gravels verges roofs)
	;the heights of a grid of v by v places, the first at gx gz, cell
	;apart: the ground's, moved up as high as the track, (chunk-lift), and
	;fitted to it, (chunk-carve); gravels all
	;0, the traps' gravel the track's own now
	(defq vv (* v v) land (. c :find :land) hs (doubles) lift (chunk-lift c)
		los (fill (doubles) vv +no_lo) his (fill (doubles) vv +no_hi) roofs (fill (doubles) vv +no_lo)
		hlo (fill (doubles) vv +no_lo) hhi (fill (doubles) vv +no_hi)
		gravels (fill (doubles) vv +double_0) verges (fill (doubles) vv +double_0))
	(times v (defq z (+ gz (* (n2d (!)) cell)))
		(times v (push hs (+ lift (circuit-ground (+ gx (* (n2d (!)) cell)) z land))))
		(task-slice))
	(chunk-carve c gx gz cell v los his hlo hhi verges roofs)
	;the soft bounds, a cutting's top eased onto by as much as the slopes
	;are apart allows, (crease-min), only ever lowering the land, and not
	;where a hard bound or a tunnel's roof is; a bank's foot as it was,
	;so no land is eased up beside a portal or into the track; then the
	;hard,
	;the track's high last so nothing buries it; los his then all of them,
	;for the trees to keep off
	(times vv
		(defq q (!) lo (elem-get los q) hi (elem-get his q)
			k (if (or (> (elem-get hlo q) +no_lo) (< (elem-get hhi q) +no_hi) (> (elem-get roofs q) +no_lo))
				+double_0 (min +crease_soft (* (- hi lo) +crease_share)))
			h (crease-min (max (elem-get hs q) lo) hi k)
			h (min (max h (elem-get hlo q)) (elem-get hhi q)))
		(elem-set hs q h)
		(elem-set los q (max (elem-get los q) (elem-get hlo q)))
		(elem-set his q (min (elem-get his q) (elem-get hhi q))))
	(list hs los his gravels verges roofs))

(defun land-at (c x z)
	; (land-at c x z) -> height
	;the land's height at a place, as a grid of it alone has it
	(elem-get (first (land-grid c x z +double_1 1)) 0))

(defun chunk-faces (c)
	; (chunk-faces c) -> ((x z wx wz) ...)
	;each portal block's face, kept in the circuit: its middle and the way
	;into the tunnel, the land cut along it, (chunk-land)
	(unless (defq out (. c :find :faces))
		(bind '(xs zs txs tzs) (map (# (. c :find %0)) '(:xs :zs :txs :tzs)))
		(defq n (length xs) out (map (lambda ((p way))
				(defq f (% (+ (- p (* way +portal_k)) n n) n))
				(list (elem-get xs f) (elem-get zs f) (* (n2d way) (elem-get txs p)) (* (n2d way) (elem-get tzs p))))
			(second (chunk-tunnels c))))
		(. c :insert :faces out))
	out)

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
		x0 (* (n2d cx) size) z0 (* (n2d cz) size) v (+ cells 3))
	;one place more all round, for the slopes at the edges
	(bind '(hs los his gravels verges roofs) (land-grid c (- x0 cell) (- z0 cell) cell v))
	(defq fine (land-normals hs v cell) up (< level (dec +chunk_levels)) half (/ cells 2) cw (inc half)
		coarse (if up (land-normals (first (land-grid c (- x0 (* +double_2 cell)) (- z0 (* +double_2 cell))
			(* +double_2 cell) (+ half 3))) (+ half 3) (* +double_2 cell))))
	;the mesh: two triangles a cell, then the skirts. Each place's vertex
	;made the once, its height, its normal, its gravel and verge, and the
	;height and normal up, and one under it for a skirt at the edges, not
	;under a tunnel's roof, nor hung into its tube; then the triangles'
	;corners joined in one, (cat)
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
				(doubles x (max (- y skirt) (defq roof (elem-get roofs g))) z +double_1 nx ny nz gr ve
					(max (- cy skirt) roof) cnx cny cnz)))))
	(defq corners (list) put (lambda (i j) (push corners (elem-get verts (+ (* j w) i)))))
	;a cell a portal block's face crosses is cut along the face, its front
	;the cutting's land and its back the tunnel's earth, a step there the
	;face hides, none past the block's sides; the heights where the face
	;crosses its sides each the land's just in front or just behind,
	;(land-at), the same at every level
	(defq block_side (+ (* (. c :find :width) +double_1/2) +kerb_wide +tube_side +portal_side)
		faces (filter (lambda ((fx fz &ignore))
				(and (< (- x0 +face_reach) fx (+ x0 size +face_reach)) (< (- z0 +face_reach) fz (+ z0 size +face_reach))))
			(chunk-faces c))
		at_side (Fmap 31)
		side-at (lambda (x z wx wz side)
			(defq key (str x " " z " " side))
			(unless (defq h (. at_side :find key))
				(. at_side :insert key (setq h (land-at c (+ x (* side +face_eps wx)) (+ z (* side +face_eps wz))))))
			h)
		cut-cell (lambda (i j)
			;the face that crosses cell i j near enough, if one does, its
			;corners' places along it
			(defq ps (map (lambda ((a b)) (elem-get verts (+ (* (+ j b) w) i a))) '((0 0) (0 1) (1 1) (1 0))) hit :nil)
			(each (lambda ((fx fz wx wz))
					(unless hit
						(defq ss (map (# (+ (* (- (elem-get %0 0) fx) wx) (* (- (elem-get %0 2) fz) wz))) ps)
							ls (map (# (abs (- (* (- (elem-get %0 2) fz) wx) (* (- (elem-get %0 0) fx) wz)))) ps))
						(and (< (reduce (const min) ss (first ss)) +double_0) (> (reduce (const max) ss (first ss)) +double_0)
							(< (reduce (const min) ls (first ls)) +face_reach)
							(setq hit (list ps ss wx wz fx fz)))))
				faces)
			hit)
		cut-at (lambda (a b sa sb wx wz)
			;where the face crosses from a to b, the point in front and the
			;point behind, each its side's height, (land-at), and brought to
			;the level up as it is
			(defq t (/ sa (- sa sb)) m (nums-add a (nums-scale (nums-sub b a) t))
				x (elem-get m 0) z (elem-get m 2)
				fy (doubles (side-at x z wx wz +double_-1)) by (doubles (side-at x z wx wz +double_1)))
			(list (cat (slice m 0 1) fy (slice m 2 9) fy (slice m 10 13))
				(cat (slice m 0 1) by (slice m 2 9) by (slice m 10 13))))
		cut (lambda ((ps ss wx wz fx fz))
			;the cell's front and back, each a fan of its corners and where
			;the face crosses its sides. Each of them brought to the level up
			;as it is, its own height and normal: the level up has the same
			;step along the same face, and a mean across it would hang into
			;the tunnel's mouth as the land is brought to it
			(defq front (list) back (list))
			(each (lambda (a)
					(elem-set a 9 (elem-get a 1)) (elem-set a 10 (elem-get a 4))
					(elem-set a 11 (elem-get a 5)) (elem-set a 12 (elem-get a 6)))
				ps)
			(defq crossed (list))
			(each (lambda (a sa b sb)
					(if (<= sa +double_0) (push front a))
					(if (>= sa +double_0) (push back a))
					(when (< (* sa sb) +double_0)
						(bind '(fv bv) (defq pair (cut-at a b sa sb wx wz)))
						(push crossed pair)
						(push front fv) (push back bv)))
				ps ss (cat (rest ps) (list (first ps))) (cat (rest ss) (list (first ss))))
			(each (lambda (poly)
					(each! (lambda (corner) (push corners (first poly) corner (elem-get poly (inc (!)))))
						(list poly) 1 (dec (length poly))))
				(list front back))
			;past the block's side the step closed, a wall of the land along
			;the face from its front to its back: between a crossing in the
			;block's width and one past it the front rises to the back, and
			;the land would be open there. Cut at the block's side, none of it
			;over the block's face
			(when (= (length crossed) 2)
				(bind '((fa ba) (fb bb)) crossed)
				(defq lat (# (abs (- (* (- (elem-get %0 2) fz) wx) (* (- (elem-get %0 0) fx) wz))))
					la (lat fa) lb (lat fb))
				(unless (and (<= la block_side) (<= lb block_side))
					(when (< la block_side)
						(defq t (/ (- block_side la) (- lb la))
							fa (nums-add fa (nums-scale (nums-sub fb fa) t)) ba (nums-add ba (nums-scale (nums-sub bb ba) t))))
					(when (< lb block_side)
						(defq t (/ (- block_side lb) (- la lb))
							fb (nums-add fb (nums-scale (nums-sub fa fb) t)) bb (nums-add bb (nums-scale (nums-sub ba bb) t))))
					;fa fb bb ba goes round the way out of the face when the back
					;is over the front and fb is to fa's left looking out of it
					(defq out_n (doubles (neg wx) +double_0 (neg wz)) in_n (nums-scale out_n +double_-1)
						way_n (if (> (* (- (elem-get ba 1) (elem-get fa 1))
								(- (* (- (elem-get fb 2) (elem-get fa 2)) wx) (* (- (elem-get fb 0) (elem-get fa 0)) wz))) +double_0)
							out_n in_n)
						back_n (nums-scale way_n +double_-1)
						wall (lambda (v n) (cat (slice v 0 4) n (doubles +double_0 +double_0) (slice v 1 2) n))
						wfa (wall fa way_n) wfb (wall fb way_n) wba (wall ba way_n) wbb (wall bb way_n)
						bfa (wall fa back_n) bfb (wall fb back_n) bba (wall ba back_n) bbb (wall bb back_n))
					;both ways round, seen from either side, each side its own
					;normal
					(push corners wfa wfb wbb wfa wbb wba bfa bbb bfb bfa bba bbb)))))
	(times cells (defq j (!))
		(times cells (defq i (!))
			(cond
				((and (nempty? faces) (defq hit (cut-cell i j))) (cut hit))
				(:t (put i j) (put i (inc j)) (put (inc i) (inc j))
					(put i j) (put (inc i) (inc j)) (put (inc i) j)))))
	;the skirts, each edge of a cell at the chunk's edge hung down; one a
	;face crosses hung in two, each side's part from its own height, the
	;cell's cut, not across the step into the tunnel's mouth
	(defq vert-at (lambda (i j) (elem-get verts (+ (* j w) i)))
		skirt-at (lambda (i j) (elem-get skirts (+ (* j w) i)))
		hung (lambda (p h) (cat (slice p 0 1) (slice h 1 2) (slice p 2 9) (slice h 9 10) (slice p 10 13)))
		;from p to q and down, facing out of the chunk, back for an edge
		;walked the other way round it
		skirt-seg (lambda (p q hp hq back)
			(if back (push corners p hq q p hp hq) (push corners p q hq p hq hp))))
	(times cells (defq k (!))
		(each (lambda ((ai aj bi bj ci cj back))
				(defq a (vert-at ai aj) b (vert-at bi bj) ha (skirt-at ai aj) hb (skirt-at bi bj)
					hit (if (nempty? faces) (cut-cell ci cj)) sa +double_0 sb +double_0)
				(when hit
					(defq wx (elem-get hit 2) wz (elem-get hit 3) fx (elem-get hit 4) fz (elem-get hit 5)
						sa (+ (* (- (elem-get a 0) fx) wx) (* (- (elem-get a 2) fz) wz))
						sb (+ (* (- (elem-get b 0) fx) wx) (* (- (elem-get b 2) fz) wz))))
				(cond
					((< (* sa sb) +double_0)
						(bind '(fv bv) (cut-at a b sa sb wx wz))
						(defq pa (if (< sa +double_0) fv bv) pb (if (< sa +double_0) bv fv))
						(skirt-seg a pa ha (hung pa ha) back) (skirt-seg pb b (hung pb hb) hb back))
					((skirt-seg a b ha hb back))))
			(list (list k 0 (inc k) 0 k 0 :nil) (list k cells (inc k) cells k (dec cells) :t)
				(list 0 k 0 (inc k) 0 k :t) (list cells k cells (inc k) (dec cells) k :nil))))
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

(defun tube-profile (tw)
	; (tube-profile tw) -> ((d y nd ny) ...)
	;the tube across, an upturned U, from its right foot up its wall, over
	;its arch and down its left wall: each point across and up of the road's
	;middle, level, not banked with the road, and the way in there, across
	;and up. Its feet are +portal_deep under the road, so whatever the
	;road's bank nothing of it is seen under the road's edges, and it has
	;no floor: the road is the road, the land cut away round it
	(defq out (list (list (neg tw) (neg +portal_deep) +double_1 +double_0) (list (neg tw) +tube_wall +double_1 +double_0)))
	(each! (lambda ()
			(defq a (* +double_pi (- +double_1 (/ (n2d (!)) (n2d +tube_segs)))) c (cos a) s (sin a))
			(push out (list (* tw c) (+ +tube_wall (* +tube_arch s)) (neg c) (neg s))))
		'() 1 +tube_segs)
	(push out (list tw +tube_wall +double_-1 +double_0) (list tw (neg +portal_deep) +double_-1 +double_0)))

(defun tube-top (c d)
	; (tube-top c d) -> :nil | metres
	;how high over the road a tunnel's tube is d metres off its middle, its
	;arch over its walls, :nil out past them
	(defq tw (+ (* (. c :find :width) +double_1/2) +kerb_wide +tube_side) f (/ d tw))
	(if (< f +double_1) (+ +tube_wall (* +tube_arch (sqrt (- +double_1 (* f f)))))))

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

(defun portal-rim (d y wide top)
	; (portal-rim d y wide top) -> (d y)
	;where a point of the tube's edge goes out to on the portal's rectangle,
	;wide out each side and as high as top, from the middle of the arch,
	;its feet and walls straight out to the sides
	(cond
		((<= y +tube_wall) (list (if (< d +double_0) (neg wide) wide) y))
		(:t (defq my (- y +tube_wall)
				s (min (if (/= d +double_0) (/ wide (abs d)) +no_hi) (/ (- top +tube_wall) my)))
			(list (* d s) (+ +tube_wall (* my s))))))

(defun chunk-road (c piece)
	; (chunk-road c piece) -> (box verts)
	;a piece of the road, a strip across it at each sample, a solid: the
	;road and its kerbs, a flat edge each side, a trap's gravel past it,
	;its sides and its underside; a bridge's deck, parapets and columns, a
	;tunnel's tube and portals, the walls each side of a road under a
	;crossing. All of it of the track alone, the land made to fit it
	(bind '(xs zs txs tzs hs banks) (map (# (. c :find %0)) '(:xs :zs :txs :tzs :hs :banks)))
	(bind '(kl kr) (chunk-side-runs c :kerb_sides (. c :find :kerbs)))
	(bind '(gl gr) (chunk-side-runs c :gravel_sides (chunk-traps c)))
	(bind '(rl rr) (chunk-barrier-reach c))
	(defq n (length xs) step (. c :find :step) hw (* (. c :find :width) +double_1/2)
		bridges (chunk-bridges c) ramps (chunk-ramps c) unders (chunk-underpasses c) seats (chunk-seats c)
		barriers (chunk-barriers c) stands (chunk-stands c)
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
	(defq level (lambda (i d rise)
		;the place across the road at sample i, d to the left, so far over
		;its middle, level across, not banked: a tunnel's tube and portals
		(defq i (% (+ i n n) n) tx (elem-get txs i) tz (elem-get tzs i)
			p (doubles (- (elem-get xs i) (* tz d)) (+ (elem-get hs i) rise) (+ (elem-get zs i) (* tx d))))
		(setq box_lo (nums-min box_lo p) box_hi (nums-max box_hi p))
		(list p (const (doubles +double_0 +double_1 +double_0)))))
	(defq put (lambda ((p up) along across concrete)
		(push out (first p) (second p) (third p) +double_1 (first up) (second up) (third up) along across concrete)))
	(defq side-way (lambda (i side)
		;the way out of the road's side at sample i, level
		(defq i (% i n))
		(doubles (* (n2d side) (neg (elem-get tzs i))) +double_0 (* (n2d side) (elem-get txs i)))))
	(defq face (lambda (a b c2 d2 n0 n1 along0 along1 kind &optional back)
		;a face of a bridge, its normal its own, n0 at sample i and n1 at i1,
		;kind +concrete or +painted, back as (quad)
		(quad (list (first a) n0) (list (first b) n0) (list (first c2) n1) (list (first d2) n1)
			along0 along1 +double_0 +double_0 kind back)))
	(defq quad (lambda (a b c2 d2 along0 along1 across0 across1 concrete &optional back)
		;two triangles, a b c2 and a c2 d2, each counter clockwise seen from
		;the side its normal is out of, so a solid can be drawn culled; back
		;for corners given the other way round, as a mirror of another's
		;are, the same two the other way round
		(cond
			(back
				(put a along0 across0 concrete) (put d2 along1 across0 concrete) (put c2 along1 across1 concrete)
				(put a along0 across0 concrete) (put c2 along1 across1 concrete) (put b along0 across1 concrete))
			(:t
				(put a along0 across0 concrete) (put b along0 across1 concrete) (put c2 along1 across1 concrete)
				(put a along0 across0 concrete) (put c2 along1 across1 concrete) (put d2 along1 across0 concrete)))))
	(defq portal-block (lambda (p way)
		;a portal at sample p, the tunnel on along the road's way way: a solid
		;block of concrete round the bore, an upturned U as the tube is, level
		;across, from +portal_reach out of the tunnel to as far into it,
		;+portal_side past the tube's sides, from +portal_deep under the road
		;to +portal_lip over the land kept over the tube's roof, so no step of
		;it is seen over the block's top. Its faces each end, the
		;end out of the tunnel with a band of blocks round the arch; its
		;sides and its top; and the bore through it out to where the tube
		;starts. None of it is under the road, so none comes up through it;
		;it looks right from any side, and holds the land left out round the
		;bore
		(defq k +portal_k pf (- p (* way k)) pb (+ p (* way k))
			wide (+ tw +portal_side) top (+ +tube_crown +tube_cover +land_cover +portal_lip)
			edge (map (lambda ((d y &ignore)) (portal-out d y +double_0)) profile)
			band (map (lambda ((d y &ignore)) (portal-out d y +portal_band)) profile)
			rim (map (lambda ((d y &ignore)) (portal-rim d y wide top)) profile)
			up (doubles +double_0 +double_1 +double_0))
		(each (lambda (i face_n ring kind back)
				;a face of the block at sample i: the ring round the arch, then
				;out to the rectangle, its corners filled, and under the road
				(defq arc +double_0)
				(each (lambda (ea eb ba bb ra rb)
						(bind '(ead eay) ea) (bind '(ebd eby) eb) (bind '(bad bay) ba) (bind '(bbd bby) bb)
						(bind '(rad ray) ra) (bind '(rbd rby) rb)
						(defq next (+ arc (sqrt (+ (* (- ebd ead) (- ebd ead)) (* (- eby eay) (- eby eay))))))
						(portal-quad i face_n ead eay ebd eby bbd bby bad bay arc next ring back)
						(portal-quad i face_n bad bay bbd bby rbd rby rad ray arc next kind back)
						;a corner of the rectangle between a side and the top
						(when (nql (< ray (- top +portal_lip)) (< rby (- top +portal_lip)))
							(defq cd (if (< (+ rad rbd) +double_0) (neg wide) wide))
							(portal-quad i face_n rad ray rbd rby cd top cd top arc next kind back))
						(setq arc next))
					edge (rest edge) band (rest band) rim (rest rim))
				;under the road, from its face down to the block's foot, so the
				;bore is closed under the road, its top the road's very surface,
				;banked across the road and level past its edges, in three, a
				;straight top across all of it standing over the road's low side
				(defq ii (% (+ i n n) n))
				(each (lambda (da db)
						(defq c0 (at ii da +double_0) c1 (at ii db +double_0)
							c2 (level i db (neg +portal_deep)) c3 (level i da (neg +portal_deep)))
						(quad (list (first c0) face_n) (list (first c1) face_n) (list (first c2) face_n) (list (first c3) face_n)
							+double_0 +double_0 +double_0 +double_0 kind back))
					(list (neg tw) (neg hw) hw) (list (neg hw) hw tw)))
			(list pf pb)
			(list (nums-scale (doubles (elem-get txs (% (+ pf n) n)) +double_0 (elem-get tzs (% (+ pf n) n))) (n2d (neg way)))
				(nums-scale (doubles (elem-get txs (% (+ pb n) n)) +double_0 (elem-get tzs (% (+ pb n) n))) (n2d way)))
			(list +painted +concrete) (list +concrete +concrete) (list (> way 0) (< way 0)))
		;its sides, top and bottom from end to end, and the bore through it
		;from its end out of the tunnel to where the tube starts
		(each! (lambda ()
				(defq i (% (+ (!) n n) n) i1 (% (inc i) n) a0 (* (n2d (!)) step) a1 (+ a0 step))
				(each (lambda (side)
						(defq sd (* (n2d side) wide) out0 (side-way i side) out1 (side-way i1 side))
						(face (level i sd top) (level i sd (neg +portal_deep)) (level i1 sd (neg +portal_deep)) (level i1 sd top)
							out0 out1 a0 a1 +concrete (< side 0)))
					'(1 -1))
				(face (level i (neg wide) top) (level i wide top) (level i1 wide top) (level i1 (neg wide) top)
					up up a0 a1 +concrete)
				;the bore as the tube is, its walls and arch, so the tunnel starts
				;at the block's front; its floor the track's own flat edge, none
				;laid over it to fight it
				(when (if (> way 0) (< (!) p) (>= (!) p))
					(defq kind (+ +inside +concrete))
					(each (lambda ((da ya na ma) (db yb nb mb))
							(defq pa0 (level i da ya) pb0 (level i db yb) pa1 (level i1 da ya) pb1 (level i1 db yb))
							(put (list (first pa0) (tube-way txs tzs i na ma)) a0 da kind)
							(put (list (first pb1) (tube-way txs tzs i1 nb mb)) a1 db kind)
							(put (list (first pb0) (tube-way txs tzs i nb mb)) a0 db kind)
							(put (list (first pa0) (tube-way txs tzs i na ma)) a0 da kind)
							(put (list (first pa1) (tube-way txs tzs i1 na ma)) a1 da kind)
							(put (list (first pb1) (tube-way txs tzs i1 nb mb)) a1 db kind))
						profile (rest profile))))
			'() (min pf pb) (max pf pb))))
	(defq portal-quad (lambda (i out_n d0 y0 d1 y1 d2 y2 d3 y3 a0 a1 kind back)
		;a quad of a portal's face, corners across and up of its sample i,
		;back as (quad)
		(defq c0 (list (first (level i d0 y0)) out_n) c1 (list (first (level i d1 y1)) out_n)
			c2 (list (first (level i d2 y2)) out_n) c3 (list (first (level i d3 y3)) out_n))
		(cond
			(back
				(put c0 a0 d0 kind) (put c1 a1 d1 kind) (put c2 a1 d2 kind)
				(put c0 a0 d0 kind) (put c2 a1 d2 kind) (put c3 a0 d3 kind))
			(:t
				(put c0 a0 d0 kind) (put c2 a1 d2 kind) (put c1 a1 d1 kind)
				(put c0 a0 d0 kind) (put c3 a0 d3 kind) (put c2 a1 d2 kind)))))
	(each! (lambda ()
			(task-slice)
			(defq i (!) i1 (inc i) a0 (* (n2d i) step) a1 (* (n2d i1) step)
				;the road's columns across, the kerbs' outer edges where there are
				;kerbs, else on the road's edges: a kerb its full width the whole of
				;a segment it is at either end of, so it ends square across, red and
				;white to its end, no wedge of the edge beside it
				kerb_r (* +kerb_wide (max (elem-get kr (% i n)) (elem-get kr (% i1 n))))
				kerb_l (* +kerb_wide (max (elem-get kl (% i n)) (elem-get kl (% i1 n))))
				cols0 (list (neg (+ hw kerb_r)) (neg hw) hw (+ hw kerb_l))
				cols1 cols0)
			;in a tunnel the road is lit by its lamps, not the day, +inside more
			(defq inside (and (> (elem-get tunnels (% i n)) +double_0) (> (elem-get tunnels (% i1 n)) +double_0))
				road_kind (if inside +inside +double_0))
			;a kerb stands +kerb_lift proud of the road and the edge, a riser
			;each side of it, rising from them over its first segment and
			;back over its last, so no end of it is open or square
			(defq lifts (list
					(list (if (> (elem-get kr (% i n)) +double_0) (neg +kerb_lift) +double_0)
						(if (> (elem-get kr (% i1 n)) +double_0) (neg +kerb_lift) +double_0))
					(list +double_0 +double_0)
					(list (if (> (elem-get kl (% i n)) +double_0) (neg +kerb_lift) +double_0)
						(if (> (elem-get kl (% i1 n)) +double_0) (neg +kerb_lift) +double_0))))
			(each! (lambda ()
					(defq k (!) d0 (elem-get cols0 k) e0 (elem-get cols0 (inc k)) d1 (elem-get cols1 k) e1 (elem-get cols1 (inc k)))
					(bind '(y0 y1) (elem-get lifts k))
					;a kerb of no width at either end, none
					(unless (and (= d0 e0) (= d1 e1))
						(quad (at i d0 y0) (at i e0 y0) (at i1 e1 y1) (at i1 d1 y1)
							a0 a1 d0 e0 road_kind)))
				'() 0 3)
			(each (lambda (side width k)
					(bind '(y0 y1) (elem-get lifts k))
					(when (and (> width +double_0) (or (< y0 +double_0) (< y1 +double_0)))
						(defq sd (n2d side) di (* sd hw) dk (* sd (+ hw width)) out0 (side-way i side) out1 (side-way i1 side))
						(face (at i di +double_0) (at i di y0) (at i1 di y1) (at i1 di +double_0)
							(nums-scale out0 +double_-1) (nums-scale out1 +double_-1) a0 a1 (+ road_kind +painted) (< side 0))
						(face (at i dk y0) (at i dk +double_0) (at i1 dk +double_0) (at i1 dk y1)
							out0 out1 a0 a1 (+ road_kind +painted) (< side 0))))
				'(1 -1) (list kerb_l kerb_r) '(2 0))
			;off a bridge and out of a tunnel, the track's bed: a flat edge each
			;side past the kerbs, out to +bed_edge past the road's edge, level
			;with it, a trap's gravel past that, and its sides down +bed_deep and
			;its underside
			(unless (or inside (and (> (elem-get bridges (% i n)) +double_0) (> (elem-get bridges (% i1 n)) +double_0)))
				(defq we (+ hw +bed_edge) down (doubles +double_0 +double_-1 +double_0)
					ol0 (+ we (elem-get gl (% i n))) ol1 (+ we (elem-get gl (% i1 n)))
					or0 (neg (+ we (elem-get gr (% i n)))) or1 (neg (+ we (elem-get gr (% i1 n))))
					;where a barrier and a stand stand, (chunk-barrier-reach)
					bl0 (+ we (max (elem-get gl (% i n)) (elem-get rl (% i n)))) bl1 (+ we (max (elem-get gl (% i1 n)) (elem-get rl (% i1 n))))
					br0 (neg (+ we (max (elem-get gr (% i n)) (elem-get rr (% i n))))) br1 (neg (+ we (max (elem-get gr (% i1 n)) (elem-get rr (% i1 n))))))
				(quad (at i (last cols0) +double_0) (at i we +double_0) (at i1 we +double_0) (at i1 (last cols1) +double_0)
					a0 a1 (last cols0) we +concrete)
				(quad (at i (neg we) +double_0) (at i (first cols0) +double_0) (at i1 (first cols1) +double_0) (at i1 (neg we) +double_0)
					a0 a1 (neg we) (first cols0) +concrete)
				(if (or (> ol0 we) (> ol1 we))
					(quad (at i we +double_0) (at i ol0 +double_0) (at i1 ol1 +double_0) (at i1 we +double_0) a0 a1 we ol0 +gravel))
				(if (or (< or0 (neg we)) (< or1 (neg we)))
					(quad (at i or0 +double_0) (at i (neg we) +double_0) (at i1 (neg we) +double_0) (at i1 or1 +double_0) a0 a1 or0 (neg we) +gravel))
				(face (at i ol0 +double_0) (at i ol0 +bed_deep) (at i1 ol1 +bed_deep) (at i1 ol1 +double_0)
					(side-way i 1) (side-way i1 1) a0 a1 +concrete)
				(face (at i or0 +bed_deep) (at i or0 +double_0) (at i1 or1 +double_0) (at i1 or1 +bed_deep)
					(side-way i -1) (side-way i1 -1) a0 a1 +concrete)
				(face (at i ol0 +bed_deep) (at i or0 +bed_deep) (at i1 or1 +bed_deep) (at i1 ol1 +bed_deep) down down
					a0 a1 +concrete)
				;a barrier each side where there is one, at the track's outer edge
				;or past a trap's gravel at its full width, (chunk-barrier-reach),
				;its face to the road, its top and its back, down into the ground
				;as deep as the bed, red and white blocks
				(each (lambda (side heights o0 o1)
						(defq h0 (* +wall_high (elem-get heights (% i n))) h1 (* +wall_high (elem-get heights (% i1 n))))
						(when (or (> h0 +double_0) (> h1 +double_0))
							(defq sd (n2d side) i0 (- o0 (* sd +wall_thick)) j1 (- o1 (* sd +wall_thick))
								out0 (side-way i side) out1 (side-way i1 side))
							(face (at i i0 +bed_deep) (at i i0 (neg h0)) (at i1 j1 (neg h1)) (at i1 j1 +bed_deep)
								(nums-scale out0 +double_-1) (nums-scale out1 +double_-1) a0 a1 +painted (< side 0))
							(quad (at i i0 (neg h0)) (at i o0 (neg h0)) (at i1 o1 (neg h1)) (at i1 j1 (neg h1)) a0 a1 i0 o0 +painted (< side 0))
							(face (at i o0 (neg h0)) (at i o0 +bed_deep) (at i1 o1 +bed_deep) (at i1 o1 (neg h1))
								out0 out1 a0 a1 +painted (< side 0))))
					'(1 -1) barriers (list bl0 br0) (list bl1 br1))
				;a stand each side where there is one, past the barrier, its
				;steps rising away from the road, the crowd on them, seen on their
				;fronts from the road and their tops from over them, solid: each
				;step's riser and its top, its back and its underside, and its
				;ends
				(each (lambda (side flags o0 o1)
						(defq g0 (> (elem-get flags (% i n)) +double_0) g1 (> (elem-get flags (% i1 n)) +double_0))
						(when (or g0 g1)
							(defq sd (n2d side) b0 (+ o0 (* sd +stand_gap)) b1 (+ o1 (* sd +stand_gap))
								deep (* sd +stand_tread (n2d +stand_steps)) top (* +stand_rise (n2d +stand_steps))
								out0 (side-way i side) out1 (side-way i1 side)
								in0 (nums-scale out0 +double_-1) in1 (nums-scale out1 +double_-1)
								down (const (doubles +double_0 +double_-1 +double_0))
								;its end at sample j, facing way along the road: a wall
								;+wall_thick thick out past the steps, its top sloping from
								;the front up to the back, +stand_rail over the edges of the
								;steps; its face out, its face to the steps, its top, its
								;front to the road and its back
								stand-end (lambda (j b way)
									(defq k (% j n) along (nums-scale (doubles (elem-get txs k) +double_0 (elem-get tzs k)) way) a (* (n2d j) step)
										flip (nql (< way +double_0) (< sd +double_0)) back (nums-scale along +double_-1) up (second (at j b +double_0))
										front_lo (at j b +bed_deep) front_hi (at j b (neg (+ +stand_rise +stand_rail)))
										back_hi (at j (+ b deep) (neg (+ top +stand_rail))) back_lo (at j (+ b deep) +bed_deep)
										shift (lambda ((p w)) (list (nums-add p (nums-scale along +wall_thick)) w))
										out_front_lo (shift front_lo) out_front_hi (shift front_hi)
										out_back_hi (shift back_hi) out_back_lo (shift back_lo))
									(face out_back_lo out_front_lo out_front_hi out_back_hi along along a a +concrete flip)
									(face front_lo back_lo back_hi front_hi back back a a +concrete flip)
									(face front_hi back_hi out_back_hi out_front_hi up up a a +concrete flip)
									(face front_lo front_hi out_front_hi out_front_lo in0 in0 a a +concrete flip)
									(face back_hi back_lo out_back_lo out_back_hi out0 out0 a a +concrete flip)))
							(when (and g0 g1)
								;the seats' steps, or at the aisle steps half as deep and
								;high, for the crowd to walk up, black rubber treads on
								;concrete risers
								(defq aisle (> (elem-get flags (% i n)) +double_1) steps (if aisle (* 2 +stand_steps) +stand_steps)
									tread (if aisle (* +stand_tread +double_1/2) +stand_tread) rise (if aisle (* +stand_rise +double_1/2) +stand_rise)
									seat (if aisle +rubber +crowd) foot (if aisle +rubber +crowd))
								(times steps
									(defq t (!) xa0 (+ b0 (* sd tread (n2d t))) xa1 (+ b1 (* sd tread (n2d t)))
										xb0 (+ xa0 (* sd tread)) xb1 (+ xa1 (* sd tread))
										lo (if (= t 0) +bed_deep (neg (* rise (n2d t)))) hi (neg (* rise (n2d (inc t)))))
									;a riser, how far up it across, its top a step's rise, a
									;tread how far back, for the crowd, road_lit.shader's
									;(seated), and an aisle's white strip along each step's
									;edge, the first's too, though its riser goes into the bed
									(quad (list (first (at i xa0 lo)) in0) (list (first (at i xa0 hi)) in0)
										(list (first (at i1 xa1 hi)) in1) (list (first (at i1 xa1 lo)) in1)
										a0 a1 (- rise (- lo hi)) rise (if (and (= t 0) (not aisle)) +concrete seat) (< side 0))
									(quad (at i xa0 hi) (at i xb0 hi) (at i1 xb1 hi) (at i1 xa1 hi) a0 a1 +double_0 tread foot (< side 0)))
								;an aisle's cheeks: where it meets seats, at each seat's step
								;the gap over the aisle's lower step to the seat's, closed, or
								;the hollow under the seats is seen through it; each faces
								;into the aisle, the way back along the road from the seats
								;past its far end, on along it from those before its near
								(when aisle
									(each (lambda ((j b nb way))
											(defq f (elem-get flags (% (+ nb n) n)))
											(when (and (> f +double_0) (<= f +double_1) (> (elem-get flags (% (+ nb n 1) n)) +double_0))
												(defq k (% j n) into (nums-scale (doubles (elem-get txs k) +double_0 (elem-get tzs k)) (neg way)) a (* (n2d j) step))
												(times +stand_steps
													(defq t (n2d (!)) cheek_in (+ b (* sd +stand_tread t)) cheek_out (+ cheek_in (* sd +stand_tread +double_1/2))
														lo (neg (+ (* +stand_rise t) (* +stand_rise +double_1/2))) hi (neg (* +stand_rise (+ t +double_1))))
													(face (at j cheek_out lo) (at j cheek_in lo) (at j cheek_in hi) (at j cheek_out hi) into into a a +concrete
														(eql (< way +double_0) (< side 0))))))
										(list (list i b0 (dec i) +double_-1) (list i1 b1 i1 +double_1))))
								(face (at i (+ b0 deep) (neg (+ top +stand_rail))) (at i (+ b0 deep) +bed_deep)
									(at i1 (+ b1 deep) +bed_deep) (at i1 (+ b1 deep) (neg (+ top +stand_rail)))
									out0 out1 a0 a1 +concrete (< side 0))
								(face (at i (+ b0 deep) +bed_deep) (at i b0 +bed_deep) (at i1 b1 +bed_deep) (at i1 (+ b1 deep) +bed_deep)
									down down a0 a1 +concrete (< side 0)))
							(cond
								((and g1 (not g0)) (stand-end i1 b1 +double_-1))
								((and g0 (not g1)) (stand-end i b0 +double_1)))))
					'(1 -1) stands (list bl0 br0) (list bl1 br1))
				;under a crossing a wall each side at the edge's end, up to under
				;the deck of the road over, solid: its face to the road, its top
				;and its back down to the bed's underside, and an end where it
				;stops, under the deck's side, between samples as that falls
				(each (lambda (side heights ins)
						(defq e0 (elem-get ins (% i n)) e1 (elem-get ins (% i1 n)))
						(when (or (> e0 +double_0) (> e1 +double_0))
							(defq u0 (elem-get heights (% i n)) u1 (elem-get heights (% i1 n))
								si (* (n2d side) we) so (* (n2d side) (+ we +under_thick))
								out0 (side-way i side) out1 (side-way i1 side) in0 (nums-scale out0 +double_-1)
								t0 (if (> e0 +double_0) +double_0 (/ e0 (- e0 e1)))
								t1 (if (> e1 +double_0) +double_1 (/ e0 (- e0 e1)))
								;a place at sample i across d, so far up, and as far
								;along to i1 as t
								cut (lambda (d u_a u_b t)
									(bind '((pa &ignore) (pb &ignore)) (list (at i d (neg u_a)) (at i1 d (neg u_b))))
									(nums-add pa (nums-scale (nums-sub pb pa) t)))
								ui (lambda (t) (+ u0 (* t (- u1 u0))))
								b0 (+ a0 (* t0 (- a1 a0))) b1 (+ a0 (* t1 (- a1 a0)))
								ri0 (cut si u0 u1 t0) ri1 (cut si u0 u1 t1) ro0 (cut so u0 u1 t0) ro1 (cut so u0 u1 t1)
								fi0 (cut si +double_0 +double_0 t0) fi1 (cut si +double_0 +double_0 t1)
								fo0 (cut so (neg +bed_deep) (neg +bed_deep) t0) fo1 (cut so (neg +bed_deep) (neg +bed_deep) t1)
								up (const (doubles +double_0 +double_1 +double_0)))
							(face (list fi0) (list ri0) (list ri1) (list fi1) in0 in0 b0 b1 +concrete (< side 0))
							(face (list ri0) (list ro0) (list ro1) (list ri1) up up b0 b1 +concrete (< side 0))
							(face (list ro0) (list fo0) (list fo1) (list ro1) out0 out0 b0 b1 +concrete (< side 0))
							;its ends, where it stops between samples or is cut
							(defq way (vector-norm (nums-sub fi1 fi0)))
							(if (> t0 +double_0)
								(face (list (cut si +double_0 +double_0 t0)) (list (cut so (neg +bed_deep) (neg +bed_deep) t0)) (list ro0) (list ri0)
									(nums-scale way +double_-1) (nums-scale way +double_-1) b0 b0 +concrete (< side 0)))
							(if (< t1 +double_1)
								(face (list fi1) (list ri1) (list ro1) (list fo1) way way b1 b1 +concrete (< side 0)))))
					'(1 -1) (slice unders 0 2) (slice unders 2 4)))
			;the tube, its walls and arch round the road, facing in, and a
			;walkway each side from the kerbs' place to its walls
			(when inside
				(quad (at i (last cols0) +double_0) (at i tw +double_0) (at i1 tw +double_0) (at i1 (last cols1) +double_0)
					a0 a1 (last cols0) tw (+ +inside +concrete))
				(quad (at i (neg tw) +double_0) (at i (first cols0) +double_0) (at i1 (first cols1) +double_0) (at i1 (neg tw) +double_0)
					a0 a1 (neg tw) (first cols0) (+ +inside +concrete))
				(each (lambda ((da ya na ma) (db yb nb mb))
						(defq pa0 (level i da ya) pb0 (level i db yb) pa1 (level i1 da ya) pb1 (level i1 db yb))
						(put (list (first pa0) (tube-way txs tzs i na ma)) a0 da (+ +inside +concrete))
						(put (list (first pb1) (tube-way txs tzs i1 nb mb)) a1 db (+ +inside +concrete))
						(put (list (first pb0) (tube-way txs tzs i nb mb)) a0 db (+ +inside +concrete))
						(put (list (first pa0) (tube-way txs tzs i na ma)) a0 da (+ +inside +concrete))
						(put (list (first pa1) (tube-way txs tzs i1 na ma)) a1 da (+ +inside +concrete))
						(put (list (first pb1) (tube-way txs tzs i1 nb mb)) a1 db (+ +inside +concrete)))
					profile (rest profile))
				;its outside, a box round the tube, level across: its sides from
				;over its crown to under the road, its top and its underside
				(defq sw (+ tw +tube_shell) st (+ +tube_crown +tube_cover) sb (neg +portal_deep))
				(each (lambda (side)
						(defq sd (* (n2d side) sw))
						(face (level i sd st) (level i sd sb) (level i1 sd sb) (level i1 sd st)
							(side-way i side) (side-way i1 side) a0 a1 +concrete (< side 0)))
					'(1 -1))
				(face (level i (neg sw) st) (level i sw st) (level i1 sw st) (level i1 (neg sw) st)
					(const (doubles +double_0 +double_1 +double_0)) (const (doubles +double_0 +double_1 +double_0)) a0 a1 +concrete)
				(face (level i sw sb) (level i (neg sw) sb) (level i1 (neg sw) sb) (level i1 sw sb)
					(const (doubles +double_0 +double_-1 +double_0)) (const (doubles +double_0 +double_-1 +double_0)) a0 a1 +concrete))
			;a deck where the road is high over the land: past each kerb a strip
			;of concrete to a parapet wall, its face to the road, its top, and
			;its outer face down the girder's depth, and the girder's underside
			(when (and (> (elem-get bridges (% i n)) +double_0) (> (elem-get bridges (% i1 n)) +double_0))
				;the parapet's height, its paint's band and the girder's depth at
				;each end, less near a bridge's ends, (chunk-ramps)
				(defq wo (+ hw +bed_edge) wi (- wo +wall_thick) down (doubles +double_0 +double_-1 +double_0)
					f0 (elem-get ramps (% i n)) f1 (elem-get ramps (% i1 n))
					up0 (* f0 (neg +wall_high)) up1 (* f1 (neg +wall_high)) band0 (* f0 +wall_band) band1 (* f1 +wall_band)
					;how far down the girder goes at sample j, d across: its depth, or
					;over a tunnel at a crossing down to the tube's roof, level,
					;sitting on it, (chunk-seats)
					girder (lambda (j d f)
						(defq y (elem-get seats (% j n)))
						(if (> y +no_lo)
							(max +deck_least (- (elem-get (first (at j d +double_0)) 1) y))
							(max +deck_least (* f +deck_deep)))))
				(each (lambda (side)
						;the parapet as high as a barrier that runs into it, so the
						;two are one wall, no step between
						(defq sd (n2d side) si (* sd wi) so (* sd wo)
							at_side (if (> side 0) (first barriers) (second barriers))
							up0 (neg (* +wall_high (max f0 (elem-get at_side (% i n)))))
							up1 (neg (* +wall_high (max f1 (elem-get at_side (% i1 n)))))
							;the way out of this side, at each end
							out0 (side-way i side) out1 (side-way i1 side)
							in0 (nums-scale out0 +double_-1) in1 (nums-scale out1 +double_-1)
							k0 (if (> side 0) (last cols0) (first cols0))
							k1 (if (> side 0) (last cols1) (first cols1)))
						(quad (at i k0 +double_0) (at i si +double_0) (at i1 si +double_0) (at i1 k1 +double_0)
							a0 a1 k0 si +concrete (< side 0))
						(face (at i si +double_0) (at i si up0) (at i1 si up1) (at i1 si +double_0) in0 in1 a0 a1 +painted (< side 0))
						(quad (at i si up0) (at i so up0) (at i1 so up1) (at i1 si up1)
							a0 a1 si so +painted (< side 0))
						(face (at i so up0) (at i so band0) (at i1 so band1) (at i1 so up1) out0 out1 a0 a1 +painted (< side 0))
						(face (at i so band0) (at i so (girder i so f0)) (at i1 so (girder i1 so f1)) (at i1 so band1) out0 out1 a0 a1 +concrete (< side 0)))
					'(1 -1))
				(face (at i wo (girder i wo f0)) (at i (neg wo) (girder i (neg wo) f0))
					(at i1 (neg wo) (girder i1 (neg wo) f1)) (at i1 wo (girder i1 wo f1)) down down
					a0 a1 +concrete)
				;a column down to the ground, a square one, under the middle, up to
				;the girder's underside, less deep near a bridge's ends, its foot
				;under the lower of the ground and the road, a cutting of the road
				;under a crossing carving the land deep
				(when (and (= 0 (% i +column_apart)) (< (elem-get bridges (% i n)) +double_2))
					(defq m (% i n) tx (elem-get txs m) tz (elem-get tzs m) cx (elem-get xs m) cz (elem-get zs m)
						top (- (elem-get hs m) (max +deck_least (* (elem-get ramps m) +deck_deep))) foot (- (elem-get hs m) +column_sink)
						corners (map (lambda ((u w))
								(list (+ cx (* tx u) (neg (* tz w))) (+ cz (* tz u) (* tx w))))
							(list (list (neg +column_half) (neg +column_half)) (list +column_half (neg +column_half))
								(list +column_half +column_half) (list (neg +column_half) +column_half))))
					(each (lambda ((ax az) (bx bz))
							(defq outward (vector-norm (doubles (- bz az) +double_0 (- ax bx))))
							(quad (list (doubles ax top az) outward) (list (doubles bx top bz) outward)
								(list (doubles bx foot bz) outward) (list (doubles ax foot az) outward)
								top foot +double_0 +column_half +concrete)
							(setq box_lo (nums-min box_lo (doubles ax foot az))))
						corners (cat (rest corners) (list (first corners)))))))
		'() s0 s1)
	;the portals of this piece's samples, each a block round the bore
	(each (lambda ((p way))
			(and (>= p s0) (< p s1) (portal-block p way)))
		portals)
	(list (cat box_lo box_hi) out))

;module
(export-symbols '(tube-top land-at chunk-land chunk-road chunk-tunnels chunk-bridges chunk-cross-reach chunk-barriers chunk-traps chunk-stands))
(env-pop)
