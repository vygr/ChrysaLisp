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
(import "lib/mesh/sweep.inc")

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
	;how long a stand's seats are between its aisles at most, in samples
	+stand_aisle_apart 15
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
		(* (curve-sine (. c :find :txs) (. c :find :tzs) i j) (. c :find :step)))))))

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
	;2 an aisle from that sample to the next, at each end by its end walls
	;and between, as many as leave no more than +stand_aisle_apart of seats
	;between two, as far apart as each other, or 0, both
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
					(defq at (if (> side 0) left right))
					(each! (lambda () (defq k (% (+ (!) n n) n)) (elem-set at k (max (elem-get at k) +double_1))) '() i0 (inc i1))))
			;the aisles of each whole stand, its runs met as they are: one at each
			;end and as many between as leave the seats no longer than
			;+stand_aisle_apart, as far apart as each other
			aisles (lambda (at)
				(when (defq z (some (# (if (= %0 +double_0) (!))) at))
					(defq a :nil j (inc z))
					(while (<= j (+ z n))
						(defq on (> (elem-get at (% j n)) +double_0))
						(cond
							((and on (not a)) (setq a j))
							((and (not on) a)
								;samples a to j - 1, its segments a to j - 2
								(defq last_seg (- j 2) segs (inc (- last_seg a))
									k (max 1 (/ (+ (dec segs) (dec +stand_aisle_apart)) +stand_aisle_apart)))
								(when (> segs 0)
									(times (inc k)
										(elem-set at (% (+ a (/ (* (!) (dec segs)) k)) n) +double_2)))
								(setq a :nil)))
						(setq j (inc j)))))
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
		(aisles left)
		(aisles right)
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
			slab_reach (+ (max el er tube) +berm
				(max +slope_reach (+ +slope_more (/ (abs (- (+ (elem-get grounds i) lift) (elem-get hs i))) +fill_slope)))))
		(when (and (> x (- x0 slab_reach)) (< x (+ x0 far slab_reach)) (> z (- z0 slab_reach)) (< z (+ z0 far slab_reach)))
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
					(when (< (defq apart (curve-apart i p n)) near)
						(defq f (% (+ (- p (* way +portal_k)) n n) n))
						(setq near apart block (<= apart +portal_k)
							guard (list (elem-get xs f) (elem-get zs f)
								(* (n2d way) (elem-get txs p)) (* (n2d way) (elem-get tzs p))))))
				portals)
			(defq
				;the places of the grid its slab may hold
				rx (+ (* (abs nx) slab_reach) step) rz (+ (* (abs nz) slab_reach) step)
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
							(when (and (<= ad slab_reach) (<= (abs a) (* step (+ +slab_spread (* ak ad))))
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
															(> (curve-apart i (n2i led) n) parts_apart))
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

(defun chunk-swept (c piece)
	; (chunk-swept c piece) -> ((solid from to) ...)
	;the furniture of a piece of the road, each run of it a closed solid of
	;its own, and the samples of the track it was made for, all of them the
	;piece's own, so none is made by two: swept along the track as a path,
	;(path-make), (sweep-along), the track's bed, barriers, walls under
	;crossings, bridges and tunnels
	(bind '(xs zs txs tzs hs banks) (map (# (. c :find %0)) '(:xs :zs :txs :tzs :hs :banks)))
	(bind '(kl kr) (chunk-side-runs c :kerb_sides (. c :find :kerbs)))
	(bind '(gl gr) (chunk-side-runs c :gravel_sides (chunk-traps c)))
	(bind '(rl rr) (chunk-barrier-reach c))
	(defq n (length xs) step (. c :find :step) hw (* (. c :find :width) +double_1/2)
		bridges (chunk-bridges c) barriers (chunk-barriers c) tunnels (first (chunk-tunnels c))
		ramps (chunk-ramps c) seats (chunk-seats c)
		s0 (* piece +road_piece) s1 (min n (+ s0 +road_piece))
		spine (path-make xs zs hs txs tzs banks step hw) solids (list)
		kit-attrs (lambda (along across kind) (doubles along across kind))
		;each run of segments in this piece the test holds for, swept
		runs (lambda (seg? section)
			(defq i s0)
			(while (< i s1)
				(cond
					((seg? i)
						(defq j0 i kit (solid-make))
						(while (and (< i s1) (seg? i)) (setq i (inc i)))
						(sweep-along kit spine j0 i section kit-attrs)
						(push solids (list kit j0 i)))
					((setq i (inc i)))))))
	;off a bridge and out of a tunnel, the track's bed, each run of it in
	;this piece a closed solid, swept: the road, a kerb each side where there
	;is one, +kerb_lift proud of it and its risers, full width a sample
	;before and after it so it ends square, a flat edge out to +bed_edge past
	;the road's edge, level with it, a trap's gravel past that, its sides
	;down +bed_deep and its underside
	(defq bed-seg? (lambda (i) (not (or
			(and (> (elem-get tunnels (% i n)) +double_0) (> (elem-get tunnels (% (inc i) n)) +double_0))
			(and (> (elem-get bridges (% i n)) +double_0) (> (elem-get bridges (% (inc i) n)) +double_0)))))
		bed-section (lambda (i)
			(defq k (% (+ i n) n) ka (% (+ i n -1) n) kb (% (inc i) n) we (+ hw +bed_edge)
				wl (* +kerb_wide (max (elem-get kl ka) (elem-get kl k) (elem-get kl kb)))
				wr (* +kerb_wide (max (elem-get kr ka) (elem-get kr k) (elem-get kr kb)))
				ll (if (> (elem-get kl k) +double_0) (neg +kerb_lift) +double_0)
				lr (if (> (elem-get kr k) +double_0) (neg +kerb_lift) +double_0)
				ol (+ we (elem-get gl k)) or (neg (+ we (elem-get gr k))))
			(list (list or +bed_deep +concrete) (list ol +bed_deep +concrete) (list ol +double_0 +gravel)
				(list we +double_0 +concrete) (list (+ hw wl) +double_0 +painted) (list (+ hw wl) ll +double_0)
				(list hw ll +painted) (list hw +double_0 +double_0) (list (neg hw) +double_0 +painted)
				(list (neg hw) lr +double_0) (list (neg (+ hw wr)) lr +painted) (list (neg (+ hw wr)) +double_0 +concrete)
				(list (neg we) +double_0 +gravel) (list or +double_0 +concrete))))
	(runs bed-seg? bed-section)
	(task-slice)
	;a barrier each side where there is one, at the track's outer edge or
	;past a trap's gravel at its full width, (chunk-barrier-reach), off any
	;bridge or tunnel: each run of it in this piece a closed solid, swept,
	;a box +wall_thick thick as high as it is there, standing on the bed's
	;top at the gravel's edge or into the ground as deep as the bed past
	;it, red and white blocks
	(each (lambda (side heights gs rs)
			(defq sd (n2d side) we (+ hw +bed_edge)
				seg? (lambda (i) (and
					(not (and (> (elem-get tunnels (% i n)) +double_0) (> (elem-get tunnels (% (inc i) n)) +double_0)))
					(not (and (> (elem-get bridges (% i n)) +double_0) (> (elem-get bridges (% (inc i) n)) +double_0)))
					(or (> (elem-get heights (% i n)) +double_0) (> (elem-get heights (% (inc i) n)) +double_0))))
				section (lambda (i)
					(defq k (% (+ i n) n) o (* sd (+ we (max (elem-get gs k) (elem-get rs k))))
						in (- o (* sd +wall_thick)) h (neg (* +wall_high (elem-get heights k)))
						lo (min o in) hi (max o in))
					;on the bed's top at the gravel's edge, into the ground past it
					(defq foot (if (<= (elem-get rs k) (elem-get gs k)) +double_0 +bed_deep))
					(list (list lo foot +painted) (list hi foot +painted) (list hi h +painted) (list lo h +painted))))
			(runs seg? section)
			(task-slice))
		'(1 -1) barriers (list gl gr) (list rl rr))
	;under a crossing a wall each side at the edge's end, (chunk-underpasses),
	;its face to the road from the edge, its top under the deck of the road
	;over, its back down to the bed's underside: each run of it in this
	;piece a closed solid, swept, begun and ended square between samples
	;where its reach under the deck falls to 0
	(defq unders (chunk-underpasses c) we (+ hw +bed_edge) wb (+ we +under_thick))
	(each (lambda (side heights ins)
			(defq wall_reach (lambda (i) (elem-get ins (% (+ i n) n)))
				seg? (lambda (i) (or (> (wall_reach i) +double_0) (> (wall_reach (inc i)) +double_0)))
				section (lambda (i)
					(defq u (neg (elem-get heights (% (+ i n) n))))
					(if (> side 0)
						(list (list we +double_0 +concrete) (list wb +bed_deep +concrete) (list wb u +concrete) (list we u +concrete))
						(list (list (neg we) +double_0 +concrete) (list (neg we) u +concrete) (list (neg wb) u +concrete)
							(list (neg wb) +bed_deep +concrete))))
				i s0)
			(while (< i s1)
				(cond
					((seg? i)
						(defq j0 i kit (solid-make))
						(while (and (< i s1) (seg? i)) (setq i (inc i)))
						;where the reach crosses 0, into the first segment and the last
						(defq r0 (wall_reach j0) r1 (wall_reach (inc j0)) q0 (wall_reach (dec i)) q1 (wall_reach i)
							t0 (if (> r0 +double_0) +double_0 (/ r0 (- r0 r1)))
							t1 (if (> q1 +double_0) +double_1 (/ q0 (- q0 q1))))
						(sweep-along kit spine j0 i section kit-attrs :nil t0 t1)
						(push solids (list kit j0 i)))
					((setq i (inc i))))))
		'(1 -1) (slice unders 0 2) (slice unders 2 4))
	;a bridge, its deck the base, fitted to the track, each run of it in
	;this piece a closed solid, swept: the road and its kerbs, a strip of
	;concrete each side out to the deck's edge, there a band of paint and
	;the girder's side down to its depth, less near a bridge's ends,
	;(chunk-ramps), or over a tunnel at a crossing down to the tube's
	;roof, sitting on it, (chunk-seats), and its underside
	(defq wo (+ hw +bed_edge) wi (- wo +wall_thick)
		deck-seg? (lambda (i) (and (> (elem-get bridges (% i n)) +double_0) (> (elem-get bridges (% (inc i) n)) +double_0)))
		deck-section (lambda (i)
			(defq k (% (+ i n) n) ka (% (+ i n -1) n) kb (% (inc i) n) f (elem-get ramps k) seat (elem-get seats k)
				wl (* +kerb_wide (max (elem-get kl ka) (elem-get kl k) (elem-get kl kb)))
				wr (* +kerb_wide (max (elem-get kr ka) (elem-get kr k) (elem-get kr kb)))
				ll (if (> (elem-get kl k) +double_0) (neg +kerb_lift) +double_0)
				lr (if (> (elem-get kr k) +double_0) (neg +kerb_lift) +double_0)
				band (* f +wall_band)
				girder (lambda (d)
					(if (> seat +no_lo)
						(max +deck_least (- (+ (elem-get hs k) (path-lift spine k d)) seat))
						(max +deck_least (* f +deck_deep))))
				gl (girder wo) gr (girder (neg wo)))
			(list (list (neg wo) gr +concrete) (list wo gl +concrete) (list wo band +painted) (list wo +double_0 +concrete)
				(list (+ hw wl) +double_0 +painted) (list (+ hw wl) ll +double_0) (list hw ll +painted) (list hw +double_0 +double_0)
				(list (neg hw) +double_0 +painted) (list (neg hw) lr +double_0) (list (neg (+ hw wr)) lr +painted)
				(list (neg (+ hw wr)) +double_0 +concrete) (list (neg wo) +double_0 +painted) (list (neg wo) band +concrete))))
	(runs deck-seg? deck-section)
	;its edging each side, the barrier's piece laid on the deck's top at its
	;edge, as high as a barrier that runs into it, so the two meet end to end
	(each (lambda (side heights)
			(defq sd (n2d side)
				section (lambda (i)
					(defq k (% (+ i n) n) h (neg (* +wall_high (max (elem-get ramps k) (elem-get heights k))))
						o (* sd wo) in (* sd wi) lo (min o in) hi (max o in))
					(list (list lo +double_0 +painted) (list hi +double_0 +painted) (list hi h +painted) (list lo h +painted))))
			(runs deck-seg? section))
		'(1 -1) barriers)
	;a column a +column_apart samples where it may stand, (chunk-bridges), a
	;square one under the middle from the girder's underside, less deep near
	;a bridge's ends, down +column_sink under the road, each a closed solid
	(each! (lambda ()
			(defq m (% (!) n))
			(when (and (= 0 (% (!) +column_apart)) (deck-seg? (!)) (< (elem-get bridges m) +double_2))
				(defq tx (elem-get txs m) tz (elem-get tzs m) cx (elem-get xs m) cz (elem-get zs m) kit (solid-make)
					top (- (elem-get hs m) (max +deck_least (* (elem-get ramps m) +deck_deep))) foot (- (elem-get hs m) +column_sink))
				(solid-prism kit (map (lambda ((u w)) (list (+ cx (* tx u) (neg (* tz w))) (+ cz (* tz u) (* tx w))))
						(list (list (neg +column_half) (neg +column_half)) (list +column_half (neg +column_half))
							(list +column_half +column_half) (list (neg +column_half) +column_half)))
					foot top (doubles +double_0 +double_0 +concrete))
				(push solids (list kit (!) (!)))))
		'() s0 s1)
	;a tunnel: its tube and its portals' blocks the base, fitted to the
	;track level across, its floor, and round each portal's mouth the
	;barrier's piece bent round the arch, each a closed solid
	(defq tw (+ hw +kerb_wide +tube_side) sw (+ tw +tube_shell) st (+ +tube_crown +tube_cover)
		wide (+ tw +portal_side) top (+ st +land_cover +portal_lip) inside (+ +inside +concrete)
		portals (second (chunk-tunnels c)) profile (tube-profile tw)
		;the track level across, its bank none and its up straight up
		level (path-frames (first spine) (second spine) (third spine) (elem-get spine 3)
			(map (lambda (o) (const (doubles +double_0 +double_1 +double_0))) (first spine)) (fill (doubles) n +double_0)
			hw (elem-get spine 7) (elem-get spine 9))
		;the samples of each portal's block, from its face out of the tunnel to
		;as far in
		blocks (map (lambda ((p way)) (list (min (- p (* way +portal_k)) (+ p (* way +portal_k)))
				(max (- p (* way +portal_k)) (+ p (* way +portal_k))) p way))
			portals)
		in-block? (lambda (i) (some (lambda ((lo hi &ignore)) (and (>= i lo) (< i hi))) blocks))
		in-tunnel? (lambda (i) (and (> (elem-get tunnels (% i n)) +double_0) (> (elem-get tunnels (% (inc i) n)) +double_0)))
		;an upturned U thick round the bore, its outer box the half width and
		;top given, its feet +portal_deep under the road: along its foot to
		;the bore, up round it, along its foot again and round its outside
		arch (lambda (half high)
			(cat (list (list (neg half) +portal_deep +concrete))
				(map! (lambda ((d y &ignore)) (list d (neg y) inside)) (list profile) 0 -2)
				(list (list (first (last profile)) +portal_deep +concrete)
					(list half +portal_deep +concrete) (list half (neg high) +concrete) (list (neg half) (neg high) +concrete))))
		tube_section (arch sw st) block_section (arch wide top)
		;the floor: the road and its kerbs, a walkway each side out to the
		;tube's walls, its sides and underside down to the walls' feet
		floor-section (lambda (i)
			(defq k (% (+ i n) n) ka (% (+ i n -1) n) kb (% (inc i) n)
				wl (* +kerb_wide (max (elem-get kl ka) (elem-get kl k) (elem-get kl kb)))
				wr (* +kerb_wide (max (elem-get kr ka) (elem-get kr k) (elem-get kr kb)))
				ll (if (> (elem-get kl k) +double_0) (neg +kerb_lift) +double_0)
				lr (if (> (elem-get kr k) +double_0) (neg +kerb_lift) +double_0))
			(list (list (neg tw) +portal_deep +concrete) (list tw +portal_deep +concrete) (list tw +double_0 inside)
				(list (+ hw wl) +double_0 (+ +inside +painted)) (list (+ hw wl) ll +inside) (list hw ll (+ +inside +painted))
				(list hw +double_0 +inside) (list (neg hw) +double_0 (+ +inside +painted)) (list (neg hw) lr +inside)
				(list (neg (+ hw wr)) lr (+ +inside +painted)) (list (neg (+ hw wr)) +double_0 inside)
				(list (neg tw) +double_0 +concrete))))
	(runs (lambda (i) (and (in-tunnel? i) (not (in-block? i)))) (const (lambda (i) tube_section)))
	(runs in-tunnel? floor-section)
	;under the road at a mouth, past the bed, down to the bore's foot
	(runs (lambda (i) (and (in-block? i) (not (in-tunnel? i))))
		(const (lambda (i) (list (list (neg tw) +portal_deep +concrete) (list tw +portal_deep +concrete)
			(list tw +bed_deep +concrete) (list (neg tw) +bed_deep +concrete)))))
	(each (lambda ((lo hi p way))
			;the part of the block in this piece, so a block over the end of one
			;is made a part by each, as any run is, never whole by both
			(when (and (< lo s1) (> hi s0))
				(defq kit (solid-make))
				(sweep-along kit level (max lo s0) (min hi s1) (const (lambda (i) block_section)) kit-attrs)
				(push solids (list kit (max lo s0) (min hi s1))))
			;the band round the mouth on the block's face, out of the tunnel,
			;from under the road up round the arch and down under it again
			(defq f (if (> way 0) lo hi))
			(when (and (>= f s0) (< f s1))
				(defq out (nums-scale (path-way spine f) (n2d (neg way))) left (path-out spine f 1)
					up (const (doubles +double_0 +double_1 +double_0))
					;the bore's edge from foot to foot, its feet under the road, so the
					;band meets the ground whatever the bank
					edge profile
					origins (map (lambda ((d y &ignore)) (first (path-level level f d y))) edge)
					unders (map (lambda ((& & nd ny)) (vector-norm (nums-add (nums-scale left nd) (nums-scale up ny)))) edge)
					ways (map (lambda (o)
							(defq j (!) a (elem-get origins (max 0 (dec j))) b (elem-get origins (min (dec (length origins)) (inc j))))
							(vector-norm (nums-sub b a)))
						origins)
					alongs (doubles) gone +double_0 kit (solid-make))
				(each (lambda (o)
						(if (> (!) 0) (setq gone (+ gone (vector-length (nums-sub o (elem-get origins (dec (!))))))))
						(push alongs gone))
					origins)
				(defq band (path-frames origins (map (lambda (o) out) origins) unders ways
						(map (# (nums-scale %0 +double_-1)) unders) (fill (doubles) (length origins) +double_0)
						+double_0 alongs))
				(sweep-along kit band 0 (dec (length origins))
					(const (lambda (i) (list (list +double_0 +double_0 +painted) (list +wall_thick +double_0 +painted)
						(list +wall_thick (neg +portal_band) +painted) (list +double_0 (neg +portal_band) +painted))))
					kit-attrs)
				(push solids (list kit f f))))
		blocks)
	;a stand each side where there is one, (chunk-stands), past the barrier,
	;its seats' steps rising away from the road, the crowd on them, a rail
	;at the back, solid; at an aisle steps half as deep and high in black
	;rubber, each run of seats or of aisle a closed solid, the caps of a
	;run of seats against an aisle its cheeks; and at each end a wall, its
	;top sloping from the front up to the back, +wall_thick past the end
	(defq stands (chunk-stands c) deep (* +stand_tread (n2d +stand_steps)) top (* +stand_rise (n2d +stand_steps))
		;each side's front at sample i, past the barrier, (chunk-barrier-reach)
		front (lambda (i gs rs)
			(defq k (% (+ i n) n))
			(+ we (max (elem-get gs k) (elem-get rs k)) +stand_gap))
		;the steps to the left, front at b: under, back, the rail, then each
		;step's tread and riser down to the front, a riser across how far up
		;it, a tread how far back, (seated) of road_lit.shader
		steps-section (lambda (b steps tread rise seat riser0)
			(defq out (list (list b +bed_deep +concrete) (list (+ b deep) +bed_deep +concrete)
					(list (+ b deep) (neg (+ top +stand_rail)) +concrete)
					(list (- (+ b deep) +wall_thick) (neg (+ top +stand_rail)) +concrete)) t steps)
			(while (> t 0)
				(setq t (dec t))
				(defq back (if (= t (dec steps)) (- deep +wall_thick) (* tread (n2d (inc t))))
					hi (neg (* rise (n2d (inc t)))) lo (if (= t 0) +bed_deep (neg (* rise (n2d t)))))
				(push out (list (+ b back) hi seat (- back (* tread (n2d t))) +double_0)
					(list (+ b (* tread (n2d t))) hi (if (= t 0) riser0 seat) rise (- rise (- lo hi)))))
			out)
		;a stand's end, its front a step and the rail high, its back the top
		;and the rail high
		end-section (lambda (b)
			(list (list b +bed_deep +concrete) (list (+ b deep) +bed_deep +concrete)
				(list (+ b deep) (neg (+ top +stand_rail)) +concrete) (list b (neg (+ +stand_rise +stand_rail)) +concrete)))
		;a section to the left made the right's: across mirrored, and round
		;the other way, each edge its kind and across, from and to swapped
		mirror (lambda (pts)
			(defq m (length pts) out (list))
			(each! (lambda (p)
					(defq e (elem-get pts (% (+ (- m 2 (!)) m m) m)))
					(push out (if (> (length e) 3)
						(list (neg (first p)) (second p) (third e) (elem-get e 4) (elem-get e 3))
						(list (neg (first p)) (second p) (third e)))))
				(list (reverse pts)))
			out)
		sided (lambda (side pts) (if (> side 0) pts (mirror pts)))
		stand_t (/ +wall_thick step))
	(each (lambda (side flags gs rs)
			(defq on? (lambda (i) (> (elem-get flags (% (+ i n) n)) +double_0))
				aisle? (lambda (i) (> (elem-get flags (% (+ i n) n)) +double_1))
				seats (lambda (i) (sided side (steps-section (front i gs rs) +stand_steps +stand_tread +stand_rise +crowd +concrete)))
				aisle (lambda (i) (sided side (steps-section (front i gs rs) (* 2 +stand_steps)
					(* +stand_tread +double_1/2) (* +stand_rise +double_1/2) +rubber +rubber)))
				ends (lambda (i) (sided side (end-section (front i gs rs)))))
			(runs (lambda (i) (and (on? i) (on? (inc i)) (not (aisle? i)))) seats)
			(runs (lambda (i) (and (on? i) (on? (inc i)) (aisle? i))) aisle)
			(each! (lambda ()
					(defq i (!) kit (solid-make))
					(cond
						((and (on? (inc i)) (not (on? i)))
							(sweep-along kit spine i (inc i) ends kit-attrs :nil (- +double_1 stand_t))
							(push solids (list kit i (inc i))))
						((and (on? i) (not (on? (inc i))))
							(sweep-along kit spine i (inc i) ends kit-attrs :nil +double_0 stand_t)
							(push solids (list kit i (inc i))))))
				'() s0 s1))
		'(1 -1) stands (list gl gr) (list rl rr))
	solids)

(defun chunk-road (c piece)
	; (chunk-road c piece) -> (box verts)
	;a piece of the road, all of its furniture, each a closed solid made
	;of the track alone, (chunk-swept), the land made to fit it: their
	;vertices one after another, and the box round them all
	(defq out (doubles) box_lo (doubles +no_hi +no_hi +no_hi) box_hi (doubles +no_lo +no_lo +no_lo))
	(each (lambda ((kit &ignore))
			(bind '(kit_lo kit_hi) (solid-box kit))
			(setq out (cat out (solid-verts kit)) box_lo (nums-min box_lo kit_lo) box_hi (nums-max box_hi kit_hi)))
		(chunk-swept c piece))
	(list (cat box_lo box_hi) out))

;module
(export-symbols '(+stand_aisle_apart tube-top land-at chunk-land chunk-road chunk-swept chunk-tunnels chunk-bridges chunk-cross-reach chunk-barriers chunk-traps chunk-stands))
(env-pop)
