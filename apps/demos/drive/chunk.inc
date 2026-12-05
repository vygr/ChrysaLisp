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
(import "lib/mesh/land.inc")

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
;how far the land's mesh may leave its heights to be made of fewer
;triangles, (mesh-reduce), well within +under, so never up through the road
(defq +land_flat (n2d 0.05)
	;how far a road's slopes reach from it, how much bigger each way a
	;chunk's grid is made, and the cell a place's height alone is found on,
	;(land-grid), (land-at)
	+clay_reach (n2d 32) +clay_cell (n2d 4)
	;and for a place alone, its slopes worked out exactly, the spread only
	;near it to correct, so nothing to agree with past a cell or two
	+at_reach (n2d 8))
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
	;how far in front and behind a portal's face the land's heights there
	;are taken; the land is cut along it across its block, (chunk-mouth)
	+wing_step +double_1 +wing_far (n2d 80) +wing_least (n2d 0.1) +wing_hair (n2d 0.01)
	;how far a face may be moved along its way so its cut is as clear of the
	;grid's places as it can be, (chunk-faces): from +face_shift_least, so
	;many steps of +face_shift_step, and how near a place may be to count
	+face_reach_shift (n2d 0.2) +face_shift_least (n2d -0.03) +face_shift_step (n2d 0.005)
	+face_shift_steps 37 +face_clear (n2d 0.02) +face_mouth_far (n2d 16)
	+face_eps (n2d 0.05)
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
	+no_lo +land_no_lo +no_hi +land_no_hi)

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

(defun chunk-underpasses (c)
	; (chunk-underpasses c) -> (left right left_in right_in left_back right_back)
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
		(defq ramps (chunk-ramps c) seats (chunk-seats c))
		(defq n (length hs) hw (* (. c :find :width) +double_1/2) we (+ hw +bed_edge)
			wc (+ we (* +under_thick +double_1/2)) wb (+ we +under_thick) wo (+ we +wall_thick)
			left (fill (doubles) n +double_0) right (fill (doubles) n +double_0)
			left_in (fill (doubles) n +no_lo) right_in (fill (doubles) n +no_lo)
			left_back (fill (doubles) n +double_0) right_back (fill (doubles) n +double_0) step (. c :find :step))
		(each (lambda ((i j) kind)
				(when (eql kind :bridge)
					(bind '(over under) (if (>= (elem-get hs i) (elem-get hs j)) (list i j) (list j i)))
					(defq span (+ (chunk-cross-reach c i j wo) +cross_past))
					(each! (lambda ()
							(defq k (% (+ (!) n n) n))
							(each (lambda (side heights ins backs)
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
											;how far across and along from it, and the line across the
											;deck's underside there: along the road over's grade, and
											;straight from its girder's foot one side to the other's,
											;each lifted by the bank at the road's edge, as the deck's
											;section has it
											(defq off (- (* (- pz (elem-get zs best)) (elem-get txs best)) (* (- px (elem-get xs best)) (elem-get tzs best)))
												along (+ (* (- px (elem-get xs best)) (elem-get txs best)) (* (- pz (elem-get zs best)) (elem-get tzs best)))
												level (+ (elem-get hs best)
													(* along (/ (- (elem-get hs (% (inc best) n)) (elem-get hs (% (+ best n -1) n))) (* +double_2 step)))
													(* (elem-get banks best) hw (max +double_-1 (min +double_1 (/ off we))))))
											(list (- we (abs off))
												(- level
													;the girder as deep as the deck has it there, less
													;near a bridge's ends, (chunk-ramps), or down to the
													;roof it sits on, (chunk-seats)
													(if (> (elem-get seats best) +no_lo)
														(max +deck_least (- level (elem-get seats best)))
														(max +deck_least (* (+ (elem-get ramps best)
																(* along (/ (- (elem-get ramps (% (inc best) n)) (elem-get ramps (% (+ best n -1) n))) (* +double_2 step))))
															+deck_deep)))))))
									;its top as high as the deck's underside over its face and
									;over its back, so it slopes across with the deck, and how
									;far in the less of the two
									(bind '(in_face top_face) (line we))
									(bind '(in_back top_back) (line wb))
									(defq in (min in_face in_back) base (+ (elem-get hs k) (* (elem-get banks k) side hw)))
									(when (> in (elem-get ins k))
										(elem-set ins k in)
										(elem-set heights k (max +double_0 (- top_face base)))
										(elem-set backs k (max +double_0 (- top_back base)))))
								(list +double_1 +double_-1) (list left right) (list left_in right_in) (list left_back right_back)))
						'() (- under span) (+ under span 1))))
			(. c :find :crosses) (. c :find :cross_kinds))
		(. c :insert :underpasses (setq out (list left right left_in right_in left_back right_back))))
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

(defun face-shift (fx fz wx wz)
	; (face-shift fx fz wx wz) -> metres
	;how far along its way a face is moved so its cut is clear of the
	;grid's places, (chunk-faces)
	(defq reach (n2d (n2i (/ +wing_far +clay_cell))) lo_x (- fx +wing_far) lo_z (- fz +wing_far)
		i0 (n2i (floor (/ lo_x +clay_cell))) j0 (n2i (floor (/ lo_z +clay_cell))) w (* 2 (inc (n2i reach)))
		near (list))
	;the places within a few cm of any of the cuts, their way past the face
	(times w (defq i (+ i0 (!)) x (* (n2d i) +clay_cell))
		(times w (defq z (* (n2d (+ j0 (!))) +clay_cell) dx (- x fx) dz (- z fz)
				along (+ (* dx wx) (* dz wz)) across (abs (- (* dz wx) (* dx wz))))
			(and (< across +wing_far) (< (abs (- along +face_eps)) +face_reach_shift) (push near (list along across)))))
	;the least shift that leaves them +face_clear clear; else, a face whose
	;places are too many, one square across the grid, the one that leaves
	;those of its mouth, within +face_mouth_far, clear, of those the one of
	;the most clearance
	(defq best +double_0 best_m +double_-1 best_a +double_-1)
	(times +face_shift_steps
		(defq k (+ +face_shift_least (* (n2d (!)) +face_shift_step)) gap +face_reach_shift gap_m +face_reach_shift)
		(each (lambda ((along across))
				(defq d (abs (- along (+ +face_eps k))))
				(setq gap (min gap d))
				(if (< across +face_mouth_far) (setq gap_m (min gap_m d))))
			near)
		(setq gap (min gap +face_clear) gap_m (min gap_m +face_clear))
		(when (or (> gap_m best_m) (and (= gap_m best_m) (or (> gap best_a) (and (= gap best_a) (< (abs k) (abs best))))))
			(setq best k best_m gap_m best_a gap)))
	best)

(defun chunk-faces (c)
	; (chunk-faces c) -> ((x z wx wz) ...)
	;each portal block's face, kept in the circuit: its middle and the way
	;into the tunnel, square to the road at the face as the block is, the
	;land cut along it, (chunk-land), +face_eps behind it; the face moved
	;along its way a few centimetres, (face-shift), so its cut is as clear
	;of the places of the grid of the finest land as it can be out to
	;+wing_far across it, no point of the cut a hair from one, a coarser
	;level's places some of those
	(unless (defq out (. c :find :faces))
		(bind '(xs zs txs tzs) (map (# (. c :find %0)) '(:xs :zs :txs :tzs)))
		(defq n (length xs) out (map (lambda ((p way))
				(defq f (% (+ (- p (* way +portal_k)) n n) n))
				(defq fx (elem-get xs f) fz (elem-get zs f) wx (* (n2d way) (elem-get txs f)) wz (* (n2d way) (elem-get tzs f))
					shift (face-shift fx fz wx wz))
				(list (+ fx (* wx shift)) (+ fz (* wz shift)) wx wz))
			(second (chunk-tunnels c))))
		(. c :insert :faces out))
	out)

(defun wing-span (wing across hide)
	; (wing-span wing across hide) -> lat
	;how far out from the face's middle a portal's block and its wing reach
	;on the side across is, the block's side if no wing, (chunk-wings)
	(defq tops (elem-get wing (if (> across +double_0) 0 1)))
	(if (nempty? tops) (first (last tops)) hide))

(defun wing-top (tops lat)
	; (wing-top tops lat) -> height
	;a wing's top lat across from the face's middle, between its two tops
	;either side, (chunk-wings)
	(defq k (some (lambda ((l &ignore)) (if (> l lat) (!))) tops))
	(cond ((not k) (second (last tops))) ((= k 0) (second (first tops)))
		((bind '(l0 t0) (elem-get tops (dec k)))
			(bind '(l1 t1) (elem-get tops k))
			(+ t0 (* (- t1 t0) (/ (- lat l0) (- l1 l0)))))))

(defun chunk-mouth (c)
	; (chunk-mouth c) -> double
	;how far out from the road's middle a tunnel's mouth reaches along its
	;portal's face, the block's side
	(+ (* (. c :find :width) +double_1/2) +kerb_wide +tube_side +portal_side))

(defun chunk-wings (c)
	; (chunk-wings c) -> (((lat top) ...) ((lat top) ...)) ...)
	;each portal's wing walls, kept in the circuit, as chunk-faces has the
	;faces: for each, its two sides, to the left of the way into the tunnel
	;and to the right, each its top at the block's side, the block's top,
	;and at its end, its top one straight line between: its end found every
	;+wing_step out along the face from the block's side, the hill behind,
	;the natural ground
	;there or the tunnel's earth falling from over its roof at
	;+fill_slope, as (chunk-carve) has it, the higher, no higher than the
	;block's top; out to where the hill comes
	;down to the cutting in front, its road's edge and berm then its slope
	;up, the last where the two meet, none if the hill is not over the
	;cutting at the block's side, nor past +wing_far
	(unless (defq out (. c :find :wings))
		(bind '(xs zs txs tzs hs) (map (# (. c :find %0)) '(:xs :zs :txs :tzs :hs)))
		(bind '(gl gr) (chunk-side-runs c :gravel_sides (chunk-traps c)))
		(bind '(rl rr) (chunk-barrier-reach c))
		(bind '(sl sr) (chunk-stands-held c))
		(defq n (length xs) hw (* (. c :find :width) +double_1/2) we (+ hw +bed_edge) hide (chunk-mouth c)
			stand (+ +stand_gap (* +stand_tread (n2d +stand_steps)))
			tube (max we (+ hw +kerb_wide +tube_side +tube_shell)) land (. c :find :land) lift (chunk-lift c))
		(setq out (map (lambda ((p way))
				(defq f (% (+ (- p (* way +portal_k)) n n) n) h (elem-get hs f) wx (* (n2d way) (elem-get txs f)) wz (* (n2d way) (elem-get tzs f))
					over (+ h +tube_crown +tube_cover +land_cover) block_top (+ over +portal_lip))
				(map (lambda (s)
						;the road's edge this side, its gravel and stand too, as
						;(chunk-carve) has it: the left of the way in is the road's
						;left going in, its right coming out
						(defq left (= s way) e (+ we (if left (max (elem-get gl f) (elem-get rl f)) (max (elem-get gr f) (elem-get rr f)))
								(if (> (elem-get (if left sl sr) f) +double_0) stand +double_0))
							lat hide tops (list) going :t over_was +double_0)
						(while (and going (<= lat +wing_far))
							(defq x (+ (elem-get xs f) (* (n2d s) (neg wz) lat)) z (+ (elem-get zs f) (* (n2d s) wx lat))
								hill (min block_top (max (+ lift (circuit-ground x z land)) (- over (* (max +double_0 (- lat tube +berm)) +fill_slope))))
								cut (+ h (* (max +double_0 (- lat e +berm)) +cut_slope)))
							(cond
								((> hill (+ cut +wing_least)) (push tops (list lat hill)) (setq lat (+ lat +wing_step) over_was (- hill cut)))
								(:t
									;its end where the hill meets the cutting, between the last
									;step and this, never over the wall before it, none a hair
									;from the last
									(when (nempty? tops)
										(bind '(l0 t0) (last tops))
										(defq k (/ over_was (- over_was (- hill cut))) l1 (+ l0 (* k +wing_step)))
										(if (> (- l1 l0) +wing_hair) (push tops (list l1 (+ t0 (* k (- hill t0)))))))
									(setq going :nil))))
						;its top one straight line, from the block's top at its side
						;down to that end
						(if (> (length tops) 1) (list (list hide block_top) (last tops)) (list)))
					'(1 -1)))
			(second (chunk-tunnels c))))
		(. c :insert :wings out))
	out)

(defun chunk-carve (c x0 z0 cell v los his hlo hhi verges roofs ceils floors)
	; (chunk-carve c x0 z0 cell v los his hlo hhi verges roofs ceils floors)
	;the bounds of the heights of a grid of v by v places, the first at x0
	;z0, cell apart, that the track wants: each sample of the road that may
	;reach it, and of its slab across the road, the places in it. All of it
	;of a place alone, never of the grid's cell, so every level of land is
	;the same land, and one brought to the level up meets it. Under the
	;track, its gravel and its stands just inside them; a berm level with them; then a cutting's slope or a bank's.
	;Each sample that reaches a place gives the road's two bounds there,
	;the one rule everywhere, so no line between two rules steps the land:
	;a ceiling, its level, along its grade to beside the place, rising at
	;+cut_slope past its berm; and a floor, the same falling at
	;+fill_slope, none under a bridge's span, where the ceiling is kept
	;+bridge_room under its girder. All soft, los his, the highest floor and
	;the lowest ceiling, the ceiling winning; so where two roads meet the
	;land goes from the one to the other with no step, and where they have
	;no room for it is held to the lower, the place a structure must take.
	;Over a tunnel its earth, kept over its roof, the roof's height marked
	;in roofs for a skirt to stop at, hard bounds, hlo hhi; behind a wall
	;by a road under a crossing, nothing of that road, the road over's bank
	;held by the wall; a bridge sitting on a tunnel's roof keeps no room,
	;the land held just under its road, the tunnel's earth under that
	(bind '(xs zs txs tzs ks hs banks) (map (# (. c :find %0)) '(:xs :zs :txs :tzs :ks :hs :banks)))
	(bind '(gl gr) (chunk-side-runs c :gravel_sides (chunk-traps c)))
	(bind '(rl rr) (chunk-barrier-reach c))
	(bind '(sl sr) (chunk-stands-held c))
	;where a wall by a road under a crossing stands each side, how far in
	;under the deck of the road over it is, more than 0 where it stands
	(defq unders (chunk-underpasses c) ul (third unders) ur (elem-get unders 3))
	(defq n (length xs) step (. c :find :step) hw (* (. c :find :width) +double_1/2) we (+ hw +bed_edge)
		stand (+ +stand_gap (* +stand_tread (n2d +stand_steps)))
		ramps (chunk-ramps c) seats (chunk-seats c)
		tunnels (first (chunk-tunnels c)) portals (second (chunk-tunnels c))
		tube (max we (+ hw +kerb_wide +tube_side +tube_shell))
		hide (+ hw +kerb_wide +tube_side +portal_side)
		;how deep a portal's block is, from its face into the tunnel
		deep (* (n2d (* 2 +portal_k)) step)
		grounds (chunk-grounds c) lift (chunk-lift c) wings (chunk-wings c) faces (chunk-faces c)
		;how far behind the cut the land is held to a wing's top: a cell, so
		;a place of the grid is, and the wall's thickness
		wing_hold (+ cell +wall_thick)
		;how much something changes a metre along the road, of its value a
		;sample either side
		along (lambda (behind ahead) (/ (- ahead behind) (* +double_2 step)))
		;how far out the track is each side, its gravel and stand too
		edges (lambda (i)
			(list (+ we (max (elem-get gl i) (elem-get rl i)) (if (> (elem-get sl i) +double_0) stand +double_0))
				(+ we (max (elem-get gr i) (elem-get rr i)) (if (> (elem-get sr i) +double_0) stand +double_0)))))
	(land-slabs x0 z0 cell v xs zs txs tzs ks step +slab_spread +bend_inside
		;far enough out for the cutting or bank to meet the land, of how far
		;the ground here is over or under the road
		(lambda (i)
			(bind '(el er) (edges i))
			(+ (max el er tube) +berm
				(max +slope_reach (+ +slope_more (/ (abs (- (+ (elem-get grounds i) lift) (elem-get hs i))) +fill_slope)))))
		;the sample: its height and bank, a bridge's ends sitting on the bank,
		;its middle over a valley, but one sitting on a tunnel over that
		;tunnel's earth; and the portal nearest it, if near, its block's face
		;and the way into the tunnel: behind the face the tunnel's earth, its
		;samples and those of the cutting through the block keeping it there;
		;in front the cutting's, none of it behind. The nearest only, as past
		;the far end of a short tunnel is behind its other portal too. The
		;land is cut along the face, (chunk-faces), so it steps there
		(lambda (i)
			(defq near +portal_guard guard :nil block :nil wi 0)
			(each (lambda ((p way) face)
					(when (< (defq apart (curve-apart i p n)) near)
						(setq near apart block (<= apart +portal_k) wi (!) guard (cat face (list wi)))))
				portals faces)
			(defq h (elem-get hs i))
			(cat (list h (elem-get banks i) (>= (elem-get ramps i) +double_1) (> (elem-get seats i) +no_lo)
				(> (elem-get tunnels i) +double_0) (+ h +tube_crown +tube_cover +land_cover) guard block
				;how its level and bank change along it a metre, so beside a
				;place each is the road's there, and where one sample's slab
				;meets the next the bounds they give are the same
				(along (elem-get hs (% (+ i n -1) n)) (elem-get hs (% (inc i) n)))
				(along (elem-get banks (% (+ i n -1) n)) (elem-get banks (% (inc i) n))))
				;its edges and those of the samples either side, the edge a line
				;from each to the next
				(edges i) (edges (% (+ i n -1) n)) (edges (% (inc i) n))))
		;a place in the sample's slab, (land-slabs): how far past the portal's
		;face into its tunnel, if near one and within its block's width, the
		;face hiding the land's step there; past its sides none, the land the
		;same each side of the face's line, so it slopes on there, no step;
		;not the cutting's behind a portal's face, nor behind a wall by a
		;road under a crossing: how far in under the deck the wall is at this
		;place along the road, between this sample and the next its way, as
		;the wall ends between them, under the deck's side, and land past its
		;end is the road's. The berm stays behind a wall too, the land rising
		;past it only, so no triangle of it leans out in front of the wall's
		;face
		(lambda ((h bank bridge seated tunnel over guard block grade tilt el er el_back er_back el_on er_on) i q a d ad dx dz)
			;the edge on the place's side, a line from this sample's edge to
			;the next one's the place's way along: how far out it is beside
			;the place, and how far past it the place is, to the nearest
			;point of it, so round a corner of the edge, where a trap's
			;gravel ends, the bounds go round it with no step
			(defq left (> d +double_0) e0 (if left el er) way (if (< a +double_0) (neg step) step)
				rise (- (if (< a +double_0) (if left el_back er_back) (if left el_on er_on)) e0)
				t (max +double_0 (min +double_1 (/ (+ (* a way) (* (- ad e0) rise)) (+ (* way way) (* rise rise)))))
				e (+ e0 (* (max +double_0 (min +double_1 (/ a way))) rise))
				beyond (if (<= ad e) +double_0
					(sqrt (+ (* (- a (* t way)) (- a (* t way))) (* (- ad e0 (* t rise)) (- ad e0 (* t rise))))))
				bank (+ bank (* a tilt)) along +double_0 across +double_0 lat +double_0 ia (% (+ i n -1) n) ib (% (inc i) n))
			(when guard
				(bind '(gx gz gtx gtz gwi) guard)
				(defq px (- (+ (elem-get xs i) dx) gx) pz (- (+ (elem-get zs i) dz) gz))
				;how far past the land's cut along the face, +face_eps behind it,
				;(land-mesh), so a place between the two is the cutting's as the
				;mesh has it; and across it, to the left of the way in more than 0
				(setq along (- (+ (* px gtx) (* pz gtz)) +face_eps) across (- (* pz gtx) (* px gtz)) lat (abs across)))
			;behind the face's line the tunnel's, in front the cutting's, past
			;the block's sides too, the step there its wings', (chunk-wings)
			(defq inward along)
			(when (and (or tunnel block (<= inward +double_0))
					(not (and (> ad (+ e +berm))
						(defq walls (if left ul ur) wall_in (elem-get walls i))
						(> (+ wall_in (* (/ (abs a) step) (- (elem-get walls (if (> a +double_0) ib ia)) wall_in)))
							+double_0))))
				;a deck sitting on a tunnel's roof keeps no room under its girder,
				;the land just under its road as on the ground, the tunnel's
				;earth under that
				(defq hr (+ h (* bank (max (neg hw) (min hw d))))
					to (- hr (if (and bridge (not seated)) (+ +deck_deep +bridge_room) +under)))
				(cond
					;over a tunnel its earth, kept over its roof, not cut, and
					;banked down from it each side as the road's fill is, spread
					((and (or tunnel block) (>= inward +double_0))
						;behind a portal's face the land meets its block's top:
						;held to the earth over the block, a seed of the ceiling,
						;the land cut back from it past, spread, so no step of a
						;hill higher than the block stands open over the face
						(when (and guard (>= along +double_0))
							(defq past (max (- along deep) (- lat hide)))
							(if (<= past +double_0) (elem-set hhi q (min (elem-get hhi q) over)))
							(elem-set ceils q (min (elem-get ceils q) (+ over (* (max +double_0 past) +cut_slope)))))
						;past the block's side, behind its wing, the land cut back from
						;the wing's top at +cut_slope, as from the block's, so no bank
						;stands over it; just behind it held to it, (chunk-wings), so
						;the hill meets the wall
						(when (and guard (> lat hide) (>= along +double_0))
							(defq tops (elem-get (elem-get wings gwi) (if (> across +double_0) 0 1)))
							(and (nempty? tops) (<= lat (first (last tops)))
								(elem-set ceils q (min (elem-get ceils q) (+ (wing-top tops lat) (* along +cut_slope))))))
						(when (and guard (> lat hide) (>= along +double_0) (< along wing_hold))
							(defq tops (elem-get (elem-get wings gwi) (if (> across +double_0) 0 1)))
							(when (and (nempty? tops) (<= lat (first (last tops))))
								(defq top (wing-top tops lat))
								(elem-set hhi q (min (elem-get hhi q) top)) (elem-set hlo q (max (elem-get hlo q) top))
								(elem-set ceils q (min (elem-get ceils q) top)) (elem-set floors q (max (elem-get floors q) top))))
						;past the block and its wings, behind the face's line, the
						;bank cut back from the cutting in front: its ceiling the
						;cutting's there, rising at +cut_slope the further behind,
						;so the bank's end is a slope from the cutting, no step
						(and guard (>= along +double_0) (> lat (wing-span (elem-get wings gwi) across hide))
							(elem-set ceils q (min (elem-get ceils q)
								(+ (- (+ h (* bank (max (neg hw) (min hw d)))) +under) (* a grade)
									(* (+ (max +double_0 (- beyond +berm)) along) +cut_slope)))))
						;its bank a seed of the floor too, falling from it
						(when (<= ad (+ tube +berm))
							(elem-set hlo q (max (elem-get hlo q) over))
							(elem-set roofs q (max (elem-get roofs q) (+ h +tube_crown))))
						(elem-set floors q (max (elem-get floors q) (- over (* (max +double_0 (- ad tube +berm)) +fill_slope)))))
					;the road's ceiling and floor, level with it under the track
					;and its berm, its slopes past, from the edge's line, seeds
					;the spread carries on with no step where two meet,
					;(land-spread); under a bridge's span its ceiling only
					(:t (if (<= ad e) (elem-set verges q +double_1))
						(defq off (max +double_0 (- beyond +berm)) level (+ to (* a grade)))
						(elem-set ceils q (min (elem-get ceils q) (+ level (* off +cut_slope))))
						(unless bridge (elem-set floors q (max (elem-get floors q) (- level (* off +fill_slope)))))))))))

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

(defun land-grid (c gx gz cell v &optional reach stages)
	; (land-grid c gx gz cell v [reach stages]) -> (hs los his gravels verges roofs)
	;the heights of a grid of v by v places, the first at gx gz, cell
	;apart: the ground's, moved up as high as the track, (chunk-lift), and
	;fitted to it, (chunk-carve); gravels all 0, the traps' gravel the
	;track's own now. Made reach, +clay_reach, bigger each way and cut back,
	;so the slopes of a road just past it are the same in it as in the
	;chunk next to it, (land-spread). stages, a list, has pushed on it each
	;step's grids as they are made, cut back: the ground, the carve's
	;ceilings, floors and hard bounds low and high, the spread's ceilings
	;and floors, and the fit, for a picture of how the land is made
	(defq m (n2i (ceil (/ (ifn reach +clay_reach) cell))) w v v (+ v m m)
		gx (- gx (* (n2d m) cell)) gz (- gz (* (n2d m) cell))
		vv (* v v) land (. c :find :land) hs (doubles) lift (chunk-lift c)
		ceils (fill (doubles) vv +land_no_hi) floors (fill (doubles) vv +land_no_lo)
		los (fill (doubles) vv +no_lo) his (fill (doubles) vv +no_hi) roofs (fill (doubles) vv +no_lo)
		hlo (fill (doubles) vv +no_lo) hhi (fill (doubles) vv +no_hi)
		gravels (fill (doubles) vv +double_0) verges (fill (doubles) vv +double_0))
	(times v (defq z (+ gz (* (n2d (!)) cell)))
		(times v (push hs (+ lift (circuit-ground (+ gx (* (n2d (!)) cell)) z land))))
		(task-slice))
	(if stages (push stages (land-crop hs v m w)))
	(chunk-carve c gx gz cell v los his hlo hhi verges roofs ceils floors)
	(if stages (push stages (land-crop ceils v m w) (land-crop floors v m w) (land-crop hlo v m w) (land-crop hhi v m w)))
	;the roads' slopes, from every place of them and their berms, a
	;cutting's ceiling and a bank's floor, (land-spread)
	(land-spread ceils v cell +cut_slope :nil)
	(land-spread floors v cell +fill_slope :t)
	(if stages (push stages (land-crop ceils v m w) (land-crop floors v m w)))
	(each! (lambda (c_h f_h l_h s_h)
			(elem-set his (!) (min s_h c_h))
			(elem-set los (!) (max l_h f_h)))
		(list ceils floors los his))
	;fitted to them, (land-fit), a cutting's top eased onto, not over a
	;tunnel's roof; los his then all of them, for the trees to keep off
	(land-fit hs los his hlo hhi roofs +crease_soft +crease_share)
	(if stages (push stages (land-crop hs v m w)))
	(map (lambda (a) (land-crop a v m w)) (list hs los his gravels verges roofs)))

(defun land-at (c x z)
	; (land-at c x z) -> height
	;the land's height at a place, as a grid of it alone has it, +at_reach
	;bigger each way
	(elem-get (first (land-grid c x z +clay_cell 1 +at_reach)) 0))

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
	(defq fine (land-normals hs v cell) up (< level (dec +chunk_levels)) half (/ cells 2)
		coarse (if up (land-normals (first (land-grid c (- x0 (* +double_2 cell)) (- z0 (* +double_2 cell))
			(* +double_2 cell) (+ half 3))) (+ half 3) (* +double_2 cell))))
	;the mesh, (land-mesh): each vertex its gravel and verge, its skirt not
	;under a tunnel's roof, nor hung into its tube; a cell a portal block's
	;face crosses cut along the face, just inside the block, its front the
	;cutting's land and its back the tunnel's earth, the step a wall of the
	;land the block hides, open across the block's width, the tunnel's mouth,
	;the heights where the cut crosses each its cell's corner's on its side
	(defq faces (map (lambda (f w) (cat f (list (reduce (lambda (m tops) (if (nempty? tops) (max m (first (last tops))) m)) w (chunk-mouth c)) w)))
			(chunk-faces c) (chunk-wings c)))
	(bind '(out lo hi) (land-mesh fine hs coarse x0 z0 cell cells (list gravels verges) roofs faces
		(reduce (lambda (m f) (max m (elem-get f 4))) faces (chunk-mouth c)) (chunk-mouth c) +face_eps (defq skirt (* cell +skirt_cells)) +land_flat))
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
		;each run of segments in this piece the test holds for, swept along
		;the road, banked, or the path given
		runs (lambda (seg? section &optional along)
			(defq i s0)
			(while (< i s1)
				(cond
					((seg? i)
						(defq j0 i kit (solid-make))
						(while (and (< i s1) (seg? i)) (setq i (inc i)))
						(sweep-along kit (ifn along spine) j0 i section kit-attrs)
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
	(each (lambda (side heights ins backs)
			(defq wall_reach (lambda (i) (elem-get ins (% (+ i n) n)))
				seg? (lambda (i) (or (> (wall_reach i) +double_0) (> (wall_reach (inc i)) +double_0)))
				section (lambda (i)
					(defq u (neg (elem-get heights (% (+ i n) n))) ub (neg (elem-get backs (% (+ i n) n))))
					(if (> side 0)
						(list (list we +double_0 +concrete) (list wb +bed_deep +concrete) (list wb ub +concrete) (list we u +concrete))
						(list (list (neg we) +double_0 +concrete) (list (neg we) u +concrete) (list (neg wb) ub +concrete)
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
		'(1 -1) (slice unders 0 2) (slice unders 2 4) (slice unders 4 6))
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
		portals (second (chunk-tunnels c)) profile (tube-profile tw) wings (chunk-wings c)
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
	;the tube level across, as its blocks are, so where they meet their bores
	;are the one
	(runs (lambda (i) (and (in-tunnel? i) (not (in-block? i)))) (const (lambda (i) tube_section)) level)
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
				(push solids (list kit f f))
				;a wing each side, (chunk-wings), in the block's face from its
				;side out, its back the face's plane into the tunnel, its top
				;the hill's, its foot +portal_deep under the road
				(defq h (elem-get hs f) fx (elem-get xs f) fz (elem-get zs f)
					wx (* (n2d way) (elem-get txs f)) wz (* (n2d way) (elem-get tzs f)))
				(each (lambda (tops side)
						(when (> (length tops) 1)
							(defq lx (* (n2d side) (neg wz)) lz (* (n2d side) wx) kit (solid-make)
								wing (path-frames
									(map (lambda ((lat &ignore)) (doubles (+ fx (* lx lat)) h (+ fz (* lz lat)))) tops)
									(map (lambda (&ignore) (doubles wx +double_0 wz)) tops)
									(map (lambda (&ignore) (const (doubles +double_0 +double_-1 +double_0))) tops)
									(map (lambda (&ignore) (doubles lx +double_0 lz)) tops)
									(map (lambda (&ignore) (const (doubles +double_0 +double_1 +double_0))) tops)
									(fill (doubles) (length tops) +double_0) +double_0
									(apply (const doubles) (map (lambda ((lat &ignore)) (- lat (first (first tops)))) tops))))
							(sweep-along kit wing 0 (dec (length tops))
								(lambda (i) (defq up (- (second (elem-get tops i)) h))
									(list (list +double_0 +portal_deep +concrete) (list +wall_thick +portal_deep +concrete)
										(list +wall_thick (neg up) +concrete) (list +double_0 (neg up) +concrete)))
								kit-attrs)
							(push solids (list kit f f))))
					(elem-get wings (!)) '(1 -1))))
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
(export-symbols '(+stand_aisle_apart +face_eps tube-top land-grid land-at chunk-land chunk-faces chunk-wings chunk-mouth chunk-road chunk-swept chunk-tunnels chunk-bridges chunk-cross-reach chunk-barriers chunk-traps chunk-stands))
(env-pop)
