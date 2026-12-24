;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water's chunks of the reef, and the job a child of its farm does to make
; one. A chunk is a cube of the world 17 across, named by its three whole
; numbers. Its field is worked out by a kernel, grid.shader, at so many
; places each way and two more all round, which of the corners of each of
; its cubes are in the rock by another, cases.shader, and only the cubes
; the surface goes through are marched, by the tables of surface.inc. A
; vertex is where the surface cuts an edge of a cube, its normal the slope
; of the field there, of the grid, so the chunks either side of a face
; meet with no seam: all of it is of the place, field.shader. A chunk is
; marched a cube past each face, over its neighbours': where they are as
; fine it is the very same triangles, and where one is coarser it covers
; the gap between surfaces marched at two sizes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/consts/numbers.inc")
(import "lib/math/random.inc")
(import "lib/mesh/surface.inc")
(import "lib/gpu/vp.inc")
(import "./stones.inc")
(import "./weeds.inc")

;a chunk for a child to make: the app's number of it, where it is, and
;how many cubes it is each way
(structure +chunk +job_size
	(uint id cubes)
	(int x y z))

;its answer, the stones on its floors, +lying_size numbers each, and then
;the mesh as the shaders want it, a vertex where it is in the chunk, 0 to
;its size each way, its normal, and the light of the sun and of the sky
;there
(structure +chunk_reply +job_reply_size
	(uint id stones)
	(offset data))

;a stone: where it lies, the way that is up for it, how far it is turned
;about that, how big, which kind, stones.inc, the sun's and the sky's
;light there, 0 sandstone or 1 basalt, and how high the floor is
(enums +lying 0
	(enum x y z ux uy uz yaw bulk kind sun sky basalt floor))
;what a child makes a chunk by, (chunk-kernels)
(enums +kernels 0
	(enum grid_prog grid_native grid_gpu case_prog case_native light_prog light_native light_gpu water noise cave cells))

;how big a chunk is
(defq +chunk_side 17
	;how many steps each way the coarse grid of its light is
	+light_steps 8)

;module
(env-push)

;the corners of a cube in the order the tables have them, 0 to 3 round
;its near face, 4 to 7 round its far, and the two corners of each edge
;the reef's cell, field.shader's, how far a place is moved before its
;cell is found at most, the warp's, and how far ahead of it a ray to the
;light is marched
(defq +reef_cell (n2d 68) +reef_back +double_4 +reef_ahead (n2d 31))

(defq +corners ''((0 0 0) (1 0 0) (1 1 0) (0 1 0) (0 0 1) (1 0 1) (1 1 1) (0 1 1))
	+edges ''((0 1) (1 2) (2 3) (3 0) (4 5) (5 6) (6 7) (7 4) (0 4) (1 5) (2 6) (3 7))
	+chunk_d (n2d +chunk_side) +light_d (n2d +light_steps)
	;the stones: how many places each way of a chunk one may lie, how far
	;the floor is looked for a step, how far apart the places are round
	;the world, the range of a hash; how many lie where most do, of 1, and
	;how big the clumps of them are; the size of a sandstone region, how
	;much a floor faces up to have one, how much room over it a stone wants
	;and how much of that it may be, and the least it may be; how far up is
	;looked for open water, and how open, that wants no room counted
	+stone_grid 8 +stone_d (/ (n2d +chunk_side) (n2d 8)) +floor_step +double_1 +grid_round 8704
	+stones_most (n2d 0.2) +clump_scale (n2d 0.06) +region_scale (n2d 0.025)
	+basalt_from (n2d 0.55) +facing_up (n2d 0.5) +room +double_2 +room_share (n2d 0.7) +bulk_least (n2d 0.25)
	+room_probe (n2d 6) +room_open +double_4
	+slope_e +double_1/4
	;the slabs of whole beds: how many places of their coarse grid each way
	;of a chunk, how far apart, how many round the world, how many places
	;have one, how far from the middle of one a smaller stone may lie, of
	;its size, and how many places round a smaller stone may have one near
	;enough to be in
	+slabs_across 2 +slab_d (/ (n2d +chunk_side) (n2d 2)) +slab_round 2176 +slab_chance (n2d 0.35)
	+slab_clear (n2d 0.75) +slab_near 2
	;how far past its size a stone keeps from the ways into the caves
	+cave_clear +double_2
	;the patches of weed: how big, from where in them, over how much they
	;grow from none to all, how much of the sky a place must have, and how
	;far a clump is sunk, of its height
	+weed_scale (n2d 0.035) +weed_from (n2d 0.5) +weed_edge (n2d 0.15) +weed_sky (n2d 0.3) +weed_sink (n2d 0.03)
	;how much thicker a patch of weed grows than one of stones, more of 1
	+weed_thicker +double_1/2
	;how far from a stone's middle a clump of weed keeps, of its bulk; and
	;from a slab's, of the slab's bulk, its whole reach, and of the clump's
	;bulk, the spread of its blades
	+weed_off_stone (n2d 1.5) +weed_off_slab (n2d 1.3) +weed_spread (n2d 0.6))

(defun chunk-kernels ()
	; (chunk-kernels) -> kernels
	;the kernels, each its program, native code and its kernel for the
	;GPU of the node if the machine's GPU builds it in a while, else run on
	;the CPU, (shader-gpu-kernel-tried), for a child to make the once and keep. The field of a grid and its light are the reef's
	;field with what its caves ask of a cell read from a table of the
	;cells near the chunk, reef_table.shader, (reef-table): each is the
	;text of the reef's files and then its own, its main. And the
	;functions of the field Lisp calls, those the table is made of last
	(defq reef (cat (shader-text "apps/demos/water/reef_cells.shader") "\n"
			(shader-text "apps/demos/water/reef_table.shader") "\n"
			(shader-text "apps/demos/water/reef_body.shader") "\n")
		grid_prog (shader-from-text (cat reef (shader-text "apps/demos/water/grid.shader")))
		case_prog (shader-load "apps/demos/water/cases.shader")
		light_prog (shader-from-text (cat reef (shader-text "apps/demos/water/light.shader")))
		field (shader-load "apps/demos/water/field.shader"))
	(list grid_prog (shader-vp-kernel grid_prog) (shader-gpu-kernel-tried grid_prog)
		case_prog (shader-vp-kernel case_prog)
		light_prog (shader-vp-kernel light_prog) (shader-gpu-kernel-tried light_prog)
		(shader-vp-func field 'water) (shader-vp-func field 'noise3)
		(shader-vp-func field 'cave_near)
		(list (shader-vp-func field 'junction) (shader-vp-func field 'link_open) (shader-vp-func field 'bend)
			(shader-vp-func field 'chamber_there) (shader-vp-func field 'chamber_size))))

(defun reef-table (cells lo_x hi_x lo_z hi_z)
	; (reef-table cells lo_x hi_x lo_z hi_z) -> (table x0 z0 nx nz)
	;what the caves ask of each cell near a chunk, for its kernels to read
	;where each place of the grid would work it out again: of the cells
	;a place from lo to hi across and along may be in, the warp's reach
	;and a ray to the light's run past them, and those round them; the
	;table's first cell and how many each way. 27 floats a cell and level,
	;-2 to 0, along outermost and across fastest, as reef_table.shader
	;reads them, each the very number the cell's hash gives, cells the
	;functions that give them
	(bind '(junction link_open bend chamber_there chamber_size) cells)
	(defq x0 (dec (n2i (floor (/ (- lo_x +reef_back) +reef_cell)))) z0 (dec (n2i (floor (/ (- lo_z +reef_back) +reef_cell))))
		nx (- (+ (n2i (floor (/ (+ hi_x +reef_ahead) +reef_cell))) 2) x0)
		nz (- (+ (n2i (floor (/ (+ hi_z +reef_ahead) +reef_cell))) 2) z0)
		out (cap (* 27 3 nx nz) (doubles))
		;the ways a cell may have a tunnel
		ways (const (doubles (n2d 3) (n2d 4) (n2d 5) (n2d 6) (n2d 7))))
	(each! (lambda ()
			(defq z (n2d (+ z0 (!))))
			(each (lambda (l)
					(each! (lambda ()
							(defq c (doubles (n2d (+ x0 (!))) l z))
							(push out (junction c))
							(each (# (push out (link_open c %0))) ways)
							(each (# (push out (bend c %0))) ways)
							(push out (chamber_there c) (chamber_size c)))
						'() 0 nx))
				(const (doubles (n2d -2) (n2d -1) (n2d 0)))))
		'() 0 nz)
	(list (nums-convert out (floats)) x0 z0 nx nz))

(defun light-at (light k x y z)
	; (light-at light k x y z) -> doubles
	;the sun's and the sky's light at a place of a chunk, of the coarse
	;grid of it, k the step of the grid, between its eight places round it
	;a place a cube past a face has the light of the face
	(defq side (inc +light_steps) gx (max +double_0 (min +light_d (/ x k))) gy (max +double_0 (min +light_d (/ y k)))
		gz (max +double_0 (min +light_d (/ z k)))
		ix (min (dec +light_steps) (n2i gx)) iy (min (dec +light_steps) (n2i gy)) iz (min (dec +light_steps) (n2i gz))
		fx (- gx (n2d ix)) fy (- gy (n2d iy)) fz (- gz (n2d iz)) sun +double_0 sky +double_0)
	(each (lambda ((ox oy oz))
			(defq w (* (if (= ox 0) (- +double_1 fx) fx) (if (= oy 0) (- +double_1 fy) fy) (if (= oz 0) (- +double_1 fz) fz))
				at (* 2 (+ ix ox (* side (+ iy oy (* side (+ iz oz)))))))
			(setq sun (+ sun (* w (n2d (elem-get light at)))) sky (+ sky (* w (n2d (elem-get light (inc at)))))))
		+corners)
	(doubles sun sky))

(defun slope (grid g side s2)
	; (slope grid g side s2) -> doubles
	;the slope of the field at a place of the grid, of its neighbours
	(doubles (n2d (- (elem-get grid (inc g)) (elem-get grid (dec g))))
		(n2d (- (elem-get grid (+ g side)) (elem-get grid (- g side))))
		(n2d (- (elem-get grid (+ g s2)) (elem-get grid (- g s2))))))

(defun basalt-at? (noise x z)
	; (basalt-at? noise x z) -> :t | :nil
	;is a place of the basalt, or of the sandstone, the regions of them
	;going all the way down
	(> (noise (doubles (* x +region_scale) +double_0 (* z +region_scale))) +basalt_from))

(defun slab-at (noise ci cj)
	; (slab-at noise ci cj) -> :nil | (x z kind bulk h)
	;the slab of a whole bed of a place of the coarse grid, if it has one,
	;where its middle is and how big, of a hash of the place alone, so the
	;smaller stones round it know where it is, whichever chunk it is in
	(defq h (rnd-hash (num-wrap ci +slab_round) (num-wrap cj +slab_round) 7))
	(when (< (rnd-hash-unit h) +slab_chance)
		(defq h (rnd-hash-next h) x (* +slab_d (+ (n2d ci) (rnd-hash-unit h)))
			h (rnd-hash-next h) z (* +slab_d (+ (n2d cj) (rnd-hash-unit h)))
			h (rnd-hash-next h) r (rnd-hash-unit h))
		(unless (basalt-at? noise x z)
			(bind '(kind bulk) (stone-slab h r))
			(list x z kind bulk h))))

(defun under-slab? (noise x z &optional reach more)
	; (under-slab? noise x z [reach more]) -> :t | :nil
	;would a smaller stone here be in a slab, more than at its edge: nearer
	;its middle than reach of its bulk, +slab_clear, and more
	(defq ci (n2i (floor (/ x +slab_d))) cj (n2i (floor (/ z +slab_d))) under :nil
		reach (ifn reach +slab_clear) more (ifn more +double_0))
	(each! (lambda ()
			;a row at a time the node's other tasks given a turn, (task-slice)
			(defq j (!))
			(task-slice)
			(each! (lambda ()
					(when (defq slab (slab-at noise (!) j))
						(bind '(sx sz kind bulk h) slab)
						(defq dx (- x sx) dz (- z sz) clear (+ (* bulk reach) more))
						(if (< (+ (* dx dx) (* dz dz)) (* clear clear)) (setq under :t))))
				'() (- ci +slab_near) (+ ci +slab_near 1)))
		'() (- cj +slab_near) (+ cj +slab_near 1))
	under)

(defun floors-in (water px pz oy top)
	; (floors-in water px pz oy top) -> ((y n) ...)
	;the floors down a line of a chunk, water over rock, that face up enough
	;for a stone, each how high and the way up of it
	(defq out (list) y top fa (water (doubles px y pz)))
	(while (> y oy)
		(defq yb (- y +floor_step) fb (water (doubles px yb pz)))
		(when (and (> fa +double_0) (<= fb +double_0))
			(defq py (- y (/ fa (- fa fb))) e +slope_e
				g (doubles (- (water (doubles (+ px e) py pz)) (water (doubles (- px e) py pz)))
					(- (water (doubles px (+ py e) pz)) (water (doubles px (- py e) pz)))
					(- (water (doubles px py (+ pz e))) (water (doubles px py (- pz e)))))
				gg (nums-dot g g))
			(when (> gg +double_0)
				(defq n (nums-scale g (recip (sqrt gg))))
				(if (> (second n) +facing_up) (push out (list py n)))))
		(setq y yb fa fb))
	out)

(defun stone-at (water light light_k p n kind bulk h basalt ox oy oz)
	; (stone-at water light light_k p n kind bulk h basalt ox oy oz) -> doubles
	;a stone lying on a floor at p, up n, as its kind lies, turned and
	;leaning by its hash, no bigger than the water over it has room for
	(defq h (rnd-hash-next h) yaw (* (rnd-hash-unit h) +double_2pi) h (rnd-hash-next h) lx (- (* +double_2 (rnd-hash-unit h)) +double_1)
		h (rnd-hash-next h) lz (- (* +double_2 (rnd-hash-unit h)) +double_1))
	(bind '(up sink) (stone-lie kind n lx lz))
	(bind '(px py pz) p)
	;open water over it, or so much room
	(defq bulk (if (> (water (nums-add p (nums-scale n +room_probe))) +room_open) bulk
		(max +bulk_least (min bulk (* +room_share (water (nums-add p (nums-scale n +room))))))))
	(cat (nums-sub p (nums-scale up (* sink bulk))) up (doubles yaw bulk (n2d kind))
		(light-at light light_k (- px ox) (- py oy) (- pz oz)) (doubles (if basalt +double_1 +double_0) py)))

(defun clear-of-caves? (cave p n bulk)
	; (clear-of-caves? cave p n bulk) -> :t | :nil
	;is a stone of a size on a floor at p, up n, clear of the ways in and
	;out of the caves
	(< (cave (nums-add p n)) (neg (+ bulk +cave_clear))))

(defun weedy (noise x z)
	; (weedy noise x z) -> double
	;how much a place is a patch of weed, 0 none to 1, the chance a spot
	;there grows weed and not a stone
	(max +double_0 (min +double_1 (/ (- (noise (doubles (* x +weed_scale) +double_0 (* z +weed_scale))) +weed_from)
		+weed_edge))))

(defun weed-at (water light light_k p n kind bulk h grass ox oy oz)
	; (weed-at water light light_k p n kind bulk h grass ox oy oz) -> doubles
	;a clump of weed growing on a floor at p, up n, near upright, turned by
	;its hash, no taller than the water over it has room for
	(defq h (rnd-hash-next h) yaw (* (rnd-hash-unit h) +double_2pi) up (weed-lie n))
	(bind '(px py pz) p)
	(defq bulk (if (> (water (nums-add p (nums-scale n +room_probe))) +room_open) bulk
		(max +bulk_least (min bulk (* +room_share (water (nums-add p (nums-scale n +room))))))))
	(cat (nums-sub p (nums-scale up (* +weed_sink bulk))) up (doubles yaw bulk (n2d kind))
		(light-at light light_k (- px ox) (- py oy) (- pz oz)) (doubles grass py)))

(defun chunk-stones (water noise cave light light_k cx cy cz)
	; (chunk-stones water noise cave light light_k cx cy cz) -> doubles
	;the stones on the floors of a chunk: the slabs of whole beds whose
	;middles are in it, of the coarse grid; then at each place of the fine
	;grid, moved a little, on each floor that faces up enough, by a hash of
	;the place and the floor, a smaller stone, unless it would be in a slab,
	;its kind by the region, sandstone or basalt, and by the hash; none in
	;the ways into the caves
	(defq out (list (doubles)) ox (* (n2d cx) +chunk_d) oy (* (n2d cy) +chunk_d) oz (* (n2d cz) +chunk_d)
		top (+ oy +chunk_d) ci (* cx +slabs_across) cj (* cz +slabs_across))
	(each! (lambda ()
			;a row at a time the node's other tasks given a turn, (task-slice)
			(defq j (!))
			(task-slice)
			(each! (lambda ()
					(when (defq slab (slab-at noise (!) j))
						(bind '(x z kind bulk h) slab)
						(each (lambda ((py n))
								(if (clear-of-caves? cave (defq p (doubles x py z)) n bulk)
									(push out (stone-at water light light_k p n kind bulk h :nil ox oy oz))))
							(floors-in water x z oy top))))
				'() ci (+ ci +slabs_across)))
		'() cj (+ cj +slabs_across))
	;each place of the fine grid of the chunk, and of a place round it, whose
	;stones keep the weed of this one off them as theirs do, the same hash
	(defq weeds (list) stones (list))
	(each! (lambda ()
			(defq gz (!) wz (num-wrap (+ (* cz +stone_grid) gz) +grid_round))
			(task-slice)
			(each! (lambda ()
					(defq gx (!) wx (num-wrap (+ (* cx +stone_grid) gx) +grid_round)
						inside (and (< -1 gx +stone_grid) (< -1 gz +stone_grid))
						h (rnd-hash wx wz 0) px (+ ox (* +stone_d (+ (n2d gx) (rnd-hash-unit h))))
						h (rnd-hash-next h) pz (+ oz (* +stone_d (+ (n2d gz) (rnd-hash-unit h)))))
					(each (lambda ((py n))
							(defq p (doubles px py pz) h (rnd-hash wx wz (+ 1000 (n2i (floor py)))))
							;a patch of weed grows thicker than one of stones
							(when (and (< (rnd-hash-unit h) (* +stones_most (defq c (* +double_2 (noise (nums-scale p +clump_scale)))) c c
										(+ +double_1 (* +weed_thicker (weedy noise px pz)))))
									(not (under-slab? noise px pz)))
								(defq basalt (basalt-at? noise px pz) h (rnd-hash-next h) pick (rnd-hash-unit h) h (rnd-hash-next h) r (rnd-hash-unit h)
									h (rnd-hash-next h) sky (second (light-at light light_k (- px ox) (- py oy) (- pz oz))))
								(cond
									;in a patch of weed, where the sky reaches, a clump
									((and (> sky +weed_sky) (< (rnd-hash-unit h) (weedy noise px pz)))
										(bind '(kind bulk grass) (weed-pick pick (rnd-hash-next h) r))
										(and inside (clear-of-caves? cave p n bulk)
											(push weeds (weed-at water light light_k p n (+ +stone_kinds kind) bulk h grass ox oy oz))))
									(:t (bind '(kind bulk) (stone-pick basalt pick h r))
										(when (clear-of-caves? cave p n bulk)
											(push stones (list p bulk))
											(if inside (push out (stone-at water light light_k p n kind bulk h basalt ox oy oz))))))))
						(floors-in water px pz oy top)))
				'() -1 (inc +stone_grid)))
		'() -1 (inc +stone_grid))
	;no weed in a stone: a clump as far from each as the stone reaches, and
	;from a slab as far as all of it reaches and the clump's blades spread
	(each (lambda (w)
			(enum-bind +lying w x z bulk)
			(defq at (slice w 0 3) spread (* bulk +weed_spread))
			(and (every (lambda ((sp bulk))
						(> (nums-dot (defq d (nums-sub at sp)) d) (* bulk bulk +weed_off_stone +weed_off_stone)))
					stones)
				(not (under-slab? noise x z +weed_off_slab spread))
				(push out w)))
		weeds)
	(apply (const cat) out))

(defun chunk-mesh (kernels cx cy cz cubes)
	; (chunk-mesh kernels cx cy cz cubes) -> (stones mesh)
	;the triangles of the surface in a chunk, cubes of them each way, each
	;corner x y z 1, its normal, and its sun and sky, in the chunk; and the
	;stones on its floors, none if it has no surface
	(bind '(grid_prog grid_native grid_gpu case_prog case_native light_prog light_native light_gpu
		water noise cave cells) kernels)
	;the edges of the triangles of the cases, to walk a span of them
	(defq tri_seqs (list +tri_edges))
	;the grid two places past each face, one for the cubes marched past it
	;and one for their slopes; the cubes marched, one past each face
	(defq side (+ cubes 5) s2 (* side side) n (* s2 side) marched (+ cubes 2) nc (* marched marched marched)
		step (/ +chunk_d (n2d cubes)) grid (fill (floats) n +float_0) cases (str-alloc (* nc 4))
		;where each corner of a cube is in the grid from its first, and where
		;it is, as doubles, from the cube's
		offs (map (lambda ((ox oy oz)) (+ ox (* side oy) (* s2 oz))) +corners)
		at (map (lambda ((ox oy oz)) (list (n2d ox) (n2d oy) (n2d oz))) +corners)
		out (list (doubles)) light_side (inc +light_steps) light_k (/ +chunk_d (n2d +light_steps))
		light (fill (floats) (* 2 light_side light_side light_side) +float_0) lit :nil)
	;the cells of the caves near it, their numbers the once for the two
	;kernels of the field
	(bind '(table tx tz tnx tnz) (reef-table cells
		(- (* (n2d cx) +chunk_d) (* +double_2 step)) (+ (* (n2d (inc cx)) +chunk_d) (* +double_3 step))
		(- (* (n2d cz) +chunk_d) (* +double_2 step)) (+ (* (n2d (inc cz)) +chunk_d) (* +double_3 step))))
	(defq reef (list (list 'reef_x0 tx) (list 'reef_z0 tz) (list 'reef_nx tnx) (list 'reef_nz tnz)))
;on the GPU of the node, or with none on the CPU a row of the grid at a
	;time, the node's other tasks given a turn between, (shader-run): the
	;field is 3 us a place on the CPU, and a node is shared a turn of 1 ms
	;at a time
	(shader-run grid_prog grid_native grid_gpu (cat (list
			(list 'origin (doubles (- (* (n2d cx) +chunk_d) (* +double_2 step)) (- (* (n2d cy) +chunk_d) (* +double_2 step))
				(- (* (n2d cz) +chunk_d) (* +double_2 step))))
			(list 'step step) (list 'side side)) reef) 0 n (list table grid) side)
	(shader-vp-run case_prog case_native (shader-vp-frame case_prog case_native (list
			(list 'side side) (list 'cubes marched))) 0 nc (list grid cases))
	(each! (lambda ()
			;the node's other tasks given a turn a row of cubes at a time: a
			;chunk's march is tens of ms of a node that may be a desktop's,
			;shared a turn of 1 ms at a time
			(if (= (% (!) marched) 0) (task-slice))
			(defq c (get-uint cases (* (!) 4)))
			(when (< 0 c 255)
				;the light worked out at the first cube with a surface, a chunk
				;all rock or all water has none
				(unless lit
					(setq lit :t)
;on the GPU too, or a row at a time on the CPU, where the light
					;is 60 us a place
					(shader-run light_prog light_native light_gpu (cat (list
							(list 'origin (doubles (* (n2d cx) +chunk_d) (* (n2d cy) +chunk_d) (* (n2d cz) +chunk_d)))
							(list 'step light_k) (list 'side light_side)) reef) 0 (* light_side light_side light_side) (list table light) light_side))
				;a cube's place in the chunk, the first one a cube before it
				(defq i (!) z (/ i (* marched marched)) rest (- i (* z marched marched)) y (/ rest marched)
					x (- rest (* y marched)) base (+ (inc x) (* side (inc y)) (* s2 (inc z)))
					fx (n2d (dec x)) fy (n2d (dec y)) fz (n2d (dec z)) verts (list :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil))
				;the triangles of the case, three edges each of its span of them
				(defq te (elem-get +tri_start c) te_end (elem-get +tri_start (inc c)))
				(while (< te te_end)
					;the vertex of each edge, the once a cube
					(each! (lambda (e)
							(unless (elem-get verts e)
								(bind '(a b) (elem-get +edges e))
								(defq ga (+ base (elem-get offs a)) gb (+ base (elem-get offs b))
									va (n2d (elem-get grid ga)) vb (n2d (elem-get grid gb))
									t (/ va (- va vb)))
								(bind '((ax ay az) (bx by bz)) (list (elem-get at a) (elem-get at b)))
								(defq na (slope grid ga side s2) nb (slope grid gb side s2)
									nn (vec-lerp na nb t) d (nums-dot nn nn))
								(if (> d +double_0) (nums-scale nn (recip (sqrt d)) nn))
								(defq px (* step (+ fx ax (* (- bx ax) t))) py (* step (+ fy ay (* (- by ay) t)))
									pz (* step (+ fz az (* (- bz az) t))))
								(elem-set verts e (cat (doubles px py pz +double_1) nn
									(light-at light light_k px py pz)))))
						tri_seqs te (+ te 3))
					(push out (elem-get verts (elem-get +tri_edges te)) (elem-get verts (elem-get +tri_edges (+ te 2)))
						(elem-get verts (elem-get +tri_edges (inc te))))
					(setq te (+ te 3)))))
		'() 0 nc)
	(list (if lit (chunk-stones water noise cave light light_k cx cy cz) (doubles)) (apply (const cat) out)))

;module
(export-symbols '(chunk-kernels chunk-mesh reef-table))
(env-pop)
