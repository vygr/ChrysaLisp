(report-header "Math: Water's reef, its field by a table of its cells and by their hash")
;makes the native code of the reef's kernels the first time a CPU meets them

(import "apps/demos/water/chunk.inc")
(import "lib/consts/numbers.inc")

;a chunk with the surface through it, 8 cubes each way: its grid 13
(defq wr_k (chunk-kernels) +wr_d (n2d 17) wr_cubes 8 wr_side 13 wr_step (/ +wr_d (n2d wr_cubes))
	wr_lo (# (- (* (n2d %0) +wr_d) (* +double_2 wr_step))) wr_hi (# (+ (* (n2d (inc %0)) +wr_d) (* +double_3 wr_step))))
(bind '(wr_grid_prog wr_grid_native & & & wr_light_prog wr_light_native & & & & wr_cells) wr_k)
(bind '(wr_table wr_x0 wr_z0 wr_nx wr_nz) (reef-table wr_cells (wr_lo 4) (wr_hi 4) (wr_lo 11) (wr_hi 11)))
(assert-true "a table of the cells round a chunk, 27 numbers a cell and level"
	(and (> wr_nx 2) (> wr_nz 2) (= (length wr_table) (* 27 3 wr_nx wr_nz))))

(defun wr-grid (nx nz)
	;the field at each place of the chunk's grid, its cells read from the
	;table, or, of a table of none, each worked out of its hash
	(defq n (* wr_side wr_side wr_side) grid (fill (floats) n +float_0))
	(shader-vp-run wr_grid_prog wr_grid_native (shader-vp-frame wr_grid_prog wr_grid_native (list
			(list 'origin (doubles (wr_lo 4) (wr_lo -1) (wr_lo 11))) (list 'step wr_step) (list 'side wr_side)
			(list 'reef_x0 wr_x0) (list 'reef_z0 wr_z0) (list 'reef_nx nx) (list 'reef_nz nz)))
		0 n (list wr_table grid))
	grid)

(defun wr-light (nx nz)
	(defq side 5 n (* side side side) light (fill (floats) (* 2 n) +float_0))
	(shader-vp-run wr_light_prog wr_light_native (shader-vp-frame wr_light_prog wr_light_native (list
			(list 'origin (doubles (* +double_4 +wr_d) (neg +wr_d) (* (const (n2d 11)) +wr_d)))
			(list 'step (/ +wr_d +double_4)) (list 'side side)
			(list 'reef_x0 wr_x0) (list 'reef_z0 wr_z0) (list 'reef_nx nx) (list 'reef_nz nz)))
		0 n (list wr_table light))
	light)

;what the caves ask of a cell is the one number, read or worked out: the
;field of the grid is the same to the bit either way, and the light,
;whose rays run past the chunk
(defq wr_by_table (wr-grid wr_nx wr_nz) wr_by_hash (wr-grid 0 0))
(assert-true "the grid has the surface in it, places in the rock and places in the water"
	(and (some (# (< %0 +float_0)) wr_by_table) (some (# (> %0 +float_0)) wr_by_table)))
(assert-true "the field by the table is the field by the hash, to the bit" (eql wr_by_table wr_by_hash))
(assert-true "and the light" (eql (wr-light wr_nx wr_nz) (wr-light 0 0)))
;a table of some of the cells only: those not in it worked out, the same
(assert-true "a table of part of them, the rest by their hash, the same" (eql wr_by_table (wr-grid 1 1)))

;a chunk made twice is the one mesh, whole triangles of nine floats a corner
(defq wr_a (chunk-mesh wr_k 4 -1 11 wr_cubes) wr_b (chunk-mesh wr_k 4 -1 11 wr_cubes))
(assert-true "a chunk's mesh, whole triangles" (and (> (length (second wr_a)) 0) (= (% (length (second wr_a)) 27) 0)))
(assert-true "the same chunk again, the same mesh and stones" (and (eql (second wr_a) (second wr_b)) (eql (first wr_a) (first wr_b))))
(undef (env) 'wr_k 'wr_cubes 'wr_side 'wr_step 'wr_lo 'wr_hi 'wr_grid_prog 'wr_grid_native 'wr_light_prog 'wr_light_native
	'wr_cells 'wr_table 'wr_x0 'wr_z0 'wr_nx 'wr_nz 'wr_by_table 'wr_by_hash 'wr_a 'wr_b)
