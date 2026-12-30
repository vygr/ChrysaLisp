(report-header "Voxel's worlds: carved a cell at a time on the CPU, their lamps, and what a ray through them sees")

;its shaders are found by the folder as it runs
;stands on the files of apps/demos/voxel .shader
;assures apps/demos/voxel/lamps apps/demos/voxel/carve apps/demos/voxel/cells apps/demos/voxel/inks apps/demos/voxel/leans apps/demos/voxel/room apps/demos/voxel/marks apps/demos/voxel/seen apps/demos/voxel/pieces apps/demos/voxel/sums apps/demos/voxel/pack apps/demos/voxel/pack_dists apps/demos/voxel/pack_leans apps/demos/voxel/splits apps/demos/voxel/split_prints apps/demos/voxel/split_links apps/demos/voxel/split apps/demos/voxel/split_dists apps/demos/voxel/tree apps/demos/voxel/place apps/demos/voxel/lamp apps/demos/voxel/dist apps/demos/voxel/lean

(import "tests/lib/gpu/shaders/shade_kit.inc")
(import "apps/demos/voxel/grid.inc")

(defq vg_world (vox-world) vg_colours (vox-colours *vox_stuffs*) vg_lamp (shader-load (cat +vox_root "lamp.shader"))
	vg_way (doubles +double_0 +double_0 +double_1) vg_none (doubles +double_0 +double_0 +double_0))
(bind '(vg_off vg_of vg_out vg_index vg_how vg_is_in vg_far) (map (# (shader-vp-func vg_lamp %0)) '(world-off world-of lamp-off lamp-index cell-how there-at far-off)))

(defq +vg_down 288 +vg_rooms (* +vox_lamps +vox_lamps +vox_lamps)
	;what the kernels are given, a +vox_map each: the grids as far down as
	;+vg_down cells, all the cube up and 256 voxels deep is in that, and so is
	;the near rail of the gallery the marbles have
	vg_blocks (map (const str-alloc) (list (* +vox_wide 4 +vg_down +int_size) (* +vox_cells_wide +vg_down +int_size)
		(* +vox_wide 4 +vg_down +int_size) +int_size (* +vg_rooms +int_size))))

(defun vg-block (map_at)
	; (vg-block map_at) -> str
	(elem-get vg_blocks map_at))

(defun vg-zeros (n)
	; (vg-zeros num) -> str
	;so many bytes, each 0, which those of a (str-alloc) need not be
	(defq out (char 0 8))
	(while (< (length out) n) (setq out (cat out out)))
	(slice out 0 n))

(defun vg-int (block i)
	; (vg-int str num) -> num
	(get-uint block (* i +int_size)))

(defun vg-kernel (file)
	; (vg-kernel file) -> (program native)
	(defq program (shader-load (cat +vox_root file)))
	(list program (shader-vp-kernel program)))

(defun vg-run ((program native) vals from n bufs)
	; (vg-run (program native) vals from n bufs)
	;so many of a kernel's places, from one on
	(shader-vp-run program native (shader-vp-frame program native vals) from (+ from n) bufs))

(defun vg-place (x y z)
	; (vg-place x y z) -> doubles
	;the middle of a voxel
	(doubles (+ (n2d x) +double_1/2) (+ (n2d y) +double_1/2) (+ (n2d z) +double_1/2)))

(defun vg-lamp-in (x y z)
	; (vg-lamp-in x y z) -> num
	;the lamp of the room a voxel is in
	(vg-int (vg-block +vox_map_lamps) (vg_index (vg-place x y z))))

(defun vg-far (at scene lamp big)
	; (vg-far at scene lamp big) -> double
	;how far off a surface is, however far that is
	(vg_far at scene lamp big (const (n2d -1000000)) (const (n2d 1000000))))

(defun vg-in? (scene lamp x y z)
	; (vg-in? scene lamp x y z) -> :t | :nil
	;has the field a voxel there, by how its cell is
	(defq low (apply (const vg-place) (map (# (logand %0 (lognot (dec +vox_cell)))) (list x y z))))
	(/= 0 (vg_is_in (vg-place x y z) scene lamp (vg_how low scene lamp) +double_1)))

(assert-list-eq "a size for each grid, and a maker for each run" (list +vox_map_size +vox_make_size) (list (length vox_sizes) (length vox_makers)))
(assert-true "each maker reads only what is made before it" (every (lambda ((& & reads &ignore)) (defq run (!)) (every (# (< %0 run)) reads)) vox_makers))

;the lamps of each world: some, each hung in the open, from a fitting maybe, and what
;glows round it in its own room, but the castle's by its gate, that are on the front of its
;towers, and near the side of theirs: all of the lamp is in it, but not of its glow
(defq vg_lamps (vg-kernel "lamps.shader") vg_field (shader-vp-func vg_lamp 'field))
(defun vg-lamps-of (scene)
	; (vg-lamps-of scene) -> ((num room) ...)
	(vg-run vg_lamps (list (list 'scene scene)) 0 +vg_rooms (list (vg-block +vox_map_lamps)))
	(defq out (list) i 0)
	(while (< i +vg_rooms)
		(if (/= (defq lamp (vg-int (vg-block +vox_map_lamps) i)) 0) (push out (list lamp i)))
		(++ i))
	out)

(defun vg-lamp-at ((lamp i))
	; (vg-lamp-at (lamp i)) -> (x y z)
	(list (+ (* (logand i +vox_lamps_low) +vox_lamp_room) (logand lamp +vox_lamp_place))
		(+ (* (>> i (* 2 +vox_lamps_bits)) +vox_lamp_room) (logand (>> lamp +vox_lamp_y_at) +vox_lamp_place))
		(+ (* (logand (>> i +vox_lamps_bits) +vox_lamps_low) +vox_lamp_room) (logand (>> lamp +vox_lamp_z_at) +vox_lamp_place))))

(defq *vg_scenes* (list))
(times +vox_scene_size (push *vg_scenes* (!)))
(each (lambda (scene)
		(defq hung (vg-lamps-of scene) about (if (= scene +vox_scene_castle) +vox_lamp_big +vox_lamp_halo))
		(assert-true (cat "world " (str (inc scene)) " has lamps, and rooms that have none") (< 0 (length hung) +vg_rooms))
		(assert-true "each is of what lights, and glows in the air of its own room" (every (lambda ((lamp &ignore))
			(and (> (elem-get (elem-get *vox_stuffs* (logand (>> lamp +vox_lamp_of_at) +vox_byte)) +vox_stuff_strong) 0)
				(every (# (<= about (logand (>> lamp %0) +vox_lamp_place) (- +vox_lamp_room about))) (list 0 +vox_lamp_y_at +vox_lamp_z_at)))) hung))
		(assert-true "and hangs clear of what is there" (every (# (> (vg_field (apply (const vg-place) (vg-lamp-at %0)) scene) +double_-1)) hung)))
	*vg_scenes*)

;a cell carved, coloured, inked and packed, and each of its voxels asked for
(defq vg_carve (vg-kernel "carve.shader") vg_cells (vg-kernel "cells.shader") vg_inks (vg-kernel "inks.shader") vg_mark (vg-kernel "marks.shader") vg_pack (vg-kernel "pack.shader")
	;the one cell is all that keeps anything, so it is at the start of the pool
	vg_row (* +vox_cells_wide +vg_down +int_size) vg_marks (vg-zeros vg_row) vg_starts (vg-zeros (/ vg_row +vox_group)) vg_tree (str-alloc (* 2 vg_row)) vg_pool (str-alloc (* 2 +vox_ints +int_size)))
(elem-set vg_world +vox_part_pool (vox-ints (* 2 +vox_ints)))

(defun vg-cell (scene cx cy cz)
	; (vg-cell scene cx cy cz) -> num
	;the int of one, made, and it put in the world
	(defq vals (list (list 'scene scene)) lamps (vg-block +vox_map_lamps) voxels (vg-block +vox_map_voxels) cells (vg-block +vox_map_cells) inks (vg-block +vox_map_inks)
		u (+ cx (* (logand cz +vox_slices_low) +vox_cells)) v (+ cy (* (>> cz +vox_slices_bits) +vox_cells)) at (+ (* v +vox_cells_wide) u)
		rows (map (# (+ (* (+ (* v +vox_px) %0) +vox_wide) (* u +vox_px))) '(0 1 2 3)))
	(each (# (vg-run vg_carve vals %0 +vox_px (list lamps voxels))) rows)
	(vg-run vg_cells vals at 1 (list voxels lamps cells))
	(each (# (vg-run vg_inks vals %0 +vox_px (list cells lamps inks))) rows)
	(vg-run vg_mark '() at 1 (list cells voxels vg_marks))
	(vg-run vg_pack '() at 1 (list vg_marks vg_starts cells voxels inks vg_tree vg_pool))
	(set-int vg_marks (* at +int_size) 0)
	(assert-eq "a cell is the one its place says" at (vox-cell-index cx cy cz))
	(each (# (buf-set (elem-get vg_world +vox_part_tree) (* %0 +int_size) +type_uint (vg-int vg_tree %0))) (list (* 2 at) (inc (* 2 at))))
	(times (* 2 +vox_ints) (buf-set (elem-get vg_world +vox_part_pool) (* (!) +int_size) +type_uint (vg-int vg_pool (!))))
	(vg-int cells at))

(defun vg-right (scene cx cy cz)
	; (vg-right scene cx cy cz) -> (some_there wrong)
	;how many voxels of a cell are there, and how many are not as the field has it
	(defq there 0 wrong 0 lamp (vg-lamp-in (* cx +vox_cell) (* cy +vox_cell) (* cz +vox_cell)) i 0)
	(while (< i (* +vox_cell +vox_cell +vox_cell))
		(defq x (+ (* cx +vox_cell) (logand i 7)) y (+ (* cy +vox_cell) (logand (>> i 3) 7)) z (+ (* cz +vox_cell) (>> i 6))
			in (vg-in? scene lamp x y z))
		(if in (++ there))
		(if (nql in (vox-solid? vg_world x y z)) (++ wrong))
		(++ i))
	(list there wrong))

;a lamp of the rooms that are in what the kernels are given
(defq vg_hung (filter (lambda (hung) (bind '(x y z) (vg-lamp-at hung)) (and (< y (* +vg_down +vox_cell)) (< z +vox_lamp_room))) (vg-lamps-of +vox_scene_shapes))
	vg_at (vg-lamp-at (first vg_hung)))
(bind '(vg_x vg_y vg_z) (map (# (/ %0 +vox_cell)) vg_at))
(defq vg_int (vg-cell +vox_scene_shapes vg_x vg_y vg_z))
(bind '(vg_there vg_wrong) (vg-right +vox_scene_shapes vg_x vg_y vg_z))
(assert-true "the cell a lamp is in has some of it" (> vg_there 0))
(assert-eq "every voxel of it where the field says" 0 vg_wrong)
(assert-eq "it is of the lamp's own colour" (logand (>> (first (first vg_hung)) +vox_lamp_of_at) +vox_byte) (logand vg_int 0xff))
(assert-true "and smooth" (/= (logand (>> vg_int +vox_is_at) +vox_is_smooth) 0))
;a lantern is a box, of two whole cells, none of it smooth
(defq vg_lantern (first (vg-lamps-of +vox_scene_towers)))
(bind '(vg_x vg_y vg_z) (map (# (/ %0 +vox_cell)) (vg-lamp-at vg_lantern)))
(assert-list-eq "a street's lantern is two cells, each all of it, square and of one colour" '((512 0) (512 0) 0 0)
	(cat (map (# (vg-cell +vox_scene_towers vg_x %0 vg_z) (vg-right +vox_scene_towers vg_x %0 vg_z)) (list (dec vg_y) vg_y))
		(map (# (logand (vg-cell +vox_scene_towers vg_x %0 vg_z) (<< +vox_is_smooth +vox_is_at))) (list (dec vg_y) vg_y))))
;the pavement is a part of a cell high, the road beside it has none of that
(vg-lamps-of +vox_scene_towers)
(defq vg_row (map (lambda (cx) (vg-cell +vox_scene_towers cx 2 4) (vg-right +vox_scene_towers cx 2 4)) '(8 9 10 11 12 13 14 15)))
(assert-true "a row of cells across a street has some that are part full" (some (# (< 0 (first %0) 512)) vg_row))
(assert-true "and none is wrong" (every (# (= (second %0) 0)) vg_row))

;how far off the nearest cell with anything is, along the one way
(defq vg_room (vg-kernel "room.shader") vg_from (vg-zeros (* +vox_cells_wide +vox_cells_high +int_size)) vg_rooms (str-alloc (length vg_from)))
(set-int vg_from (* 40 +int_size) 1)
(vg-run vg_room (list (list 'axis +vox_axis_x)) 0 +vox_cells (list vg_from vg_from vg_rooms))
(assert-list-eq "a cell's room, by how far off it is, no more than the most" (list 0 1 1 5 +vox_room_most +vox_room_most)
	(map (# (get-uint vg_rooms (* %0 +int_size))) '(40 39 41 45 60 100)))

;the way out of a block, packed in 32 bits and back
(defq vg_lean (shader-from-text (cat (shader-text (cat +vox_root "lean.shader"))
	"\n(defun there :vec4 (:vec3 way :float off) (defq p (lean-pack way off)) (lean-unpack p))\n"))
	vg_back (shader-vp-func vg_lean 'there))
(assert-true "a way comes back as it was, any way it points" (every (lambda (way)
	(defq way (vec-norm (apply (const doubles) (map (const n2d) way))))
	(sk-near? (map (const n2q) (push (map! (# %0) (list way)) +double_3)) (map (const n2q) (vg_back way +double_3)) 0.1))
	'((0 1 0) (0 -1 0) (1 0 0) (0 0 -1) (1 2 3) (-3 1 -2) (2 -5 -1) (-1 -1 -1))))

;which cells are seen: of five full ones each way, all smooth, the one in the
;middle is not and one at a side is, and nor is one by the cube's wall shut in
(defq vg_all (* +vox_cells_wide +vox_cells_high +int_size) vg_marks (vg-zeros vg_all) vg_seen (str-alloc vg_all) vg_five '(10 11 12 13 14))
(defun vg-mark (block mark x y z)
	(set-int block (* (vox-cell-index x y z) +int_size) mark))
(each (lambda (x) (each (lambda (y) (each (lambda (z) (vg-mark vg_marks (+ +vox_mark_full +vox_mark_smooth) x y z)) vg_five)) vg_five)) vg_five)
(vg-mark vg_marks (+ +vox_mark_full +vox_mark_smooth) 0 20 20)
(vg-mark vg_marks +vox_mark_voxels 30 30 30)
(defq vg_see (vg-kernel "seen.shader"))
(assert-list-eq "a smooth cell with full ones all about it is not seen, but by a wall, and nor is one not smooth" '(:nil :t :t :nil)
	(map (lambda ((x y z))
			(defq at (vox-cell-index x y z))
			(vg-run vg_see '() at 1 (list vg_marks vg_seen))
			(bits? (vg-int vg_seen at) +vox_mark_seen))
		'((12 12 12) (10 12 12) (0 20 20) (30 30 30))))

;how far off a surface is, a byte, finer the nearer
(defq vg_dist (shader-from-text (cat (shader-text (cat +vox_root "dist.shader"))
	"\n(defun again :float (:float off) (defq b (dist-pack off)) (dist-unpack b))\n"))
	vg_again (shader-vp-func vg_dist 'again))
(assert-true "how far off comes back as it was, nearly to the 50th of a voxel by the surface and to an 8th far off" (every (lambda ((off near))
	(< (abs (- (vg_again (n2d off)) (n2d off))) (n2d near))) '((0 0.0001) (0.1 0.02) (-0.1 0.02) (-1 0.05) (3 0.1) (-9 0.13) (15 0.13))))
(assert-list-eq "and no further than the most, either way" (list (n2d +vox_off_most) (n2d (neg +vox_off_most))) (map (# (vg_again (n2d %0))) '(40 -40)))

;which pieces are kept for one cell that is seen, of all and of what is faceted
(defq vg_seen (vg-zeros vg_all) vg_pieces (str-alloc (* +vox_pieces +vox_pieces +vox_pieces +int_size)) vg_piece (vg-kernel "pieces.shader"))
(vg-mark vg_seen +vox_mark_seen 40 40 40)
(defq vg_all_seen (list (list 'asks_of +vox_mark_seen) (list 'reach_far (const (n2d 15)))) vg_cut_seen (list (list 'asks_of (+ +vox_mark_seen +vox_mark_faceted)) (list 'reach_far +double_0)))
(assert-list-eq "those as far off it as a place that is lit asks, and no further, on a slant as well" '(1 1 1 0 0 0)
	(map (lambda ((x y z))
			(defq at (+ x (* +vox_pieces (+ y (* +vox_pieces z)))))
			(vg-run vg_piece vg_all_seen at 1 (list vg_seen vg_pieces))
			(vg-int vg_pieces at))
		'((20 20 20) (18 20 20) (21 21 21) (18 18 20) (17 20 20) (0 0 0))))
(defun vg-kept-for (mark)
	; (vg-kept-for mark) -> (num num num)
	;is a piece kept of the leans, its own, the next and the one after, for a cell so marked
	(vg-mark vg_seen mark 40 40 40)
	(map (lambda (x)
			(defq at (+ x (* +vox_pieces (+ 20 (* +vox_pieces 20)))))
			(vg-run vg_piece vg_cut_seen at 1 (list vg_seen vg_pieces))
			(vg-int vg_pieces at))
		'(20 19 18)))
(assert-list-eq "the leans are kept only for one that is faceted, and only next to it" '((0 0 0) (1 1 0))
	(map (const vg-kept-for) (list +vox_mark_seen (+ +vox_mark_seen +vox_mark_faceted))))

;the leans of a run of pieces, two of them kept, after one before any
(defq vg_kept (vg-zeros (* +vox_group +int_size)) vg_from (str-alloc +int_size) vg_leans (vg-zeros (* +vox_leans_wide 16 +int_size))
	vg_table (str-alloc (* +vox_group +int_size)) vg_out (str-alloc (* 3 +vox_piece_ints +int_size)))
(each (# (set-int vg_kept (* %0 +int_size) 1)) '(1 5))
(set-int vg_from 0 1)
;block 21 2 3
(set-int vg_leans (* (+ 21 (* 3 +vox_blocks) (* 2 +vox_leans_wide)) +int_size) 77)
(vg-run (vg-kernel "pack_leans.shader") '() 0 6 (list vg_kept vg_from vg_leans vg_table vg_out))
(assert-list-eq "the table has where each is, and 0 for one that is not kept" '(0 1 0 0 0 2) (map (# (vg-int vg_table %0)) '(0 1 2 3 4 5)))
(assert-eq "and a block's is in its own piece, by where in it it is" 77 (vg-int vg_out (+ (* 2 +vox_piece_ints) 1 (* 2 +vox_piece) (* 3 +vox_piece +vox_piece))))

;how far off a surface is, packed by a kernel and read as a ray reads it: the piece at the side of a ball, and the next
(defq vg_kind (shader-vp-func vg_lamp 'shape-kind)
	vg_ball (some (lambda (at) (if (= (vg_kind (nums-scale (apply (const doubles) (map (const n2d) at)) +double_1/2)) +vox_shape_ball) at))
		(reduce (lambda (out x) (cat out (map (# (list x (logand %0 +vox_low) 128)) '(128 384 640 896)))) '(128 384 640 896) (list)))
	vg_piece_big (* +vox_piece +vox_block) vg_all (* +vox_pieces +vox_pieces +vox_pieces +int_size) vg_kept (vg-zeros vg_all) vg_from (vg-zeros (/ vg_all +vox_group))
	vg_table (vg-zeros vg_all) vg_out (vg-zeros (* 3 +vox_dist_ints +int_size))
	vg_at (map (# (/ %0 vg_piece_big)) (list (+ (first vg_ball) 60) (second vg_ball) (third vg_ball)))
	vg_nth (+ (first vg_at) (* +vox_pieces (+ (second vg_at) (* +vox_pieces (third vg_at))))))
(vg-lamps-of +vox_scene_shapes)
(each (# (set-int vg_kept (* (+ vg_nth %0) +int_size) 1)) '(0 1))
(set-int vg_from (* (/ vg_nth +vox_group) +int_size) 1)
(vg-run (vg-kernel "pack_dists.shader") (list (list 'scene +vox_scene_shapes)) (dec vg_nth) 4 (list vg_kept vg_from (vg-block +vox_map_lamps) vg_table vg_out))
(assert-list-eq "the table has where each piece is, and 0 for one that is not kept" '(0 1 2 0) (map (# (vg-int vg_table (+ vg_nth %0))) '(-1 0 1 2)))
(defq vg_read (shader-from-text (cat (shader-text (cat +vox_root "tree.shader")) {
(defbuffer answers :int :write)
(definput :vec3 low)
(defun main :void (:int i)
	(elem-set answers i (int (* 1000.0 (+ 16.0 (dist-of (+ low (vec3 (float (logand i 15)) (float (logand (>> i 4) 7)) (float (>> i 7))))))))))
})) vg_n (* 16 8 8) vg_answers (str-alloc (* vg_n +int_size)) vg_low (map (# (* %0 vg_piece_big)) vg_at) vg_wrong 0 vg_by 0 i 0)
(vg-run (list vg_read (shader-vp-kernel vg_read)) (list (list 'low (apply (const doubles) (map (# (n2d (/ %0 +vox_dist))) vg_low)))) 0 vg_n
	(list vg_tree vg_pool vg_table vg_out vg_table vg_out vg_answers))
(while (< i vg_n)
	(defq at (map (const +) vg_low (map (# (* %0 +vox_dist)) (list (logand i 15) (logand (>> i 4) 7) (>> i 7))))
		at (apply (const doubles) (map (const n2d) at)) true_off (vg_off at +vox_scene_shapes (vg-int (vg-block +vox_map_lamps) (vg_index at)))
		off (- (/ (n2d (vg-int vg_answers i)) (const (n2d 1000))) (const (n2d 16))))
	(when (< (abs true_off) (const (n2d 12)))
		(++ vg_by)
		(if (> (abs (- off true_off)) +double_1/4) (++ vg_wrong)))
	(++ i))
(assert-true "the surface goes through the two" (> vg_by 300))
(assert-eq "and each place of them is as far off it as the field says" 0 vg_wrong)

(assert-true "a new world has nothing in it, and a buffer for each part of the tree" (and (= (length (vox-reads (vox-world))) (- +vox_part_solids +vox_part_tree)) (not (vox-solid? (vox-world) 1 2 3))))

;a cell that is split, one with some of the gallery's rail in it: what its
;eight have, against what the field says at each voxel half as big
(vg-lamps-of +vox_scene_works)
(defq vg_split (vg-kernel "split.shader") vg_split_dists (vg-kernel "split_dists.shader") vg_eight :nil vg_x 0)
(while (not vg_eight)
	(defq cell (list vg_x 29 35) at (map (# (* %0 +vox_cell)) cell) lamp (apply (const vg-lamp-in) at) low (apply (const vg-place) at))
	(and (bits? (vg_how low +vox_scene_works lamp) +vox_is_split) (< (abs (vg-far (nums-add low (const (doubles +double_4 +double_4 +double_4))) +vox_scene_works lamp +double_1)) +double_1)
		(setq vg_eight cell))
	(if (>= (++ vg_x) +vox_cells) (throw "No cell of the rail is split !" vg_x)))
(bind '(vg_cx vg_cy vg_cz) vg_eight)
(defq vg_vals (list (list 'scene +vox_scene_works) (list 'begin 0)) vg_lamp_in (vg-lamp-in (* vg_cx +vox_cell) (* vg_cy +vox_cell) (* vg_cz +vox_cell))
	vg_which (set-int (str-alloc +int_size) 0 (vox-cell-index vg_cx vg_cy vg_cz)) vg_eights (vg-zeros (* +vox_split_units +vox_ints +int_size)))
(vg-cell +vox_scene_works vg_cx vg_cy vg_cz)
(vg-run vg_split vg_vals 0 8 (list vg_which (vg-block +vox_map_voxels) (vg-block +vox_map_inks) (vg-block +vox_map_lamps) vg_eights))
(vg-run vg_split_dists vg_vals 0 +vox_split_rows (list vg_which (vg-block +vox_map_lamps) vg_eights))
(defun vg-halves (int_of first_of cell c lamp places)
	; (vg-halves (lambda (i) num) num (cx cy cz) num num ((x y z) ...)) -> (num num)
	;of those voxels half as big, in one of the eight of a cell of the marbles' hall
	;that is split, how many are there, and how many are not as the field has it.
	;int_of is what an int of the cell's block is, first_of where that is
	(defq child_low (map (# (+ (* %0 +vox_cell) (* (logand (>> c (!)) 1) +vox_block))) cell) some_in 0 wrong 0
		how (logand (vg_how (apply (const doubles) (map (# (- (n2d %0) (const (* +double_1/4 (n2d 7))))) child_low)) +vox_scene_works lamp) +vox_is_cut))
	(each (lambda ((x y z))
			(defq held (int_of (+ first_of (* (+ +vox_split_first (* c 2)) +vox_ints) (logand (>> z 1) 1) (logand (>> x 1) 2) (logand y 4) (<< (logand z 4) 1)))
				there (bits? held (<< 1 (+ (logand x 3) (<< (logand y 3) +vox_bit_y_at) (<< (logand z 1) +vox_bit_z_at))))
				in (/= 0 (vg_is_in (apply (const doubles) (map (# (+ (n2d %0) (* (+ (n2d %1) +double_1/2) +double_1/2))) child_low (list x y z))) +vox_scene_works lamp how +double_1/2)))
			(if there (++ some_in))
			(if (nql there in) (++ wrong)))
		places)
	(list some_in wrong))

(defq vg_all_in (list) vg_some 0 vg_wrong 0)
(times (* +vox_cell +vox_cell +vox_cell) (push vg_all_in (list (logand (!) 7) (logand (>> (!) 3) 7) (>> (!) 6))))
(times 8
	(bind '(there wrong) (vg-halves (# (vg-int vg_eights %0)) 0 vg_eight (!) vg_lamp_in vg_all_in))
	(setq vg_some (+ vg_some there) vg_wrong (+ vg_wrong wrong)))
(assert-true "a cell that is split has voxels half as big, some of them there" (< 0 vg_some 4096))
(assert-eq "and each is as the field has it" 0 vg_wrong)
;how far off its surface it is, from one voxel before it on
(defq vg_wrong 0)
(times 50
	(bind '(x y z) (map (lambda (_) (random +vox_split_dists)) '(0 1 2)))
	(defq held (logand (>> (vg-int vg_eights (+ (* +vox_split_dists_at +vox_ints) (* (+ (* z +vox_split_dists) y) +vox_split_row) (>> x 2))) (* 8 (logand x 3))) +vox_byte)
		at (apply (const doubles) (map (# (n2d (+ (* %0 +vox_cell) %1 -1))) vg_eight (list x y z))) off (vg-far at +vox_scene_works vg_lamp_in +double_1/2)
		much (- (/ (n2d held) (const (n2d 127))) +double_1) told (* much (abs much) (const (n2d +vox_off_most))))
	(and (< (abs off) (const (n2d 12))) (> (abs (- told off)) +double_1/4) (++ vg_wrong)))
(assert-eq "its surface is as far off as the field says" 0 vg_wrong)
(assert-list-eq "those that are the same are made the once" '((0 1 4) (0 1 0 1 2))
	(progn (bind '(firsts whiches) (vox-same (apply (const cat) (map (# (cat (char %0 +int_size) (char 7 +int_size))) '(5 6 5 6 9))) 5))
		(list firsts (map (# (get-uint whiches (* %0 +int_size))) '(0 1 2 3 4)))))

;a whole one, carved and packed by the GPU, asked at places all over it
(cond
	((= (gpu-format) +gpu_code_none) (test-skip "a world carved whole" "this host has no GPU"))
	((notevery (const second) (vox-kernels)) (test-skip "a world carved whole" "this GPU's driver can not build the field in a while"))
	(:t (assert-eq "the GPU carves a world and packs it" :t (vox-carve vg_world +vox_scene_shapes))
		(vg-lamps-of +vox_scene_shapes)
		(defq vg_wrong 0 vg_some 0)
		(times 2000
			(bind '(x y z) (map (lambda (_) (random +vox_side)) '(0 1 2)))
			;glass is there, and gone through
			(defq at (vg-place x y z) lamp (vg-lamp-in x y z) in (and (vg-in? +vox_scene_shapes lamp x y z)
				(not (elem-get *vox_open* (vg_of at +vox_scene_shapes lamp)))))
			(if in (++ vg_some))
			(if (nql in (vox-solid? vg_world x y z)) (++ vg_wrong)))
		(assert-true "some of it is solid, and most is not" (< 20 vg_some 1500))
		(assert-eq "each place is as the field has it" 0 vg_wrong)
		(assert-true "it is a fifth of what its grids are, or less" (< (reduce + (map (# (buf-size (first %0))) (vox-reads vg_world)) 0) 66000000))
		;the marbles' hall, whose cells about its rail are split
		(assert-eq "and one with cells that are split" :t (vox-carve vg_world +vox_scene_works))
		(vg-lamps-of +vox_scene_works)
		(defq vg_wrong 0 vg_some 0 vg_splits 0)
		;all along that rail, a few cells high
		(times 1000
			(defq at (list (+ 36 (random 56)) (+ 28 (random 6)) (+ 34 (random 3))) kept (vox-int (elem-get vg_world +vox_part_tree) (inc (* 2 (apply (const vox-cell-index) at)))))
			(when (bits? kept +vox_has_split)
				(++ vg_splits)
				;in one of its eight, that others the same as it have too
				(defq places (map (lambda (_) (map (lambda (_) (random +vox_cell)) '(0 1 2))) '(0 1 2 3 4 5 6 7)))
				(bind '(there wrong) (vg-halves (# (vox-int (elem-get vg_world +vox_part_pool) %0)) (* (logand kept +vox_place_low) +vox_ints) at (random 8)
					(apply (const vg-lamp-in) (map (# (* %0 +vox_cell)) at)) places))
				(setq vg_some (+ vg_some there) vg_wrong (+ vg_wrong wrong))))
		(assert-true "some of its cells are, with voxels in them" (and (> vg_splits 50) (> vg_some 50)))
		(assert-eq "and what each leads to is as the field has it there" 0 vg_wrong)
		(vox-kernels-free)))
