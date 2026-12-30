;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, its world: the grids the GPU carves it in, the voxels, their
; cells, which are ink and how each block leans, and the tree they are
; packed in, ./tree.shader, in shared memory, that the frame's shader looks through.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/kernel.inc")
(import "lib/gpu/tris.inc")
(import "class/buf/lisp.inc")
(import "./names.inc")

(defq +vox_root (path-to-file))

;what each +vox_mat is, a +vox_stuff each: which it is, its colour, how much it mirrors and how sharp the
;sun is in it, 0 to 15 each, how much it glows, 0 to 255, and, of a lamp,
;how strongly it lights what is about it, +vox_strong_1 for as much as its
;colour says; and how it is finished, the bits of +vox_finish
(defq *vox_stuffs* (static-qq (
	(,+vox_mat_none 0x000000 0 0 0 0 0)
	(,+vox_mat_grass 0x5aa63c 0 0 0 0 0)
	(,+vox_mat_earth 0x8a6242 0 0 0 0 0)
	(,+vox_mat_rock 0x9a9890 0 3 0 0 0)
	(,+vox_mat_moss 0x6f8f4a 0 2 0 0 0)
	(,+vox_mat_sand 0xd8bd84 0 0 0 0 0)
	(,+vox_mat_red 0xd4513c 1 11 0 0 0)
	(,+vox_mat_gold 0xf2c23e 9 12 0 0 0)
	(,+vox_mat_blue 0x5a90c8 4 13 0 0 0)
	(,+vox_mat_white 0xe8e4da 1 11 0 0 0)
	(,+vox_mat_dark 0x4a4e58 1 7 0 0 0)
	(,+vox_mat_glass 0x3c5a72 9 15 0 0 0)
	(,+vox_mat_chrome 0xe6eaf0 12 15 0 0 0)
	(,+vox_mat_copper 0xd9824a 8 9 0 0 0)
	(,+vox_mat_lacquer 0x14161c 3 15 0 0 ,+vox_finish_veined)
	(,+vox_mat_jade 0x2fa06c 2 12 0 0 0)
	(,+vox_mat_water 0x1f9fb4 5 15 0 0 0)
	(,+vox_mat_lamp_warm 0xffc878 0 0 255 ,+vox_strong_1 0)
	(,+vox_mat_lamp_cool 0x70ccff 0 0 255 ,+vox_strong_1 0)
	(,+vox_mat_lamp_rose 0xff6cb4 0 0 255 ,+vox_strong_1 0)
	(,+vox_mat_lamp_lime 0x98f070 0 0 255 ,+vox_strong_1 0)
	(,+vox_mat_lit 0xffd48c 1 10 150 0 0)
	(,+vox_mat_plaster 0xcfc4b0 0 2 0 0 0)
	(,+vox_mat_marble 0x23262e 4 14 0 0 0)
	(,+vox_mat_candle 0xe08a44 0 0 255 ,+vox_strong_candle 0)
	(,+vox_mat_moonlit 0x5078b4 0 0 255 ,+vox_strong_candle 0)
	(,+vox_mat_lamp_plain 0xb0a08c 0 0 255 ,+vox_strong_1 0)
	(,+vox_mat_pane 0xe8f4f0 0 15 0 0 ,+vox_finish_clear)
	(,+vox_mat_panel 0xdcdfe4 1 12 0 0 ,+vox_finish_panels)
	(,+vox_mat_panel_dark 0x30353f 1 12 0 0 ,+vox_finish_panels)
	(,+vox_mat_stone_white 0xdcd6ca 1 12 0 0 ,+vox_finish_veined)
	(,+vox_mat_stone_green 0x1d5a44 3 14 0 0 ,+vox_finish_veined)
	(,+vox_mat_stone_cream 0xd9c79a 1 12 0 0 ,+vox_finish_veined)
	(,+vox_mat_stone_rose 0xc08a80 1 12 0 0 ,+vox_finish_veined)
	(,+vox_mat_stone_blue 0x1c2f6e 3 14 0 0 ,+vox_finish_veined)
	(,+vox_mat_stone_sand 0xd2b07c 1 12 0 0 ,+vox_finish_veined)
	(,+vox_mat_brick_red 0x9e4c38 0 3 0 0 ,+vox_finish_bricks)
	(,+vox_mat_brick_buff 0xb99b68 0 3 0 0 ,+vox_finish_bricks)
	(,+vox_mat_brick_brown 0x6e4a3c 0 3 0 0 ,+vox_finish_bricks)
	(,+vox_mat_concrete 0x9c9b96 0 3 0 0 ,+vox_finish_slabs)
	(,+vox_mat_concrete_pale 0xc9c4b8 0 3 0 0 ,+vox_finish_slabs)
	(,+vox_mat_window 0x1b2a36 8 15 0 0 0)
	(,+vox_mat_tarmac 0x383b40 0 2 0 0 ,+vox_finish_grained)
	(,+vox_mat_road_paint 0xd8d6cc 0 2 0 0 ,+vox_finish_grained)
	(,+vox_mat_window_lit 0xffd48c 8 15 150 0 ,+vox_finish_nightly)
	(,+vox_mat_street_lamp 0xb0a08c 0 4 255 ,+vox_strong_1 ,+vox_finish_nightly)
	(,+vox_mat_clad_dark 0x3a4048 1 10 0 0 ,+vox_finish_clad)
	(,+vox_mat_clad_pale 0xc6cad0 1 10 0 0 ,+vox_finish_clad)
	(,+vox_mat_bark 0x5e4636 0 0 0 0 0)
	(,+vox_mat_leaf 0x3c7a2a 0 2 0 0 0)
	(,+vox_mat_leaf_pale 0x74b03c 0 2 0 0 0)
	(,+vox_mat_blossom 0xe88aa8 0 2 0 0 0)
	(,+vox_mat_blossom_pale 0xf8ccd8 0 2 0 0 0)
	(,+vox_mat_yellow 0xe6b422 0 6 0 0 0)
	(,+vox_mat_thrust 0x78bcff 0 0 230 0 0)
	(,+vox_mat_lamp_work 0xc8ccd0 0 0 255 ,+vox_strong_work 0)
	(,+vox_mat_ashlar 0xcdbf9f 0 3 0 0 ,+vox_finish_slabs)
	(,+vox_mat_limestone 0xe8dcc0 0 4 0 0 0)
	(,+vox_mat_slate 0x4a5666 0 7 0 0 ,+vox_finish_bricks)
	(,+vox_mat_oak 0x9a6c3c 0 7 0 0 ,+vox_finish_wood)
	(,+vox_mat_lead 0x14161a 0 4 0 0 0)
	(,+vox_mat_taper 0xd8c8a4 0 0 255 ,+vox_strong_taper ,+vox_finish_nightly)
	(,+vox_mat_walnut 0x6a4026 0 8 0 0 ,+vox_finish_wood)
	(,+vox_mat_walnut_up 0x6a4026 0 8 0 0 ,+vox_finish_wood_up)
	(,+vox_mat_parquet_dark 0x4c2814 0 12 0 0 0)
	(,+vox_mat_parquet_pale 0x8a5a2e 0 12 0 0 0)
	(,+vox_mat_brass 0xe0a83c 0 9 0 0 0)
	(,+vox_mat_reading_lamp 0xffb45c 0 0 255 ,+vox_strong_candle 0)
	(,+vox_mat_satin_white 0xdcd6ca 0 12 0 0 ,+vox_finish_veined)
	(,+vox_mat_satin_cream 0xd9c79a 0 12 0 0 ,+vox_finish_veined)
	(,+vox_mat_satin_green 0x1d5a44 0 14 0 0 ,+vox_finish_veined)
	(,+vox_mat_loose_pale 0xc8bca0 0 3 0 0 0)
	(,+vox_mat_loose_dun 0xb09c78 0 3 0 0 0)
	(,+vox_mat_domino_red 0xd4513c 0 11 0 0 0)
	(,+vox_mat_domino_copper 0xb86a30 0 9 0 0 0)
	(,+vox_mat_domino_gold 0xd8a010 0 12 0 0 0)
	(,+vox_mat_domino_jade 0x2fa06c 0 12 0 0 0)
	(,+vox_mat_domino_blue 0x5a90c8 0 13 0 0 0)
	(,+vox_mat_domino_plum 0x7a4c96 0 11 0 0 0)
	(,+vox_mat_ruby 0xf02030 0 15 0 0 ,+vox_finish_clear)
	(,+vox_mat_sapphire 0x2c50ff 0 15 0 0 ,+vox_finish_clear)
	(,+vox_mat_emerald 0x20c060 0 15 0 0 ,+vox_finish_clear)
	(,+vox_mat_amber 0xffb428 0 15 0 0 ,+vox_finish_clear)
	(,+vox_mat_violet 0xa848f0 0 15 0 0 ,+vox_finish_clear)
	(,+vox_mat_opal 0xfff4dc 0 15 0 0 ,+vox_finish_clear))))

;which of them whoever flies goes through: none, and what is clear
(defq *vox_open* (map (# (or (= (first %0) +vox_mat_none) (bits? (last %0) +vox_finish_clear))) *vox_stuffs*))

;the pictures the frame's shader has, in the order it has them: the lamps,
;the table of what a colour is of, what space is drawn of, and the sheets
;that are laid on. A world's buffers are after them, (vox-reads)
(enums +vox_slot 0
	(enum lamps colours sky planet_map planet_info planet_cloud panels marble walls road wood))

;what is run to make a world, in this order
(enums +vox_make 0
	(enum lamps carve cells inks leans room_x room_y room_z marks seen pieces facets cell_sums split_sums piece_sums facet_sums pack pack_dists pack_leans splits split_prints split_links split split_dists solids))

;how many rows and how wide each grid is, a +vox_map each
(defq vox_sizes (list (list +vox_wide +vox_high) (list +vox_cells_wide +vox_cells_high) (list +vox_wide +vox_high) (list +vox_leans_wide +vox_leans_high)
		(list +vox_lamps_wide +vox_lamps) (list (* +vox_pieces +vox_pieces) +vox_pieces)
		(list (/ +vox_cells_wide +vox_group) +vox_cells_high) (list (/ (* +vox_pieces +vox_pieces) +vox_group) +vox_pieces))
	;and of each run, a +vox_make: its kernel, the grid what it makes is laid
	;out as, which runs before it it reads, and what it is told but the world
	vox_makers (list
		(list "lamps.shader" +vox_map_lamps '() '())
		(list "carve.shader" +vox_map_voxels (list +vox_make_lamps) '())
		(list "cells.shader" +vox_map_cells (list +vox_make_carve +vox_make_lamps) '())
		(list "inks.shader" +vox_map_inks (list +vox_make_cells +vox_make_lamps) '())
		(list "leans.shader" +vox_map_leans (list +vox_make_lamps) '())
		(list "room.shader" +vox_map_cells (list +vox_make_cells +vox_make_cells) (list (list 'axis +vox_axis_x)))
		(list "room.shader" +vox_map_cells (list +vox_make_cells +vox_make_room_x) (list (list 'axis +vox_axis_y)))
		(list "room.shader" +vox_map_cells (list +vox_make_cells +vox_make_room_y) (list (list 'axis +vox_axis_z)))
		(list "marks.shader" +vox_map_cells (list +vox_make_room_z +vox_make_carve) '())
		(list "seen.shader" +vox_map_cells (list +vox_make_marks) '())
		(list "pieces.shader" +vox_map_pieces (list +vox_make_seen) (list (list 'asks_of +vox_mark_seen) (list 'reach_far (const (n2d 15)))))
		(list "pieces.shader" +vox_map_pieces (list +vox_make_seen) (list (list 'asks_of (+ +vox_mark_seen +vox_mark_faceted)) (list 'reach_far +double_0)))
		(list "sums.shader" +vox_map_cell_groups (list +vox_make_marks) '((splits 0)))
		(list "sums.shader" +vox_map_cell_groups (list +vox_make_marks) '((splits 1)))
		(list "sums.shader" +vox_map_piece_groups (list +vox_make_pieces) '((splits 0)))
		(list "sums.shader" +vox_map_piece_groups (list +vox_make_facets) '((splits 0)))
		;what each has to keep first, (vox-pack), then what it is packed of
		(list "pack.shader" +vox_map_cells (list +vox_make_marks +vox_make_room_z +vox_make_carve +vox_make_inks) '())
		(list "pack_dists.shader" +vox_map_pieces (list +vox_make_pieces +vox_make_lamps) '())
		(list "pack_leans.shader" +vox_map_pieces (list +vox_make_facets +vox_make_leans) '())
		;and what a cell that is split has, put in the pool, (vox-splits)
		(list "splits.shader" +vox_map_cells (list +vox_make_marks) '())
		(list "split_prints.shader" +vox_map_cells (list +vox_make_lamps) '())
		(list "split_links.shader" +vox_map_cells (list) '())
		(list "split.shader" +vox_map_cells (list +vox_make_lamps) '())
		(list "split_dists.shader" +vox_map_cells (list +vox_make_lamps) '())
		;and what is solid of it, (vox-solids)
		(list "solids.shader" +vox_map_cells (list +vox_make_cells +vox_make_carve +vox_make_inks +vox_make_lamps) '()))
	;and of the three that pack, what (vox-pack) is given of each: the run, the one
	;that says how much each run of +vox_group keeps, the part of the world
	;it makes, its pool the one after, how many ints of that to each, and to
	;a unit of its pool, and how many units are in that before any
	vox_packers (list
		(list +vox_make_pack +vox_make_cell_sums +vox_part_tree 2 +vox_ints 0)
		(list +vox_make_pack_dists +vox_make_piece_sums +vox_part_dist_table 1 +vox_dist_ints 1)
		(list +vox_make_pack_leans +vox_make_facet_sums +vox_part_lean_table 1 +vox_piece_ints 1))
	;the kernels once built, a (program kernel pace) each
	vox_kernels (list))

(defun vox-kernels ()
	; (vox-kernels) -> ((program kernel pace) ...)
	;the makers on this node's GPU, built the once, a kernel :nil for one
	;its driver can not build in a while, the field is a big one
	(if (empty? vox_kernels)
		(setq vox_kernels (map (lambda ((file &ignore))
				(defq program (shader-load (cat +vox_root file)))
				(list program (shader-gpu-kernel-tried program) (list +sh_piece_least))) vox_makers)))
	vox_kernels)

(defun vox-kernels-free ()
	; (vox-kernels-free)
	(each (lambda ((& kernel &ignore)) (if kernel (gpu-kernel-free kernel))) vox_kernels)
	(setq vox_kernels (list)))

(defun vox-shared (w h)
	; (vox-shared w h) -> canvas
	;a picture in memory the GPU's child reads too
	(ifn (canvas-shared w h 1) (throw "Voxel, no shared memory for a picture !" (list w h))))

(defun vox-block (canvas)
	; (vox-block canvas) -> buf
	;the ints of a picture
	(pixmap-buf (getf canvas +canvas_pixmap 0)))

(defun vox-ints (n)
	; (vox-ints num) -> :nil | buf
	;so many ints, 0 all, that the GPU's child reads too
	(buf (* n +int_size)))

(defun vox-deep (world)
	; (vox-deep world) -> world
	;the first piece of how far off its surface is and of its leans, that all
	;not kept lead to: as deep in it as can be said
	(enum-bind +vox_part world dist_pool lean_pool)
	(times +vox_dist_ints (buf-set dist_pool (* (!) +int_size) +type_int 0))
	(times +vox_piece_ints (buf-set lean_pool (* (!) +int_size) +type_int +vox_lean_deep))
	world)

(defun vox-world ()
	; (vox-world) -> (canvas buf buf buf buf buf buf buf num)
	;one with nothing in it, a +vox_part each
	(defq bufs (map (const vox-ints) (list (* +vox_cells_wide +vox_cells_high 2) +vox_ints (* +vox_pieces +vox_pieces +vox_pieces) +vox_dist_ints
		(* +vox_pieces +vox_pieces +vox_pieces) +vox_piece_ints))
		solids (vox-ints (* +vox_solid_wide +vox_solids +vox_solids)))
	(unless (and solids (every (const identity) bufs)) (throw "Voxel, no shared memory for a world !" bufs))
	(vox-deep (cat (list (vox-shared +vox_lamps_wide +vox_lamps)) bufs (list solids 0))))

(defun vox-reads (world)
	; (vox-reads world) -> ((buf gen) ...)
	;its buffers, as a draw has them, (Render-tris)
	(map! (# (list %0 (elem-get world +vox_part_gen))) (list world) +vox_part_tree +vox_part_solids))

(defun vox-keep (world part from n)
	; (vox-keep world part buffer num) -> :nil | buf
	;so many ints of a buffer of the GPU's put in a part of a world, in the
	;block it has if that is as big. :nil if there is no memory for it
	(defq block (elem-get world part))
	(if (/= (buf-size block) (* n +int_size)) (setq block (vox-ints n)))
	(when (and block (gpu-read from 0 (* n +int_size) block 0))
		(elem-set world part block)
		block))

(defun vox-starts (sums groups before)
	; (vox-starts buffer num num) -> (:nil | str num)
	;where each run of +vox_group begins, of how many each has, a sums.shader's,
	;so many before the first; and how many there are of all
	(defq kept (gpu-read sums 0 (* groups +int_size)) begins (str-alloc (* groups +int_size)) all before)
	(when kept
		(times groups
			(set-int begins (* (!) +int_size) all)
			(setq all (+ all (get-uint kept (* (!) +int_size))))))
	(list (if kept begins) all))

(defun vox-run (run vals n bufs)
	; (vox-run make vals num (buffer ...))
	;one of the vox_makers run for so many, told those and with those buffers
	(bind '(program kernel pace) (elem-get (vox-kernels) run))
	(shader-gpu-run-paced program kernel (shader-pack program (cat vals (last (elem-get vox_makers run)))) 0 n bufs pace))

(defun vox-same (prints n)
	; (vox-same str num) -> (firsts whiches)
	;of so many, by two ints of each that are the same only if they are: the
	;first of each kind, and of which kind each is, strs of ints
	(defq kinds (Fmap 1021) firsts (list) whiches (str-alloc (* n +int_size)))
	(each (lambda (print_of)
			(unless (defq kind (. kinds :find print_of))
				(. kinds :insert print_of (setq kind (length firsts)))
				(push firsts (!)))
			(set-int whiches (* (!) +int_size) kind))
		(partition prints (* 2 +int_size)))
	(list firsts whiches))

(defun vox-splits (bufs vals)
	; (vox-splits bufs vals) -> :nil | (num num splits firsts places)
	;the cells that are split: how many there are, and how many that are not
	;the same as one before, a buffer of which cells they are, another of which
	;the first of each kind are, and of which kind each is
	(enum-bind +vox_make bufs marks lamps cells split_sums)
	(defq n (reduce (const *) (elem-get vox_sizes +vox_map_cells)) groups (/ n +vox_group))
	(bind '(begins all) (vox-starts split_sums groups 0))
	(cond
		((not begins) :nil)
		((= all 0) (list 0 0))
		(:t (defq made (map (# (gpu-buffer (* %0 +int_size))) (list groups all (* 2 all) all all)))
			(bind '(starts splits prints firsts places) made)
			(cond
				((every (const identity) made)
					(gpu-write starts 0 begins)
					(vox-run +vox_make_splits vals n (list marks starts splits))
					(vox-run +vox_make_split_prints vals all (list splits lamps cells prints))
					(bind '(first_of whiches) (vox-same (gpu-read prints 0 (* 2 all +int_size)) all))
					(defq cells_of (gpu-read splits 0 (* all +int_size)))
					(gpu-write firsts 0 (apply (const cat) (map (# (slice cells_of (* %0 +int_size) (* (inc %0) +int_size))) first_of)))
					(each (const gpu-buffer-free) (list starts prints))
					(list all (length first_of) splits firsts places whiches))
				(:t (each (# (if %0 (gpu-buffer-free %0))) made) :nil)))))

(defun vox-split (bufs vals (all kinds &optional splits firsts places whiches) begin top pool)
	; (vox-split bufs vals splits num buffer buffer)
	;what each kind of cell that is split has, put in the pool of the tree
	;from there on, and where it is in the tree for each that is of it
	(when (> all 0)
		(enum-bind +vox_make bufs lamps carve inks)
		(times all (set-int whiches (* (!) +int_size) (+ begin (* +vox_split_units (get-uint whiches (* (!) +int_size))))))
		(gpu-write places 0 whiches)
		(defq vals (cat vals (list (list 'begin begin))))
		(vox-run +vox_make_split_links vals all (list splits places top))
		(vox-run +vox_make_split vals (* kinds 8) (list firsts carve inks lamps pool))
		(vox-run +vox_make_split_dists vals (* kinds +vox_split_rows) (list firsts lamps pool))
		(each (const gpu-buffer-free) (list splits firsts places))))

(defun vox-pack (world bufs scene (run sums part top_ints unit_ints before))
	; (vox-pack world bufs scene packer) -> :t | :nil
	;a table and its pool, one of the vox_packers, made of what the runs
	;before it have, and put in the world. Where each run of +vox_group
	;begins in the pool is worked out here, of how much each keeps
	(bind '(& map_at (marks &rest reads) &ignore) (elem-get vox_makers run))
	(bind '(w h) (elem-get vox_sizes map_at))
	(defq n (* w h) groups (/ n +vox_group) vals (list (list 'scene scene)))
	(bind '(begins all) (vox-starts (elem-get bufs sums) groups before))
	;the tree's has what its cells that are split keep after the rest
	(defq splits (if (= run +vox_make_pack) (vox-splits bufs vals) '(0 0)) units (+ all (* +vox_split_units (ifn (second splits) 0)))
		;a world that keeps none has a pool of one all the same
		ints (* (max units 1) unit_ints) made (map (# (gpu-buffer (* %0 +int_size))) (list groups (* n top_ints) ints)) ok :nil)
	(bind '(starts top pool) made)
	(and begins splits (every (const identity) made)
		(gpu-write starts 0 begins)
		(vox-run run vals n (cat (list (elem-get bufs marks) starts) (map (# (elem-get bufs %0)) reads) (list top pool)))
		(progn (vox-split bufs vals splits all top pool) :t)
		(vox-keep world part top (* n top_ints))
		(vox-keep world (inc part) pool ints)
		(setq ok :t))
	(each (# (if %0 (gpu-buffer-free %0))) made)
	ok)

(defun vox-solids (world bufs scene)
	; (vox-solids world bufs scene) -> :nil | buf
	;what of it is solid to what moves in it, a bit each, put in the world
	(defq n (* +vox_solid_wide +vox_solids +vox_solids) opens (gpu-buffer (* +vox_mats +int_size)) solids (gpu-buffer (* n +int_size)) told (str-alloc (* +vox_mats +int_size)) out :nil)
	(when (and opens solids)
		(each (# (set-int told (* (!) +int_size) (if %0 1 0))) *vox_open*)
		(gpu-write opens 0 told)
		(vox-run +vox_make_solids (list (list 'scene scene)) n
			(cat (map (# (elem-get bufs %0)) (third (elem-get vox_makers +vox_make_solids))) (list opens solids)))
		(setq out (vox-keep world +vox_part_solids solids n)))
	(each (# (if %0 (gpu-buffer-free %0))) (list opens solids))
	out)

(defun vox-carve (world scene)
	; (vox-carve world scene) -> :t | :nil
	;a world, a +vox_scene, carved on the GPU and packed, put in place of the
	;one there, that no frame may be reading, the node's other tasks given
	;their turns meanwhile. :nil if there is no GPU that can, or it has not
	;the memory
	(defq kernels (vox-kernels) bufs (list) ok (if (every (const second) kernels) :t) canvas (elem-get world +vox_part_lamps))
	(each! (lambda ((program kernel pace) (& map_at reads told))
			(bind '(w h) (elem-get vox_sizes map_at))
			(defq n (* w h) out (if ok (gpu-buffer (* n +int_size))))
			(when (setq ok (if out :t))
				(push bufs out)
				;one that a driver would not build says so only now
				(setq ok (shader-gpu-run-paced program kernel (shader-pack program (cat (list (list 'scene scene)) told))
					0 n (push (map (# (elem-get bufs %0)) reads) out) pace))))
		(list kernels vox_makers) 0 +vox_make_pack)
	(when (setq ok (and ok (every (# (vox-pack world bufs scene %0)) vox_packers) (vox-solids world bufs scene)
				(gpu-read (elem-get bufs +vox_make_lamps) 0 (* +vox_lamps_wide +vox_lamps +int_size) (vox-block canvas) 0) :t))
		(def canvas :picture_gen (inc (ifn (get :picture_gen canvas) 0)))
		(vox-deep world)
		(elem-set world +vox_part_gen (inc (elem-get world +vox_part_gen))))
	(each (const gpu-buffer-free) bufs)
	ok)

(defun vox-colours (stuffs)
	; (vox-colours ((of rgb mirrors gloss glow strong finish) ...)) -> canvas
	;a picture of what each attribute is of, *vox_stuffs*, a row of it to each
	;+vox_row
	(defq canvas (vox-shared +vox_mats +vox_row_size) block (vox-block canvas))
	(each (lambda ((of rgb mirrors gloss glow strong finish))
			(buf-set block (* (+ of (* +vox_row_light +vox_mats)) +int_size) +type_uint (logior glow (<< strong +vox_strong_at) (<< finish +vox_finish_at)))
			(buf-set block (* (+ of (* +vox_row_shade +vox_mats)) +int_size) +type_uint (logior rgb (<< mirrors +vox_mirrors_at) (<< gloss +vox_gloss_at)))) stuffs)
	canvas)

(defun vox-int (block i)
	; (vox-int buf num) -> num
	;one of its ints
	(buf-get block (* i +int_size) +type_uint))

(defun vox-cell-index (cx cy cz)
	; (vox-cell-index cx cy cz) -> num
	;which of them all a cell is, as (cell-index) of ./layout.shader says
	(+ cx (* (logand cz +vox_slices_low) +vox_cells) (* (+ cy (* (>> cz +vox_slices_bits) +vox_cells)) +vox_cells_wide)))

(defun vox-block? (world x y z)
	; (vox-block? world x y z) -> :t | :nil
	;is what is there solid to what moves, a place in it that goes round the cube
	(bind '(x y z) (map (# (/ (logand %0 +vox_low) +vox_solid)) (list x y z)))
	(bits? (vox-int (elem-get world +vox_part_solids) (+ (/ x +vox_int_bits) (* +vox_solid_wide (+ y (* z +vox_solids))))) (<< 1 (% x +vox_int_bits))))

(defun vox-solid? (world x y z)
	; (vox-solid? world x y z) -> :t | :nil
	;is there a voxel there, one that is not gone through. A place goes round
	;the cube
	(bind '(x y z) (map (# (logand %0 +vox_low)) (list x y z)))
	(enum-bind +vox_part world tree pool)
	(defq at (* 2 (vox-cell-index (>> x +vox_cell_bits) (>> y +vox_cell_bits) (>> z +vox_cell_bits)))
		head (vox-int tree at) kept (vox-int tree (inc at)) place (* (logand kept +vox_place_low) +vox_ints)
		in_cell (+ (logand (>> z 1) 1) (logand (>> x 1) 2) (logand y 4) (<< (logand z 4) 1))
		bit (<< 1 (+ (logand x +vox_px_low) (<< (logand y +vox_px_low) +vox_bit_y_at) (<< (logand z 1) +vox_bit_z_at))))
	;none of its blocks have any, or voxels are kept and it is not one of them
	(unless (or (= (logand (>> head +vox_blocks_at) +vox_byte) 0)
			(and (bits? kept +vox_has_voxels) (not (bits? (vox-int pool (+ place in_cell)) bit))))
		(defq inked (and (bits? kept +vox_has_inks) (bits? (vox-int pool (+ place in_cell (if (bits? kept +vox_has_voxels) +vox_ints 0))) bit)))
		(not (elem-get *vox_open* (logand (if inked (>> head +vox_ink_at) head) +vox_byte)))))
