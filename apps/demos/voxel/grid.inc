;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, its world: its pictures in shared memory, the voxels, their
; cells, which are ink, how each block leans and the lamps, laid out as
; ./names.inc says, that the GPU carves and the frame's shader looks through.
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
	(,+vox_mat_slate 0x4a5666 0 7 0 0 ,+vox_finish_clad)
	(,+vox_mat_oak 0x6b4226 0 6 0 0 0)
	(,+vox_mat_lead 0x14161a 0 4 0 0 0)
	(,+vox_mat_taper 0xe0a060 0 0 255 ,+vox_strong_taper ,+vox_finish_nightly)
	(,+vox_mat_walnut 0x6a4026 0 8 0 0 0)
	(,+vox_mat_parquet_dark 0x4c2814 3 12 0 0 0)
	(,+vox_mat_parquet_pale 0x8a5a2e 3 12 0 0 0)
	(,+vox_mat_brass 0xe0a83c 5 12 0 0 0)
	(,+vox_mat_carpet 0x6e1420 0 0 0 0 0)
	(,+vox_mat_reading_lamp 0xffb45c 0 0 255 ,+vox_strong_candle 0)
	(,+vox_mat_bound_red 0x7c1e1a 0 6 0 0 0)
	(,+vox_mat_bound_green 0x1e4c34 0 6 0 0 0)
	(,+vox_mat_bound_blue 0x263c6c 0 6 0 0 0)
	(,+vox_mat_bound_plum 0x5c3a70 0 6 0 0 0)
	(,+vox_mat_bound_tan 0xa06c38 0 6 0 0 0)
	(,+vox_mat_bound_cream 0xdccca4 0 3 0 0 0)
	(,+vox_mat_ruby 0xf02030 0 15 0 0 ,+vox_finish_clear)
	(,+vox_mat_sapphire 0x2c50ff 0 15 0 0 ,+vox_finish_clear)
	(,+vox_mat_emerald 0x20c060 0 15 0 0 ,+vox_finish_clear)
	(,+vox_mat_amber 0xffb428 0 15 0 0 ,+vox_finish_clear)
	(,+vox_mat_violet 0xa848f0 0 15 0 0 ,+vox_finish_clear)
	(,+vox_mat_opal 0xfff4dc 0 15 0 0 ,+vox_finish_clear))))

;which of them whoever flies goes through: none, and what is clear
(defq *vox_open* (map (# (or (= (first %0) +vox_mat_none) (bits? (last %0) +vox_finish_clear))) *vox_stuffs*))

;the pictures the frame's shader has, in the order it has them: a world's,
;the table of what a colour is of, what space is drawn of, and the sheets
;that are laid on
(enums +vox_slot 0
	(enum voxels cells inks leans lamps colours sky planet_map planet_info planet_cloud panels marble walls road))

;what is run to make a world, in this order
(enums +vox_make 0
	(enum lamps carve cells inks leans room_x room_y room_z))

;how wide and high each picture is, a +vox_map each
(defq vox_sizes (list (list +vox_wide +vox_high) (list +vox_cells_wide +vox_cells_high) (list +vox_wide +vox_high) (list +vox_leans_wide +vox_leans_high)
		(list +vox_lamps_wide +vox_lamps))
	;and of each run, a +vox_make: its kernel, the picture what it makes is laid
	;out as, whether it is that picture, which runs before it it reads, and
	;what it is told but the world
	vox_makers (list
		(list "lamps.shader" +vox_map_lamps :t '() '())
		(list "carve.shader" +vox_map_voxels :t (list +vox_make_lamps) '())
		(list "cells.shader" +vox_map_cells :nil (list +vox_make_carve +vox_make_lamps) '())
		(list "inks.shader" +vox_map_inks :t (list +vox_make_cells +vox_make_lamps) '())
		(list "leans.shader" +vox_map_leans :t (list +vox_make_lamps) '())
		(list "room.shader" +vox_map_cells :nil (list +vox_make_cells +vox_make_cells) (list (list 'axis +vox_axis_x)))
		(list "room.shader" +vox_map_cells :nil (list +vox_make_cells +vox_make_room_x) (list (list 'axis +vox_axis_y)))
		(list "room.shader" +vox_map_cells :t (list +vox_make_cells +vox_make_room_y) (list (list 'axis +vox_axis_z))))
	;the kernels once built, a (program kernel pace) each
	vox_kernels (list))

(defun vox-kernels ()
	; (vox-kernels) -> ((program kernel pace) ...)
	;the makers on this node's GPU, built the once
	(if (empty? vox_kernels)
		(setq vox_kernels (map (lambda ((file &ignore))
				(defq program (shader-load (cat +vox_root file)))
				(list program (shader-gpu-kernel program) (list +sh_piece_least))) vox_makers)))
	vox_kernels)

(defun vox-kernels-free ()
	; (vox-kernels-free)
	(each (lambda ((& kernel &ignore)) (if kernel (gpu-kernel-free kernel))) vox_kernels)
	(setq vox_kernels (list)))

(defun vox-shared (w h)
	; (vox-shared w h) -> canvas
	;a picture in memory the GPU's child reads too
	(ifn (canvas-shared w h 1) (throw "Voxel, no shared memory for a picture !" (list w h))))

(defun vox-pictures ()
	; (vox-pictures) -> (canvas ...)
	;all of them, with nothing in them
	(map (lambda ((w h)) (def (defq canvas (vox-shared w h)) :picture_gen 0) canvas) vox_sizes))

(defun vox-block (canvas)
	; (vox-block canvas) -> buf
	;the ints of a picture
	(pixmap-buf (getf canvas +canvas_pixmap 0)))

(defun vox-carve (pictures scene)
	; (vox-carve pictures scene) -> :t | :nil
	;a world, a +vox_scene, carved on the GPU and put in the pictures, the
	;node's other tasks given their turns meanwhile. :nil if there is no GPU
	;that can, or it has not the memory
	(defq kernels (vox-kernels) bufs (list) ok (if (every (const second) kernels) :t))
	(each (lambda ((program kernel pace) (& map_at kept reads told))
			(bind '(w h) (elem-get vox_sizes map_at))
			(defq n (* w h) out (if ok (gpu-buffer (* n +int_size))) canvas (elem-get pictures map_at))
			(when (setq ok (if out :t))
				(push bufs out)
				;one that a driver would not build says so only now
				(setq ok (shader-gpu-run-paced program kernel (shader-pack program (cat (list (list 'scene scene)) told))
					0 n (push (map (# (elem-get bufs %0)) reads) out) pace)))
			(when (and ok kept)
				(gpu-read out 0 (* n +int_size) (vox-block canvas) 0)
				(def canvas :picture_gen (inc (get :picture_gen canvas)))))
		kernels vox_makers)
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

(defun vox-int (pictures map at)
	; (vox-int pictures map at) -> num
	;an int of one of the pictures, a +vox_map, so many bytes in
	(buf-get (vox-block (elem-get pictures map)) at +type_uint))

(defun vox-solid? (pictures x y z)
	; (vox-solid? pictures x y z) -> :t | :nil
	;is there a voxel there, one that is not gone through. A place goes round
	;the cube
	(bind '(x y z) (map (# (logand %0 +vox_low)) (list x y z)))
	(defq cz (>> z +vox_cell_bits) cu (+ (>> x +vox_cell_bits) (* (logand cz +vox_slices_low) +vox_cells)) cv (+ (>> y +vox_cell_bits) (* (>> cz +vox_slices_bits) +vox_cells))
		u (+ (* cu +vox_px) (logand (>> z 1) 1) (logand (>> x 1) 2))
		v (+ (* cv +vox_px) (>> (logand y 4) 2) (>> (logand z 4) 1))
		at (* (+ (* v +vox_wide) u) +int_size)
		bit (+ (logand x +vox_px_low) (<< (logand y +vox_px_low) +vox_bit_y_at) (<< (logand z 1) +vox_bit_z_at)))
	(when (/= (logand (>> (vox-int pictures +vox_map_voxels at) bit) 1) 0)
		(defq cell (vox-int pictures +vox_map_cells (* (+ (* cv +vox_cells_wide) cu) +int_size))
			inked (logand (>> (vox-int pictures +vox_map_inks at) bit) 1))
		(not (elem-get *vox_open* (logand (if (= inked 0) cell (>> cell +vox_ink_at)) +vox_byte)))))
