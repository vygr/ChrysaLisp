(report-header "Voxel's worlds: carved a cell at a time on the CPU, their lamps, and what a ray through them sees")

(import "tests/lib/gpu/shaders/shade_kit.inc")
(import "apps/demos/voxel/grid.inc")

(defq vg_pictures (vox-pictures) vg_colours (vox-colours *vox_stuffs*) vg_lamp (shader-load (cat +vox_root "lamp.shader"))
	vg_way (doubles +double_0 +double_0 +double_1) vg_none (doubles +double_0 +double_0 +double_0))
(bind '(vg_off vg_of vg_out vg_index) (map (# (shader-vp-func vg_lamp %0)) '(world-off world-of lamp-off lamp-index)))

(defq +vg_down 32 +vg_rooms (* +vox_lamps +vox_lamps +vox_lamps)
	;what the kernels are given, a +vox_map each: the pictures as far down as
	;+vg_down cells, all the cube of 256 voxels up and 128 deep is in that
	vg_blocks (map (const str-alloc) (list (* +vox_wide 4 +vg_down +int_size) (* +vox_cells_wide +vg_down +int_size)
		(* +vox_wide 4 +vg_down +int_size) +int_size (* +vg_rooms +int_size))))

(defun vg-block (map_at)
	; (vg-block map_at) -> str
	(elem-get vg_blocks map_at))

(defun vg-keep (map_at from n)
	; (vg-keep map_at from n)
	;so many ints a kernel made, from one on, put in the picture
	(defq made (vg-block map_at) kept (vox-block (elem-get vg_pictures map_at)))
	(while (> n 0)
		(buf-set kept (* from +int_size) +type_uint (get-uint made (* from +int_size)))
		(++ from)
		(-- n)))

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
	(vox-int vg_pictures +vox_map_lamps (* (vg_index (vg-place x y z)) +int_size)))

(assert-list-eq "a picture for each map, and a maker for each run" (list +vox_map_size +vox_make_size) (list (length vox_sizes) (length vox_makers)))
(assert-true "each maker reads only what is made before it" (every (lambda ((& & & reads &ignore)) (defq run (!)) (every (# (< %0 run)) reads)) vox_makers))

;the lamps of each world: some, each all in the open, and what glows round it in its own room
(defq vg_lamps (vg-kernel "lamps.shader") vg_field (shader-vp-func vg_lamp 'field))
(defun vg-lamps-of (scene)
	; (vg-lamps-of scene) -> ((num room) ...)
	(vg-run vg_lamps (list (list 'scene scene)) 0 +vg_rooms (list (vg-block +vox_map_lamps)))
	(vg-keep +vox_map_lamps 0 +vg_rooms)
	(defq out (list) i 0)
	(while (< i +vg_rooms)
		(if (/= (defq lamp (vox-int vg_pictures +vox_map_lamps (* i +int_size))) 0) (push out (list lamp i)))
		(++ i))
	out)

(defun vg-lamp-at ((lamp i))
	; (vg-lamp-at (lamp i)) -> (x y z)
	(list (+ (* (logand i +vox_lamps_low) +vox_lamp_room) (logand lamp +vox_lamp_place))
		(+ (* (>> i (* 2 +vox_lamps_bits)) +vox_lamp_room) (logand (>> lamp +vox_lamp_y_at) +vox_lamp_place))
		(+ (* (logand (>> i +vox_lamps_bits) +vox_lamps_low) +vox_lamp_room) (logand (>> lamp +vox_lamp_z_at) +vox_lamp_place))))

(each (lambda (scene)
		(defq hung (vg-lamps-of scene))
		(assert-true (cat "world " (str (inc scene)) " has lamps, and rooms that have none") (< 10 (length hung) +vg_rooms))
		(assert-true "each is of what lights, and glows in the air of its own room" (every (lambda ((lamp &ignore))
			(and (> (elem-get (elem-get *vox_stuffs* (logand (>> lamp +vox_lamp_of_at) +vox_byte)) +vox_stuff_strong) 0)
				(every (# (<= +vox_lamp_halo (logand (>> lamp %0) +vox_lamp_place) (- +vox_lamp_room +vox_lamp_halo))) (list 0 +vox_lamp_y_at +vox_lamp_z_at)))) hung))
		(assert-true "and hangs clear of what is there" (every (# (> (vg_field (apply (const vg-place) (vg-lamp-at %0)) scene) +double_0)) hung)))
	(list +vox_scene_isles +vox_scene_caves +vox_scene_towers +vox_scene_noise +vox_scene_shapes +vox_scene_halls +vox_scene_station +vox_scene_chapel +vox_scene_library))

;a cell carved, coloured and inked, and each of its voxels asked for
(defq vg_carve (vg-kernel "carve.shader") vg_cells (vg-kernel "cells.shader") vg_inks (vg-kernel "inks.shader"))
(defun vg-cell (scene cx cy cz)
	; (vg-cell scene cx cy cz) -> num
	;the int of one, made
	(defq vals (list (list 'scene scene)) lamps (vg-block +vox_map_lamps)
		u (+ cx (* (logand cz +vox_slices_low) +vox_cells)) v (+ cy (* (>> cz +vox_slices_bits) +vox_cells)))
	(defq rows (map (# (+ (* (+ (* v 4) %0) +vox_wide) (* u 4))) '(0 1 2 3)))
	(each (lambda (from)
		(vg-run vg_carve vals from 4 (list lamps (vg-block +vox_map_voxels)))
		(vg-keep +vox_map_voxels from 4)) rows)
	(vg-run vg_cells vals (+ (* v +vox_cells_wide) u) 1 (list (vg-block +vox_map_voxels) lamps (vg-block +vox_map_cells)))
	(vg-keep +vox_map_cells (+ (* v +vox_cells_wide) u) 1)
	(each (lambda (from)
		(vg-run vg_inks vals from 4 (list (vg-block +vox_map_cells) lamps (vg-block +vox_map_inks)))
		(vg-keep +vox_map_inks from 4)) rows)
	(vox-int vg_pictures +vox_map_cells (* (+ (* v +vox_cells_wide) u) +int_size)))

(defun vg-right (scene cx cy cz)
	; (vg-right scene cx cy cz) -> (some_there wrong)
	;how many voxels of a cell are there, and how many are not as the field has it
	(defq there 0 wrong 0 lamp (vg-lamp-in (* cx +vox_cell) (* cy +vox_cell) (* cz +vox_cell)) i 0)
	(while (< i (* +vox_cell +vox_cell +vox_cell))
		(defq x (+ (* cx +vox_cell) (logand i 7)) y (+ (* cy +vox_cell) (logand (>> i 3) 7)) z (+ (* cz +vox_cell) (>> i 6))
			in (< (vg_off (vg-place x y z) scene lamp) +double_0))
		(if in (++ there))
		(if (nql in (vox-solid? vg_pictures x y z)) (++ wrong))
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
(defq vg_room (vg-kernel "room.shader") vg_from (str-alloc (* +vox_cells_wide +vox_cells_high +int_size)) vg_rooms (str-alloc (length vg_from)))
(set-int vg_from (* 40 +int_size) 1)
(vg-run vg_room (list (list 'axis +vox_axis_x)) 0 +vox_cells (list vg_from vg_from vg_rooms))
(assert-list-eq "a cell's room, by how far off it is, no more than the most" (list 0 1 1 5 +vox_room_most +vox_room_most)
	(map (# (get-uint vg_rooms (* %0 +int_size))) '(40 39 41 45 60 100)))

;the way out of a block, packed in 32 bits and back
(defq vg_lean (shader-from-text (cat (shader-text (cat +vox_root "lean.shader"))
	"\n(defun there :vec4 (:vec3 way :float off) (defq p (lean-pack way off)) (lean-unpack (logand p 255) (logand (>> p 8) 255) (logand (>> p 16) 255) (logand (>> p 24) 255)))\n"))
	vg_back (shader-vp-func vg_lean 'there))
(assert-true "a way comes back as it was, any way it points" (every (lambda (way)
	(defq way (vec-norm (apply (const doubles) (map (const n2d) way))))
	(sk-near? (map (const n2q) (push (map! (# %0) (list way)) +double_3)) (map (const n2q) (vg_back way +double_3)) 0.1))
	'((0 1 0) (0 -1 0) (1 0 0) (0 0 -1) (1 2 3) (-3 1 -2) (2 -5 -1) (-1 -1 -1))))
