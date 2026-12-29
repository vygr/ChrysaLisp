(report-header "Voxel's names: its sizes fit one another, and the shaders have them as Lisp does")

(import "tests/lib/gpu/shaders/shade_kit.inc")
(import "apps/demos/voxel/names.inc")

(defun vn-power? ((n low bits))
	; (vn-power? (n low bits)) -> :t | :nil
	;is it a power of 2, the bits below it as said, and how many as said
	(and (= n (<< 1 bits)) (= low (dec n))))
(assert-true "each size that is a mask and a shift too is all three" (every (const vn-power?) (list
	(list +vox_wide +vox_wide_low +vox_wide_bits) (list +vox_cells_wide +vox_cells_wide_low +vox_cells_wide_bits)
	(list +vox_leans_wide +vox_leans_wide_low +vox_leans_wide_bits) (list +vox_lamps +vox_lamps_low +vox_lamps_bits)
	(list +vox_lamp_room +vox_lamp_place +vox_lamp_bits) (list +vox_px +vox_px_low +vox_px_bits)
	(list +vox_piece +vox_piece_low +vox_piece_bits) (list +vox_pieces +vox_pieces_low +vox_pieces_bits)
	(list +vox_dist_piece +vox_dist_piece_low +vox_dist_piece_bits))))
(assert-list-eq "the pieces fill the cube, of blocks and of how far off, that a byte to each" (list +vox_blocks +vox_side +vox_dists (dec +vox_dists) (* +vox_dist_piece +vox_dist_piece +vox_dist_piece))
	(list (* +vox_pieces +vox_piece) (* +vox_dists +vox_dist) (* +vox_pieces +vox_dist_piece) +vox_dists_low (* +vox_dist_ints +int_size)))
(assert-list-eq "and the masks are of the sizes they go with" (list +vox_low +vox_cells_low +vox_blocks_low +vox_cell (* +vox_cell +vox_cell +vox_cell))
	(list (dec +vox_side) (dec +vox_cells) (dec +vox_blocks) (<< 1 +vox_cell_bits) (* +vox_ints +vox_int_bits)))
(assert-list-eq "the cube is so many cells, blocks and rooms each way" (list +vox_side +vox_side +vox_side)
	(list (* +vox_cells +vox_cell) (* +vox_blocks +vox_block) (* +vox_lamps +vox_lamp_room)))
(assert-list-eq "a pixel for each int of the cube, each cell, block and room"
	(list (* +vox_side +vox_side (/ +vox_side 32)) (* +vox_cells +vox_cells +vox_cells) (* +vox_blocks +vox_blocks +vox_blocks) (* +vox_lamps +vox_lamps +vox_lamps))
	(list (* +vox_wide +vox_high) (* +vox_cells_wide +vox_cells_high) (* +vox_leans_wide +vox_leans_high) (* +vox_lamps_wide +vox_lamps)))
(assert-list-eq "as many slices across a picture as it is wide" (list +vox_cells_wide +vox_leans_wide)
	(list (* +vox_cells (inc +vox_slices_low)) (* +vox_blocks (inc +vox_leans_slices_low))))
(assert-true "a colour is a byte, and there is room for all there are" (<= +vox_mat_size +vox_mats 256))
(assert-true "a lamp's light goes no further than the rooms beside its own, and its glow is in its room"
	(and (< +vox_lamp_reach +vox_lamp_room) (< +vox_lamp_big +vox_lamp_halo (/ +vox_lamp_room 2))))
(assert-list-eq "the shaders have them as Lisp does" (list +vox_side +vox_scene_shapes +vox_mat_lit +vox_is_smooth +vox_face_within +vox_look_steps +vox_gloss_at)
	(sk-numbers "apps/demos/voxel/names.inc" '("+vox_side" "+vox_scene_shapes" "+vox_mat_lit" "+vox_is_smooth" "+vox_face_within" "+vox_look_steps" "+vox_gloss_at")
		"tests/scratch/vox_names.shader"))
