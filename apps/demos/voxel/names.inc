;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, how its world is laid out, names only: ./grid.inc, which makes
; it, and the shaders that carve it and look at it import this.
;
; The world is a cube of voxels, a bit each, that is joined to itself at
; every face but those it ends at, +vox_ends, so a place in it is its low bits. A cell is 8 voxels each way, 16
; ints of 32 bits, an attribute to each: two colours, its paper and its
; ink, and a bit more to each voxel says which it is, ./inks.shader. Colour 0
; is none, such a voxel is seen through. A cell with nothing in it has none
; of its blocks, and says in its lowest byte how much room there is about
; it, ./room.shader, so a ray leaps through all that is empty at once.
;
; A cell is 8 blocks, of 4 voxels each way, 2 ints to a block: an int is a
; slab of 4 by 4 by 2, x the lowest of its bits, then y, then z. So two
; ints of 0 are 4 voxels each way to go through at once.
;
; It is carved in grids, laid out as pictures are, in rows of ints. An int
; of the voxels is 4 across and 4 down to a cell, and the slices of the cube along z are laid out 16
; across and 8 down. An int of the cells is a cell, laid out as they are.
;
; And of each block how what was carved truly lies there, ./leans.shader,
; slices of blocks 16 across and 16 down: a bit a voxel can not say it.
;
; What is kept of them, and looked through, is a tree, ./tree.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq
	;voxels the cube is each way, the bits of a place in it, and cells; and how
	;many voxels there are to a step of what the worlds are made by
	+vox_side 1024 +vox_low 1023 +vox_cells 128 +vox_cells_low 127 +vox_fine 2
	;how far is seen, all of it air by then
	+vox_far 896
	;the sides of a cube
	+vox_sides 6 +vox_sided 7 +vox_sided_on 8
	;voxels a cell is each way, and the bits of that, and a block, and ints to
	;a cell; and all of a byte, which much here is
	+vox_cell 8 +vox_cell_bits 3 +vox_block 4 +vox_ints 16 +vox_byte 0xff
	;ints a cell is each way in the grids of the voxels and the inks, an
	;int of 32 voxels each: 4 across x the lowest, 4 down y and 2 of z
	+vox_px 4 +vox_px_low 3 +vox_px_bits 2 +vox_int_bits 32 +vox_bit_y_at 2 +vox_bit_z_at 4
	;how wide each grid is, the bits of that, and how high, and how many
	;slices of the cube are across one, their number's bits
	+vox_wide 8192 +vox_wide_low 8191 +vox_wide_bits 13 +vox_high 4096
	+vox_cells_wide 2048 +vox_cells_wide_low 2047 +vox_cells_wide_bits 11 +vox_cells_high 1024
	+vox_slices_low 15 +vox_slices_bits 4
	;the most cells off anything the room of an empty one is looked for
	+vox_room_most 16
	;blocks the cube is each way, their grid's width and height, and how many
	;slices are across it; and how far off a surface a block says it is at
	;most, voxels
	+vox_blocks 256 +vox_blocks_low 255 +vox_leans_wide 4096 +vox_leans_wide_low 4095 +vox_leans_wide_bits 12 +vox_leans_high 4096
	+vox_leans_slices_low 15 +vox_leans_slices_bits 4 +vox_off_most 16
	;lamps the cube may have each way, the voxels of the room of each, how big
	;round one is and a small one, how far off it the air glows, which is all in its room, and
	;how far it lights, voxels, and the width of their picture
	+vox_lamps 8 +vox_lamps_low 7 +vox_lamps_bits 3 +vox_lamp_room 128 +vox_lamp_bits 7 +vox_lamp_big 8 +vox_lamp_least 5 +vox_lamp_halo 32 +vox_lamp_reach 124 +vox_lamps_wide 64
	;how wide a plot of the city is, how high its ground, and a floor of brick
	;and of the rest, in steps, that its windows wake by too
	+vox_plot 64 +vox_ground 8 +vox_brick_floor 12 +vox_slab_floor 8
	;what is solid to what moves is kept by so many voxels each way, how many of
	;those the cube is, and ints of them it is wide
	+vox_solid 2 +vox_solids 512 +vox_solid_wide 16
	;how many voxels the sheets of walls and of a road are across, whole cells
	+vox_walls_big 64 +vox_veins_round 5 +vox_road_big 32 +vox_wood_big 64
	;the colours of the attributes there may be
	+vox_mats 256)

;the rows of the table of them: its colour and how it shines, and its light,
;how much it glows, what it lights and how it is finished
(enums +vox_row 0
	(enum shade light))

;the worlds there are to carve
(enums +vox_scene 0
	(enum isles clock towers castle shapes halls station chapel works garden))

;what is about a world: air, or space with the sun and a planet in it
(enums +vox_sky 0
	(enum air space))

;which ways a world ends at the walls of the cube, x, up and z, with its sky
;past them; the ways it does not it goes round
(bits +vox_ends 0
	(bit x y z))
(defq +vox_ends_all (logior +vox_ends_x +vox_ends_y +vox_ends_z))

;what a shape of the world of them is
(enums +vox_shape 0
	(enum ball ring cube cut melt))

;which window of the chapel
(enums +vox_pane 0
	(enum aisle high east rose))

;what a cell is of, 0 none of anything
(enums +vox_mat 0
	(enum none grass earth rock moss sand red gold blue white dark glass chrome copper lacquer jade water)
	;the lamps that are hung about a world with none of its own
	(group hung (enum lamp_warm lamp_cool lamp_rose lamp_lime))
	(enum lit
		plaster marble candle moonlit lamp_plain pane panel panel_dark
		stone_white stone_green stone_cream stone_rose stone_blue stone_sand
		brick_red brick_buff brick_brown concrete concrete_pale window tarmac road_paint window_lit street_lamp clad_dark clad_pale
		bark leaf leaf_pale blossom blossom_pale yellow thrust lamp_work
		ashlar limestone slate oak lead taper)
	;a hall's wood, its brass and its lamps, and stone and tiles that have a
	;shine but are no mirrors, which are what a frame's time goes on
	(enum walnut walnut_up parquet_dark parquet_pale brass reading_lamp)
	(group satin (enum satin_white satin_cream satin_green))
	;the loose stones of a castle
	(group loose (enum loose_pale loose_dun))
	;dominoes, whose dots and line are hollows in them, ./lit.shader
	(group domino (enum domino_red domino_copper domino_gold domino_jade domino_blue domino_plum))
	;stained glass
	(enum ruby sapphire emerald amber violet opal))

;what is said of each of those, a row of *vox_stuffs*, ./grid.inc
(enums +vox_stuff 0
	(enum of rgb mirrors gloss glow strong finish))

;how a cell is: is all of it smooth, and if so is it round, or of flat faces
;that go on till they meet, at an edge, faceted. No bit is voxels as they are.
;And is it split, of voxels half as big, in eight cells of its own
(bits +vox_is 0
	(bit smooth faceted split))
(defq +vox_is_cut (+ +vox_is_smooth +vox_is_faceted))

;how what a voxel is of shines, over the 24 bits of its colour: how much it
;mirrors, and how sharp the sun is in it, 0 not at all, 4 bits each
(defq +vox_mirrors_at 24 +vox_gloss_at 28 +vox_shine_low 15
	;and in the row under that, over how much it glows, how strongly a lamp of
	;it lights, and what of that is 1
	+vox_strong_at 8 +vox_strong_1 16 +vox_strong_candle 100 +vox_strong_work 72 +vox_strong_taper 40
	;and over that how it is finished, the bits of +vox_finish
	+vox_finish_at 16)

;how what a voxel is of is finished: it is glass, seen through, tinted by its
;colour, and mirroring a little; or it is in panels, a hull's big ones or a
;tower's cladding, one to a cell; or polished stone, with veins, bricks, slabs
;of concrete or a road's stones; and nightly, what has its light only as it
;gets dark. That is all of its byte
(bits +vox_finish 0
	(bit clear panels veined bricks slabs grained nightly clad))
;and wood, by two of them that go together in nothing else: its grain along
;what it is of, or up it
(defq +vox_finish_wood (+ +vox_finish_veined +vox_finish_bricks) +vox_finish_wood_up (+ +vox_finish_veined +vox_finish_slabs))

;where each part of a lamp's int begins, a byte each: where in its room it
;hangs, x the lowest, and what it is of. A place in a room is less than a
;byte, and the bit over x's says it is a small one, that over y's that it is a
;lantern, a box a cell wide and two high, and no ball, and that over z's that
;such a box is a panel, two cells square and one thick: small, a box only has
;less of a glow in the air
(defq +vox_lamp_y_at 8 +vox_lamp_z_at 16 +vox_lamp_of_at 24 +vox_lamp_place (- +vox_lamp_room 1)
	+vox_lamp_small +vox_lamp_room +vox_lamp_box (<< +vox_lamp_small +vox_lamp_y_at) +vox_lamp_flat (<< +vox_lamp_small +vox_lamp_z_at))

;where each part of a cell's int begins, its paper the lowest: which of its
;blocks have any, how it is, and its ink
(defq +vox_blocks_at 8 +vox_is_at 16 +vox_ink_at 24)

;the tree of a world, ./tree.shader: two ints a cell, its own and where in the
;pool what is kept of it is, in units of a cell's 16 ints, with a bit for each
;of what is kept: its voxels, and after them its inks
(bits +vox_has 28
	(bit voxels inks split))
;a cell that is split keeps a block of so many of those units: its voxels and its inks as
;any other's, that are seen from far off, then two ints to each of the eight
;cells in it, as in the tree, then the voxels and the inks of each, half as
;big, and how far off the surface is, a byte each voxel each way, that many
;of them, from one before it to one past it, so many ints to a row of them,
;and so many rows
(defq +vox_split 2 +vox_split_low (- (* +vox_split +vox_side) 1) +vox_split_cells 2 +vox_split_first 3 +vox_split_dists_at 19 +vox_split_units 42
	+vox_split_dists 11 +vox_split_row 3 +vox_split_rows 121)
(defq +vox_place_low (- +vox_has_voxels 1)
	;the leans are kept by pieces of 4 blocks each way, 2 cells: how many
	;there are each way, their bits, and the ints of one
	+vox_piece 4 +vox_piece_low 3 +vox_piece_bits 2 +vox_piece_cells 2 +vox_pieces 64 +vox_pieces_low 63 +vox_pieces_bits 6 +vox_piece_ints 64
	;and how far off the surface is, a byte each this many voxels each way, by
	;the same pieces: how many the cube is across and a piece, and the ints of one
	+vox_dist 2 +vox_dists 512 +vox_dists_low 511 +vox_dist_piece 8 +vox_dist_piece_low 7 +vox_dist_piece_bits 3 +vox_dist_ints 128
	;how many cells, or pieces, are given their places in a pool at once
	+vox_group 256)

;what a cell of it has to keep, ./marks.shader, the first two as above, and
;whether it is full, is smooth, is faceted, can be seen, ./seen.shader, and is split
(bits +vox_mark 0
	(bit voxels inks full smooth faceted seen split))
(defq +vox_mark_kept (+ +vox_mark_voxels +vox_mark_inks) +vox_mark_split_at 6)

;where each part of how a block leans begins, 12 bits of the way across, 12
;down, and a byte of how far off; and one that is as deep in as can be said,
;which is all the first piece of the leans has, that all not kept lead to
(defq +vox_lean_y_at 12 +vox_lean_off_at 24 +vox_lean_deep 0x800800)

;the ways the room about a cell is looked for, a run each
(enums +vox_axis 0
	(enum x y z))

;the grids a world is made of, each laid out in rows: those above, and of the
;pieces of the leans, the runs of cells and the runs of pieces
(enums +vox_map 0
	(enum voxels cells inks leans lamps pieces cell_groups piece_groups))

;what a world is once made, in the order the frame's shader has them: the
;picture of its lamps, then its tree and the pool of that, the table of
;its pieces of how far off its surface is and those, and the same of its leans; then what of it
;is solid to what moves, ./solids.shader, that no frame reads; and how many times it was made
(enums +vox_part 0
	(enum lamps tree pool dist_table dist_pool lean_table lean_pool solids gen))

;what a ray came to a place by: a face of a voxel across x, y or z, none,
;or within one, at the surface that goes through it
(enums +vox_face 0
	(enum x y z none within))

;how the frame is drawn: all of it, with no shade from the sun, with no
;occlusion, neither and no mirrors, or how many steps its rays took
(enums +vox_look 0
	(enum all unshaded unoccluded plain steps))
