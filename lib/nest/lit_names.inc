;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A world of leaves as it is lit, names only: what its leaves are of, and
; what the shader of its frames, ./lit.shader, and the Lisp that gives it
; one, ./lit.inc, both say. Every length is in the one unit, 40 of them a metre.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq
	;how many things a ray meets at the most, how many times one in solid glass is turned back in by its sides, the
	;most rays a pixel has in a frame, and how many frames what is held still is the mean of
	+lit_meets_most 10 +lit_rounds_most 22 +lit_turns_most 6 +lit_rays_most 4 +lit_still_most 32
	;all of a byte
	+vox_byte 0xff
	;how big round a lamp is, how far off it the air glows, and how far it lights
	+vox_lamp_big 8 +vox_lamp_halo 32 +vox_lamp_reach 124
	;how far the sheets of walls, of veins, of a road and of wood are across. A world that goes
	;round is to be so many whole ones of each, or what is laid by the world jumps as its side
	;is gone over; the veins' alone is made to fit, ./given.shader
	+vox_walls_big 64 +vox_veins_big 200 +vox_road_big 32 +vox_wood_big 64
	;how far a floor's lines and a vault's are apart, and how big a tile is
	+vox_bay_big 128 +vox_tile_big 16
	;a city: how far apart its towers are and how many each way, how wide a road is, how high a
	;floor is and where the first of them is, over the shops; how wide a bay of a front of brick
	;is, of concrete and of cladding, and how many there are round a round one
	+vox_plot_big 160 +vox_plots 8 +vox_road_wide 48 +vox_floor_high 12 +vox_floor_first 18
	+vox_bay_brick 12 +vox_bay_concrete 16 +vox_bay_clad 8 +vox_bays_round 28
	;how far is seen in the air, and in a world that goes round, where the air has a thing
	;before it would be seen twice
	+vox_far 1600 +vox_far_round 896
	;how many stuffs there may be
	+vox_mats 256)

;the rows of the table of them: its colour and how it shines, and its light,
;how much it glows, what it lights and how it is finished. And of one of the palette's
;materials its other colour, over which kind it is, and how big its grain is, how rough it is
;and how much light goes on in it, a byte each
(enums +vox_row 0
	(enum shade light two worked))

;what a pass draws: the frame, or its edges over it; what was drawn with a ray more to every pixel; or
;what was, as it is
(enums +vox_drawn 0
	(enum frame still shown))

;what is about a world: air, or space with the sun and a planet in it
(enums +vox_sky 0
	(enum air space))

;what a leaf is of, 0 none of anything
(enums +vox_mat 0
	(enum none grass earth rock moss sand red gold blue white dark glass chrome copper lacquer jade water)
	;the lamps that are hung about a world with none of its own
	(group hung (enum lamp_warm lamp_cool lamp_rose lamp_lime))
	(enum lit
		plaster marble candle moonlit lamp_plain pane panel panel_dark
		stone_white stone_green stone_cream stone_rose stone_blue stone_sand
		brick_red brick_buff brick_brown concrete concrete_pale window tarmac road_paint window_lit street_lamp clad_dark clad_pale
		bark thrust lamp_work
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
	(enum ruby sapphire emerald amber violet opal)
	;red and white blocks by turns, and blue with white lines across it, ./lit.shader
	(enum chequer lined)
	;what is of others, by where in the world it is: a floor of tiles, a vault with
	;its ribs, and the streets of a city with what is painted on them, ./lit.shader
	(group worked (enum tiled vaulted street))
	;and so are the fronts of a city's towers, with all their windows: of brick, of concrete,
	;of cladding, and those that are round
	(group front (enum front_red front_buff front_brown front_concrete front_pale front_dark front_light front_round front_round_pale))
	;the leaves of trees, rough and mottled, ./lit.shader
	(group leafy (enum leaf leaf_pale blossom blossom_pale))
	;a car's paint, flakes of metal in it under a clear coat, lib/gpu/shaders/paint.shader
	(group coat (enum coat_red coat_white coat_blue coat_yellow coat_dark coat_silver coat_green))
	;a road's signals, and the lamps of a car, that come on by night
	(enum signal_red signal_amber signal_green head_lamp tail_lamp)
	;the rubber of its tyres, matt, with a fine grain, ./lit.shader
	(enum tyre)
	;what is clear and solid, that bends what is seen through it, by how much slower light is in it
	(enum drop crystal bottle diamond)
	(group gem (enum gem_ruby gem_sapphire gem_emerald gem_topaz gem_amethyst gem_aqua gem_garnet gem_peridot))
	;cloth, brighter where it is looked along, as its pile is seen from the side, ./lit.shader
	(group velvet (enum velvet_purple velvet_red ermine))
	;cream looked into, rose and green toward its edge, ./lit.shader
	(enum pearl)
	;of a candle, that is lit by night
	(enum flame))

;and after those the app's own, each a material of the palette, lib/gpu/materials.inc, that an app
;says which as it likes, (. lit :materials)
(defq +vox_mat_own_first +vox_mat_size +vox_own_most 64)

;what is said of each of those, a row of *vox_stuffs*, ./stuff.inc
(enums +vox_stuff 0
	(enum of rgb mirrors gloss glow strong finish))

;how what a leaf is of shines, over the 24 bits of its colour: how much it
;mirrors, and how sharp the sun is in it, 0 not at all, 4 bits each
(defq +vox_mirrors_at 24 +vox_gloss_at 28 +vox_shine_low 15
	;and in the row under that, over how much it glows, how strongly a lamp of
	;it lights, and what of that is 1
	+vox_strong_at 8 +vox_strong_1 16 +vox_strong_candle 100 +vox_strong_work 72 +vox_strong_taper 40
	;or, of what is clear, how much slower light is in it than in the air, so many for as
	;fast, 0 for a pane, that is thin and bends nothing
	+vox_slow_1 100 +vox_slow_water 133 +vox_slow_glass 150 +vox_slow_quartz 154 +vox_slow_beryl 158
	+vox_slow_topaz 162 +vox_slow_olivine 167 +vox_slow_corundum 177 +vox_slow_garnet 179 +vox_slow_diamond 242
	;and over that how it is finished, the bits of +vox_finish
	+vox_finish_at 16)

;how what a leaf is of is finished: it is glass, seen through, tinted by its
;colour, and mirroring a little; or it is in panels, a hull's big ones or a
;tower's cladding; or polished stone, with veins, bricks, slabs
;of concrete or a road's stones; and nightly, what has its light only as it
;gets dark. That is all of its byte
(bits +vox_finish 0
	(bit clear panels veined bricks slabs grained nightly clad))
;and wood, by two of them that go together in nothing else: its grain along
;what it is of, or up it
(defq +vox_finish_wood (+ +vox_finish_veined +vox_finish_bricks) +vox_finish_wood_up (+ +vox_finish_veined +vox_finish_slabs))

;the way a place faces most
(enums +vox_face 0
	(enum x y z))

;how the frame is drawn: all of it, with no shade from the sun, with no
;occlusion, or neither and no mirrors
(enums +vox_look 0
	(enum all unshaded unoccluded plain))
