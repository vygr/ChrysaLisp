;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A nest, boxes in boxes, names only: ./nest.inc, which makes one, its
; natives and the shaders that go through it import this.
;
; It is rows of 8 floats, a box each, the outer before those in it: the
; first in a box is the next row, and its skip is the row to go on from
; if there is nothing to be had in it, that after all it has in it. So
; it is gone through from the first row on with no stack, never back:
; the next row if its box is met, else its skip, done at the end.
;
; A leaf is a box with a thing in it and not a box of others: what a row
; has for it is the thing's number and one more, 0 for a box of others, or below 0 once
; it has links, +nest_link. The skip and the leaf are whole numbers, a float has any to 16
; million exactly.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(enums +nest 0
	(enum lo_x lo_y lo_z skip hi_x hi_y hi_z leaf))

;a box as it is given, square to the axes: its low corner, its high
(enums +nest_box 0
	(enum lo_x lo_y lo_z hi_x hi_y hi_z))
(defq +nest_box_hi +nest_box_hi_x)

;what is sent to be gone through: a head to each of a few runs, where its rows
;begin and how many they are, and where its links and its things do, then those
;of each. All 0 is a run of nothing
(enums +nest_run 0
	(enum rows count links things))
;which run is which: what is still, lamps, by how far each lights, and what moves, as
;that is sent anew each frame; and what casts the shade of what moves, if it is not
;that itself, not seen: a few plain boxes about many things with round edges, say, whose
;shade is as soft as the light is wide, where theirs is hard
(enums +nest_in 0
	(enum still lamps moves shades))
;and after those heads how far round the world goes each way, x y z, 0 a way it does not
(defq +nest_round_at (* +nest_in_size +nest_run_size) +nest_round_size 4 +nest_head_size (+ +nest_round_at +nest_round_size))

;a row's links, that the nearer of the two boxes in one can be gone through first and
;there is still no stack: where to go on to once done with it, or if it is not met, below
;0 for nowhere, one for each of the eight ways a ray may go, by the bits x y z, 1 if it
;goes up that way
(defq +nest_link_size 8)
;and the leaf of a row of others is then less than 0 by the second row in it, the first is
;the next, over these bits: the way that is from the first the most, 0 to 2, and is it up that way
(bits +nest_pair 0
	(bit up)
	(bit way0 way1))
(defq +nest_pair_way_at +nest_pair_way0_bit +nest_pair_ways 3)

;in a thing's row is where it is, its shape by where that begins in the shapes,
;how it is turned, w x y z, how big it is made, 1 as its shape is, two numbers
;of the app's, and what all of it is of, 0 for each part what its shape says
(enums +nest_thing 0
	(enum x y z shape turn_w turn_x turn_y turn_z big own also stuff))

;a shape, a run of 4 floats at a time: the middle of the box round it and how
;many parts it has, half its size each way and how a ray meets it, a +nest_by, then its parts. A part: its kind, how it is put to
;those before it, how soft, and what it is of; its middle, and how far it is
;rounded; its turn; and its size.
;One of no parts is a solid, more shapes in the one place, linked: its head, how
;many rows a nest has of those put together and one of those cut out of all of
;them, and how soft they run into each other, then those rows, a leaf where its
;shape begins from the solid's own beginning, and one more, and then those shapes
(enums +nest_shape 0
	(enum mid_x mid_y mid_z parts half_x half_y half_z by))
;by steps as far as it is off, as any may be; as one that is whole, a box square to its
;axes or a ball and nothing else, by a formula; or by where the ray goes into each part of
;it and out, if none is rounded, soft, a ring or a gear, that may be come out of and gone into again:
;of those put together, or of what is in every one of them, a cut stone, a lens; or, of one
;that is turned, as on a lathe, by its bands, that has them where others have parts
(enums +nest_by 0
	(enum steps whole spans shared turned))
(enums +nest_part 0
	(enum kind join soft stuff x y z round turn_w turn_x turn_y turn_z size_x size_y size_z size_w))
;a band of one that is turned, all of it round about y: from how low to how high, and how
;far out it is there, that times itself, so that a ball, a cone, a rod and all that is as
;they are is one band, and a ray meets it by one formula: at its low, how much more that is
;for each so far up, and how much more for that times itself. And what it is of
(enums +nest_band 0
	(enum low high square slope curve stuff spare0 spare1))
(enums +nest_solid 0
	(enum adds cuts soft cut_soft))
(defq +nest_parts_most 10
	;and how many bands one that is turned is of
	+nest_bands_most 96
	;rows of a solid that are looked at at the most, for one place
	+nest_solid_looks 256
	;and of both, what is put together and what is cut
	+nest_solid_looks_all 512
	;how many numbers there is to be room for, for each thing and one more, to put them in an order
	+nest_room 11
	;how many planes one part has, those it has no use for so far off that they cut nothing, and how many numbers each is
	+nest_planes_most 8 +nest_plane_size 4 +nest_plane_none 100000d
	;how many times over a sponge is let through at the most
	+nest_sponge_most 4
	;a tooth of a gear, in its radius over how many it has, twice: how far out
	;of that radius it goes, how far in, half how wide it is there, and how
	;much less for each further out
	+nest_tooth_out 0.9d +nest_tooth_in 1.1d +nest_tooth_wide 0.74d +nest_tooth_lean 0.36)

;a box, half its size each way; a ball, its radius; an ellipsoid, its three; a
;rod and a cone stood on y, their radius, half how high and the cone's radius
;at the top; a ring laid flat, its radius and how thick; a gear laid flat, its
;radius half way up its teeth, half how thick, and how many teeth, the first of
;them on x; a wedge, half its size each way, that slopes from its top at its low
;z to its foot at its high. Two gears whose teeth are as far apart, by radius over teeth, run together
;a radius of each apart. And those a ray meets by steps alone, with a ring and a gear: strands, two that go round
;one another as they go round a ring laid flat, its radius, how far each is out from the
;middle of the two, how thick, and how many turns they make in the once round, with a half
;over the two are the one; a band laid so, its radius, half how wide, half how thick, and its
;turns, with a half over it has only the one side; a twist, a square post stood on y, half how
;wide, half how high, and the turns in it; a sheet, all that is to the one side of one that
;parts all there is in two and never meets itself, how far from a wave of it to the next, and
;how far out from its middle that side is, with no end to it, so it is to be cut or to be in
;both; and a sponge, a cube with a ninth of each side let through it and the same of each of
;the 27 of it, half its size and how many times over. And what some planes leave, each a way out and how far
;along that from the middle of the shape: where they begin from the part, as they are after all the parts of a
;shape, and how round the edges between them are. It is not turned, and has half the box round it in place of that
(enums +nest_kind 0
	(enum box ball ellipsoid rod cone wedge)
	(group stepped (enum ring gear strands band twist sheet sponge planes)))

;put to those before it: with them; out of them, of what the cut is of, or what
;was there if that is 0; only where both are, the edge of either as soft as is said; with them, running into them for
;so far; and all before it but a wall so thick, no kind asked
(enums +nest_join 0
	(enum add cut both melt shell))
