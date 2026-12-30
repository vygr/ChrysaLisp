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
; has for it is the thing's number and one more, 0 for a box of others. The skip and the leaf are whole numbers, a float has any to 16
; million exactly.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(enums +nest 0
	(enum lo_x lo_y lo_z skip hi_x hi_y hi_z leaf))

;a box as it is given, square to the axes: its low corner, its high
(enums +nest_box 0
	(enum lo_x lo_y lo_z hi_x hi_y hi_z))
(defq +nest_box_hi +nest_box_hi_x)

;what is sent to be gone through: how many rows, and where the things begin,
;then the rows, then the things. In a thing's row is where it is, its shape by
;where that begins in the shapes, how it is turned, w x y z, how big it is
;made, 1 as its shape is, and a number of its own
(enums +nest_head 0
	(enum rows things spare2 spare3 spare4 spare5 spare6 spare7))
(enums +nest_thing 0
	(enum x y z shape turn_w turn_x turn_y turn_z big own spare10 spare11))

;a shape, a run of 4 floats at a time: the middle of the box round it and how
;many parts it has, half its size each way and how much of how far off it
;says it is a ray may go, then its parts. A part: its kind, how it is put to
;those before it, how soft, and what it is of; its middle, and how far it is
;rounded; its turn; and its size
(enums +nest_shape 0
	(enum mid_x mid_y mid_z parts half_x half_y half_z trust))
(enums +nest_part 0
	(enum kind join soft stuff x y z round turn_w turn_x turn_y turn_z size_x size_y size_z spare15))
(defq +nest_parts_most 8
	;a tooth of a gear, in its radius over how many it has, twice: how far out
	;of that radius it goes, how far in, half how wide it is there, and how
	;much less for each further out
	+nest_tooth_out 0.9 +nest_tooth_in 1.1 +nest_tooth_wide 0.74 +nest_tooth_lean 0.36)

;a box, half its size each way; a ball, its radius; an ellipsoid, its three; a
;rod and a cone stood on y, their radius, half how high and the cone's radius
;at the top; a ring laid flat, its radius and how thick; a gear laid flat, its
;radius half way up its teeth, half how thick, and how many teeth, the first of
;them on x. Two whose teeth are as far apart, by radius over teeth, run together
;a radius of each apart
(enums +nest_kind 0
	(enum box ball ellipsoid rod cone ring gear))

;put to those before it: with them; out of them, of what the cut is of, or what
;was there if that is 0; only where both are; with them, running into them for
;so far; and all before it but a wall so thick, no kind asked
(enums +nest_join 0
	(enum add cut both melt shell))
