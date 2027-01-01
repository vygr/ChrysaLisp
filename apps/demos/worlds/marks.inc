;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the names that Worlds' Lisp and its shaders share: what is on a cell, what
; else ./thing.shader draws, what a face is part of, what a puff is drawn as,
; and the parts of a trail. ./board.inc, ./shape.inc, ./look.inc, ./puff.inc
; and ./trail.inc import it, and so do ./theme.shader, and by that every
; theme's own, ./thing.shader, ./jelly_vertex.shader, ./puff.shader,
; ./trail.shader and ./trail_vertex.shader
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;what is on a cell: a gap in the floor; what ends a try, a trap and where an
;enemy goes; a wind along a way; the powers, a ball quick, heavier or
;lighter; a jump; and what fills the
;switches there are left, and takes one; and the key of a gate
(enums +trick 0
	(enum none gap)
	(group deadly
		(enum trap enemy))
	(enum wind)
	(group power
		(enum speed heavy light))
	(enum jump fill drain key help glue tunnel bridge magnet spring flipper crusher laser furnace slope chute trapdoor))

;the signs that are of no +trick, under them and past them all: a machine, a
;flipper's bat, a roof that hides something, and where the ball began, or is
;flung to; and a gate
(enums +sign -3
	(enum machine bat hidden ring))
(defq +sign_gate 40)

;the parts of a machine: a crusher's jaw, what pushes it and the plate it
;shuts over, a laser's plate, its post and a beam, the last a hot bar too, a
;furnace's fire, and a trapdoor
(enums +machine 0
	(enum jaw ram plate burnt post beam fire door))

;which ways a cell is open, so which ways water runs in it: east or west,
;north or south
(bits +open 0
	(bit across down))

;how big a pool of glue is, and a tunnel's mouth, cells
(defq +glue_wide 0.48d +mouth_wide 0.38d)

;what a face is part of
(enums +skin 0
	(enum floor wall frame pit ground silver gold steel))

;what a puff is drawn as, a chip by ./chip.shader, the rest by ./puff.shader
(enums +puff_as 0
	(enum soft leaf straw bubble chip))

;a part of a trail, the glow about it, a side of it, and its top
(enums +trail_part 0
	(enum glow side top))
