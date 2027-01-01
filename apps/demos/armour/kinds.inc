;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the names that Armour's shaders and its Lisp share: the kinds of ground, what
; a face of a building, of a tree or of a lamp is of, what a face of a mech is
; of, and how a leaf's shape is marked. ./city.inc and ./mech.inc import it, and
; by ./city.inc ./buildings.inc, ./trees.inc, ./parts.inc and ./leaves.inc, and
; of the shaders ./ground_paint.shader, ./mirror.shader, ./building_lit.shader,
; ./mech_lit.shader, ./box_vertex.shader, ./leaf_vertex.shader and
; ./leaf.shader. A kind is a whole number here, the Lisp that puts one in a
; mesh makes its double of it, and a shader asks for it by
; lib/gpu/shaders/kind.shader
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the kinds of ground
(enums +ground 0
	(enum road junction kerb pave plaza grass yard dirt bad))

;what a face of a building is of. First a facade seen far off, its windows
;drawn on it, in the order of ./buildings.inc's +storeys
(enums +facade 10
	(enum glass office brick flats shed ruin))
;then the rest: a roof as it is seen far off; from the trim on, a near one's,
;marked in metres; those of a window, marked by its bay and storey and how far
;across it, a pane, a door, the dark behind an empty opening, a pane with a
;sash's bar, a light frame and a dark one, one no face is of, and a pane with
;a mullion; each wall's, and one no face is of; and a tree's and a lamp's. A
;sign, a canvas and leaves have a colour in their fraction, under a half
(enums +skin +facade_size
	(enum roof trim metal rail sign canvas)
	(group window (enum pane door dark sash frame_light frame_dark pane_spare mullion))
	(enum wall_brick wall_panel wall_render wall_clad wall_ruin wall_spare)
	(enum bark leaves post head head_dark))
;the kind of a face of a leaf's shape that has none of its own, but its
;instance's; and how far over a window its marks go, all but to the next bay
(defq +skin_none 0 +pane_across 0.999d)

;what a face of a mech or a tank is of: its first paint and its second, bare
;metal, glass, what glows, a missile's nose, and a beacon's lamp
(enums +mech_of 0
	(enum coat second metal glass glow nose lamp))

;a vertex of a leaf's shape: its place, its face's bit, its normal, its kind,
;the codes of its two marks, its building's hash, and when it is let go
(enums +leaf_at 0
	(group place (enum x y z))
	(enum face)
	(group normal (enum nx ny nz))
	(enum kind u v hash away))
;a mark's code, its mode times +leaf_axes and the axis of the shape it runs
;along: from the instance's start on that axis, from the instance's own start
;of that mark, or a window's bay or storey and how far across the pane
(enums +leaf_mode 0
	(enum start own pane))
(enums +leaf_axis 0
	(enum x y z))
;how many axes a mode has room for, and one over it
(defq +leaf_axes 4 +leaf_axes_part (/ 1.0 (n2q +leaf_axes)))
