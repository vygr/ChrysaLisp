;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The records of a level as it is read, ./wad.inc, by the names of their
; fields: what bakes it, walks it, moves it and hunts in it all read them.
;
; Its lines, segs, leaves and things are each the one nums, a record after
; another, so a field of one is at its number times the record's size and
; the field: (elem-get lines (+ (* n +linedef_size) +linedef_right)). Its
; sides and sectors are lists, a list each.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a line: its corners, its flags, what it does, the tag of the sectors it
;does that to, and its sides, one not there past the last there is
(enums +linedef 0
	(enum v1 v2 flags special tag right left))
;a side of one: how far its textures are moved, their names, and the
;sector it is of
(enums +sidedef 0
	(enum xoff yoff upper lower middle sector))
;a sector: its heights, floor then ceiling, as a move's part is numbered,
;./movers.inc, its flats, its light, what it does, and its tag
(enums +sectordef 0
	(enum floor ceiling floor_flat ceiling_flat light special tag))
;a seg, a piece of a line round a leaf: its corners, its way, its line,
;which side of it, 1 its left, and how far along
(enums +segdef 0
	(enum v1 v2 angle line side offset))
;a leaf: how many segs, and the first
(enums +leafdef 0
	(enum count first))
;a thing: where, its way, degrees, its kind, ./things.inc, and its flags
(enums +thingdef 0
	(enum x y angle kind flags))

;a picture: its size, where it is from its place, its columns, each a str,
;and of each where there is a pixel; and a WAD file, its stream and its
;directory, index an Fmap of each name to its last lump
(enums +picdef 0
	(enum w h left top cols masks))
(enums +wad_file 0
	(enum stream names ats sizes index))
