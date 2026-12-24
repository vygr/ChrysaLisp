;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The records of a level as it is read, ./wad.inc, and of what is baked of
; it, ./bake.inc, by the names of their fields: what bakes it, walks it,
; moves it and hunts in it all read them.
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
;its flags: nothing walks over it, or nothing but the player; of two
;sides; its upper and its lower pegged the other way; shown as a wall, a
;secret; and what stops a noise, two of them
(bits +lineflag 0
	(bit blocks blocks_monsters two_sided upper_unpegged lower_unpegged secret blocks_sound))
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
;its flags: there at each skill, deaf, waking only by sight, and only of a
;game of many
(bits +thingflag 0
	(bit easy normal hard deaf many))

;a picture: its size, where it is from its place, its columns, each a str,
;and of each where there is a pixel; and a WAD file, its stream and its
;directory, index an Fmap of each name to its last lump
(enums +picdef 0
	(enum w h left top cols masks))
(enums +wad_file 0
	(enum stream names ats sizes index))

;a thing as it is baked, (bake-things): where, whole numbers of the map,
;how lit, its frames in turn, its way, how far round it stands, what it is
;taken as, the frames it falls by and moves by, whether it is gone once
;fallen, deaf, and a shadow
(enums +baked_thing 0
	(enum x y z light keys angle radius taken falls moves gone deaf shadow))
;what may come of what is there, of a kind, as those of it are baked
(enums +spawndef 0
	(enum sprite keys falls moves gone))
;a frame as an instance of the square has it, a doubles: its picture's
;shape, its box of the atlas, and whether it is turned over
(enums +frame_pic 0
	(enum left top w h bx by bw bh flip))

;a plain door's special, the teleports one that moves takes, the player's
;and its own, crossed from the front, those of once, and the kind of thing
;a teleport sends to; and the tags what a boss's death sets going has
(defq +plain_door 1 +monster_teleports ''(39 97 125 126) +monster_teleports_once ''(39 125) +teleport_kind 14
	+boss_tag 666 +boss_tag_up 667)
