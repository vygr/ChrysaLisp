(import "apps/games/loom/bake.inc")
(import "apps/games/loom/walk.inc")
(import "apps/games/loom/hunt.inc")
(import "apps/games/loom/weapons.inc")
(import "lib/consts/numbers.inc")

(report-header "Loom: a WAD read, a level of it baked, its doors moving")

;a WAD made here, a room of one sector, a square 256 across, its four walls
;lines of one side going round it the way that has it on their right, one
;of them a door's line of two sides into a second sector, a door shut, its
;ceiling at its floor; a subsector of each, the tree a node between them,
;the line x = 256; a palette, its maps, a texture of one patch, a flat and
;a thing's picture
(defq tl_file (cat "tests/scratch/loom_" (str (pii-pid)) ".wad") +tl_middle (n2d 128) +tl_far (n2d 1000))

(defun tl-name (name)
	; (tl-name name) -> str
	(cat name (pad "" (- 8 (length name)) "\x00")))

(defun tl-shorts (&rest vals)
	; (tl-shorts val ...) -> str
	(apply (const cat) (map (# (char (logand %0 0xffff) 2)) vals)))

(defun tl-picture (w h top)
	; (tl-picture w h top) -> str
	;a patch of one run a column, each byte of it its column's number
	(defq head (cat (tl-shorts w h 0 top)) cols (list) at (+ 8 (* w 4)))
	(times w
		(push cols (cat "\x00" (char h 1) "\x00" (pad "" h (char (!) 1)) "\x00\xff"))
		(setq head (cat head (char at 4)) at (+ at h 5)))
	(apply (const cat) (cat (list head) cols)))

(defun tl-wad (lumps)
	; (tl-wad ((name data) ...)) -> str
	(defq at 12 dir "" body "")
	(each (lambda ((name data))
			(setq dir (cat dir (char at 4) (char (length data) 4) (tl-name name))
				body (cat body data) at (+ at (length data))))
		lumps)
	(cat "PWAD" (char (length lumps) 4) (char at 4) body dir))

;corners: the room 0..256, the door's 256..320, both 256 high
(defq tl_corners (tl-shorts 0 0 0 256 256 256 256 0 320 0 320 256)
	;lines: four round the room, the right one, 2 to 3, of two sides, a door's,
	;special 1; three more round the door's sector
	tl_lines (cat (tl-shorts 0 1 1 0 0 0 0xffff) (tl-shorts 1 2 1 0 0 1 0xffff)
		(tl-shorts 2 3 4 1 0 2 5) (tl-shorts 3 0 1 0 0 3 0xffff)
		(tl-shorts 2 5 1 0 0 4 0xffff) (tl-shorts 5 4 1 0 0 6 0xffff) (tl-shorts 4 3 1 0 0 7 0xffff))
	;sides: the room's, the third the door's line's, an upper over the door;
	;the door's, the sixth the door's line's other side
	tl_sides (apply (const cat) (map (lambda (sector upper middle)
			(cat (tl-shorts 0 0) (tl-name upper) (tl-name "-") (tl-name middle) (tl-shorts sector)))
		'(0 0 0 0 1 1 1 1) '("-" "-" "WALL1" "-" "-" "-" "-" "-")
		'("WALL1" "WALL1" "-" "WALL1" "WALL1" "-" "WALL1" "WALL1")))
	tl_sectors (cat (tl-shorts 0 128) (tl-name "FLOOR") (tl-name "FLOOR") (tl-shorts 160 0 0)
		(tl-shorts 0 0) (tl-name "FLOOR") (tl-name "FLOOR") (tl-shorts 160 0 0))
	;segs, the room's four, then the door's three, each its line's
	tl_segs (cat (tl-shorts 0 1 0 0 0 0) (tl-shorts 1 2 0 1 0 0) (tl-shorts 2 3 0 2 0 0) (tl-shorts 3 0 0 3 0 0)
		(tl-shorts 2 5 0 4 0 0) (tl-shorts 5 4 0 5 0 0) (tl-shorts 4 3 0 6 0 0) (tl-shorts 3 2 0 2 1 0))
	tl_leaves (tl-shorts 4 0 4 4)
	;the node: the line x = 256 going down, its right x under 256, the room
	tl_nodes (tl-shorts 256 256 0 -256 256 0 0 256 256 256 320 0 0x8000 0x8001)
	;a player's start, middle of the room facing up, and a barrel
	tl_things (cat (tl-shorts 128 128 90 1 7) (tl-shorts 64 64 0 2035 7))
	tl_palette (apply (const cat) (map! (lambda () (cat (char (!) 1) (char (!) 1) (char (!) 1))) '() 0 256))
	tl_colormap (pad "" (* 34 256) "\x07")
	tl_texture (cat (char 1 4) (char 8 4) (tl-name "WALL1") (char 0 4) (tl-shorts 64 128) (char 0 4)
		(tl-shorts 1 0 0 0 1 0)))

(save (tl-wad (list (list "MAP01" "") (list "THINGS" tl_things) (list "LINEDEFS" tl_lines)
		(list "SIDEDEFS" tl_sides) (list "VERTEXES" tl_corners) (list "SEGS" tl_segs)
		(list "SSECTORS" tl_leaves) (list "NODES" tl_nodes) (list "SECTORS" tl_sectors)
		(list "PLAYPAL" tl_palette) (list "COLORMAP" tl_colormap)
		(list "PNAMES" (cat (char 1 4) (tl-name "WALL1"))) (list "TEXTURE1" tl_texture)
		(list "P_START" "") (list "WALL1" (tl-picture 64 128 0)) (list "P_END" "")
		(list "F_START" "") (list "FLOOR" (pad "" 4096 "\x03")) (list "F_END" "")
		(list "S_START" "") (list "BAR1A0" (tl-picture 16 32 32)) (list "S_END" "")))
	tl_file)

(defq tl_wad (wad-open tl_file))
(assert-true "a WAD" tl_wad)
(assert-list-eq "its one level" '("MAP01") (wad-levels tl_wad))
(assert-eq "a lump by its name" 4096 (length (wad-lump tl_wad (wad-find tl_wad "FLOOR"))))

(defq tl_level (wad-level tl_wad "MAP01"))
(assert-eq "seven lines" 49 (length (. tl_level :find :lines)))
(assert-eq "two sectors" 2 (length (. tl_level :find :sectors)))
(assert-eq "a corner, signed" (const (n2d 320)) (elem-get (. tl_level :find :corners) 8))
(assert-eq "the room's leaf" 0 (bsp-leaf (. tl_level :find :bsp) +double_1 +double_1))
(assert-eq "the door's leaf" 1 (bsp-leaf (. tl_level :find :bsp) (const (n2d 300)) +double_1))
(assert-eq "no level of that name" :nil (wad-level tl_wad "MAP02"))

;a patch: each column its own number, top of it at its place
(bind '(w h left top cols masks) (wad-picture (wad-lump tl_wad (wad-find tl_wad "BAR1A0"))))
(assert-list-eq "a picture's size and place" '(16 32 0 32) (list w h left top))
(assert-eq "its column, its number" 5 (code (elem-get cols 5) 1 31))
(assert-eq "a pixel there" 255 (code (elem-get masks 5) 1 0))

;the bake: the room's three walls of one side and its floor and ceiling, two
;triangles each. The door's sector may move, so all of it, its line's too,
;is of the moving mesh: shut, the upper over it and its floor and ceiling,
;its own walls none, its ceiling at its floor
(defq tl_baked (bake-level tl_wad "MAP01"))
(assert-eq "the still triangles" 10 (/ (length (. tl_baked :find :verts)) (* 3 +bake_vert_size)))
(assert-list-eq "the sector that may move" '(0 1) (. tl_baked :find :moving))
(assert-list-eq "where the player starts" '(128 128 0 90) (. tl_baked :find :start))
(assert-eq "the barrel, the one thing shown" 1 (length (. tl_baked :find :things)))
(assert-list-eq "its frames, the one it has" '("BAR1A") (elem-get (first (. tl_baked :find :things)) +baked_thing_keys))
(assert-eq "not deaf, no ambush flag" :nil (elem-get (first (. tl_baked :find :things)) +baked_thing_deaf))
(assert-eq "no shadow, not a spectre" :nil (elem-get (first (. tl_baked :find :things)) +baked_thing_shadow))
(assert-eq "no pain elemental, no lost soul to make" :nil (. (. tl_baked :find :spawns) :find 3006))
(bind '(aw ah pixels) (. tl_baked :find :atlas))
(assert-eq "the atlas's pixels" (* aw ah 4) (length pixels))
(assert-eq "the colormap's" (* 34 256 4) (length (. tl_baked :find :colormap)))
(assert-eq "each a colour of the palette, the 7th" 0xff070707 (code (. tl_baked :find :colormap) 4 0))

;the door opened from the room: the door's sector goes up to 4 under the
;room's ceiling, the room's upper of it and its walls then of the moving mesh
(defq tl_movers (movers-make) tl_moved (. tl_baked :find :level) tl_sectors (. tl_moved :find :sectors))
(assert-eq "the moving, shut" 6 (/ (length (bake-moving tl_baked)) (* 3 +bake_vert_size)))
(defq tl_links (hunt-links tl_moved))
(assert-list-eq "a noise in the room, the door shut, the room only" '(0 :nil)
	(list (. (hunt-noise tl_moved tl_links 0) :find 0) (. (hunt-noise tl_moved tl_links 0) :find 1)))
;its line made a door of the blue key, then a plain door's again
(defq tl_door (+ (* 2 +linedef_size) +linedef_special) tl_moved_lines (. tl_moved :find :lines)
	tl_plain (elem-get tl_moved_lines tl_door) tl_blue_door 26)
(elem-set tl_moved_lines tl_door tl_blue_door)
(assert-eq "a door of a key, another's held" :nil
	(movers-use tl_movers tl_moved (const (n2d 230)) +tl_middle +double_1 +double_0 :nil '(:red)))
(assert-eq "heard locked" :locked (first (first (movers-heard tl_movers))))
(elem-set tl_moved_lines tl_door tl_plain)
(assert-eq "the door used, facing it" :t (movers-use tl_movers tl_moved (const (n2d 230)) +tl_middle +double_1 +double_0))
(times 40 (movers-step tl_movers tl_moved +double_1/10 :nil))
(assert-eq "the door open" 124 (elem-get (second tl_sectors) +sectordef_ceiling))
(assert-eq "open, the noise goes through it" 0 (. (hunt-noise tl_moved tl_links 0) :find 1))
(assert-eq "its walls now there, the upper left over it" 12 (/ (length (bake-moving tl_baked)) (* 3 +bake_vert_size)))
(assert-eq "heard going up" :door_open (first (first (movers-heard tl_movers))))

;a shot from the player's start at the barrel, 40 to the left of it, at
;the height of an eye, meets it, by its number; gone, it meets nothing
(defq tl_walk (walk-make tl_moved (. tl_baked :find :leaf_sectors) (. tl_baked :find :moving)
		(. tl_baked :find :things) +tl_middle +tl_middle)
	tl_from (const (doubles (n2d 24) (n2d 41) (n2d -64))) tl_way (const (doubles +double_1 +double_0 +double_0)))
(assert-eq "a shot meets the barrel" 0 (first (walk-shot tl_walk tl_from tl_way +tl_far)))
(assert-eq "16 short of its middle" 24 (n2i (second (walk-shot tl_walk tl_from tl_way +tl_far))))
(walk-gone tl_walk 0)
(assert-eq "once it is gone, the room's wall" :nil (first (walk-shot tl_walk tl_from tl_way +tl_far)))

(pii-remove tl_file)

;a switch's other picture, and the health of what may be shot
(assert-list-eq "a switch's pictures each the other's" '("SW2GRAY" "SW1BRN1" :nil :nil)
	(map (const bake-switch) '("SW1GRAY" "SW2BRN1" "STARTAN3" "-")))
(assert-list-eq "health by sprite, 20 if not said" '(1000 20 250 20)
	(map (const hunt-health) '("BOSS" "BAR1" "BBRN" "XXXX")))

;the weapons: what is picked up, by its sprite, and the held one's shot
(defq tl_arms (weapons-make))
(assert-list-eq "the fist's key, the fist, till the chainsaw is had" '(1) (weapons-of-key tl_arms 1))
(assert-list-eq "a weapon, health when full, a power, nothing" '(:weapon :taken :invuln :nil)
	(list (weapons-pickup tl_arms "CSAW") (weapons-pickup tl_arms "STIM")
		(first (weapons-pickup tl_arms "PINV")) (weapons-pickup tl_arms "XXXX")))
(assert-list-eq "the chainsaw after the fist" '(1 8) (weapons-of-key tl_arms 1))
(assert-eq "it is held" "chainsaw" (elem-get (weapons-of (elem-get tl_arms +arsenal_held)) +weapon_name))
(assert-list-eq "the pistol just fired, and long after" '("B" "A" "A" :nil)
	(cat (weapons-firing +held_pistol 0) (weapons-firing +held_pistol 100)))
(assert-eq "the most shells" 50 (weapons-most tl_arms :shells))
(weapons-pickup tl_arms "BPAK")
(assert-list-eq "with the backpack, twice, and some of each" '(100 4)
	(list (weapons-most tl_arms :shells) (weapons-stock tl_arms :shells)))
(assert-list-eq "what falls drops, by its sprite" '("CLIP" :nil) (map (const weapons-drop) '("POSS" "TROO")))
