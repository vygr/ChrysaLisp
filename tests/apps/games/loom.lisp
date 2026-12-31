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

;one that is none: of another's letters, cut short in its head, and in the
;directory at its end
(defq tl_bytes (load tl_file) tl_cut (cat tl_file ".cut"))
(assert-list-eq "no WAD, by its letters, cut short in its head or its directory" '(:nil :nil :nil) (map (lambda (data)
		(save data tl_cut)
		(if (wad-open tl_cut) :t))
	(list (cat "XWAD" (slice tl_bytes 4 -1)) (slice tl_bytes 0 8) (slice tl_bytes 0 -10))))
(pii-remove tl_cut)

(defq tl_wad (wad-open tl_file))
(assert-list-eq "its one level" '("MAP01") (wad-levels tl_wad))
(assert-eq "a lump by its name" 4096 (length (wad-lump tl_wad (wad-find tl_wad "FLOOR"))))

(defq tl_level (wad-level tl_wad "MAP01"))
(assert-list-eq "a corner of it, and the leaves of the room and of the door" '(320 0 1)
	(cat (list (n2i (elem-get (. tl_level :find :corners) 8))) (map (# (bsp-leaf (. tl_level :find :bsp) (n2d %0) +double_1)) '(1 300))))
(assert-eq "no level of that name" :nil (wad-level tl_wad "MAP02"))

;a patch: each column its own number, top of it at its place
(bind '(w h left top cols masks) (wad-picture (wad-lump tl_wad (wad-find tl_wad "BAR1A0"))))
(assert-list-eq "a picture's size and place, a column's number, a pixel there" '(16 32 0 32 5 255)
	(list w h left top (code (elem-get cols 5) 1 31) (code (elem-get masks 5) 1 0)))

;the bake: the room's three walls of one side and its floor and ceiling, two
;triangles each. The door's sector may move, so all of it, its line's too,
;is of the moving mesh: shut, the upper over it and its floor and ceiling,
;its own walls none, its ceiling at its floor
(defq tl_baked (bake-level tl_wad "MAP01"))
(assert-eq "the still triangles" 10 (/ (length (. tl_baked :find :verts)) (* 3 +bake_vert_size)))
(assert-list-eq "where the player starts" '(128 128 0 90) (. tl_baked :find :start))
;its frames, the one it has; not deaf, of no ambush flag, nor a shadow, no
;spectre; and no lost souls to make, as there is no pain elemental
(assert-list-eq "the barrel, the one thing shown" '(1 ("BAR1A") :nil :nil :nil) (progn
	(defq things (. tl_baked :find :things) thing (first things))
	(list (length things) (elem-get thing +baked_thing_keys) (elem-get thing +baked_thing_deaf) (elem-get thing +baked_thing_shadow)
		(. (. tl_baked :find :spawns) :find 3006))))
(bind '(aw ah pixels) (. tl_baked :find :atlas))
(assert-list-eq "the atlas's pixels, and the colormap's, each a colour of the palette, the 7th" (list (* aw ah 4) (* 34 256 4) 0xff070707)
	(list (length pixels) (length (. tl_baked :find :colormap)) (code (. tl_baked :find :colormap) 4 0)))

;the door opened from the room: the door's sector goes up to 4 under the
;room's ceiling, the room's upper of it and its walls then of the moving mesh
(defq tl_movers (movers-make) tl_moved (. tl_baked :find :level) tl_sectors (. tl_moved :find :sectors))
(defq tl_links (hunt-links tl_moved) tl_door_is (lambda ()
	;the moving triangles, and which rooms a noise in the first is heard in
	(cat (list (/ (length (bake-moving tl_baked)) (* 3 +bake_vert_size)))
		(map (# (. (hunt-noise tl_moved tl_links 0) :find %0)) '(0 1)))))
(assert-list-eq "the door shut: its upper, and a noise in the room heard there only" '(6 0 :nil) (tl_door_is))
;its line made a door of the blue key, then a plain door's again
(defq tl_door (+ (* 2 +linedef_size) +linedef_special) tl_moved_lines (. tl_moved :find :lines)
	tl_plain (elem-get tl_moved_lines tl_door) tl_blue_door 26)
(elem-set tl_moved_lines tl_door tl_blue_door)
(assert-list-eq "a door of a key, another's held, is heard locked" '(:nil :locked)
	(list (movers-use tl_movers tl_moved (const (n2d 230)) +tl_middle +double_1 +double_0 :nil '(:red)) (first (first (movers-heard tl_movers)))))
(elem-set tl_moved_lines tl_door tl_plain)
(movers-use tl_movers tl_moved (const (n2d 230)) +tl_middle +double_1 +double_0)
(times 40 (movers-step tl_movers tl_moved +double_1/10 :nil))
(assert-list-eq "used, facing it, open and heard going up" '(124 :door_open)
	(list (elem-get (second tl_sectors) +sectordef_ceiling) (first (first (movers-heard tl_movers)))))
(assert-list-eq "its walls now there, the upper left over it, and a noise goes through" '(12 0 0) (tl_door_is))

;a shot from the player's start at the barrel, 40 to the left of it, at
;the height of an eye, meets it, by its number; gone, it meets nothing
(defq tl_walk (walk-make tl_moved (. tl_baked :find :leaf_sectors) (. tl_baked :find :moving)
		(. tl_baked :find :things) +tl_middle +tl_middle)
	tl_from (const (doubles (n2d 24) (n2d 41) (n2d -64))) tl_way (const (doubles +double_1 +double_0 +double_0)))
(defq tl_shot (# (walk-shot tl_walk tl_from tl_way +tl_far)) tl_met (tl_shot))
(walk-gone tl_walk 0)
(assert-list-eq "a shot meets the barrel, 16 short of its middle; once it is gone, the room's wall" '(0 24 :nil)
	(list (first tl_met) (n2i (second tl_met)) (first (tl_shot))))

(pii-remove tl_file)

;a switch's other picture, and the health of what may be shot
(assert-list-eq "a switch's pictures each the other's" '("SW2GRAY" "SW1BRN1" :nil :nil)
	(map (const bake-switch) '("SW1GRAY" "SW2BRN1" "STARTAN3" "-")))
(assert-list-eq "health by sprite, 20 if not said" '(1000 20 250 20)
	(map (const hunt-health) '("BOSS" "BAR1" "BBRN" "XXXX")))

;the weapons: what is picked up, by its sprite, and the held one's shot
(defq tl_arms (weapons-make))
(defq tl_fists (weapons-of-key tl_arms 1))
(assert-list-eq "a weapon, health when full, a power, nothing" '(:weapon :taken :invuln :nil)
	(list (weapons-pickup tl_arms "CSAW") (weapons-pickup tl_arms "STIM")
		(first (weapons-pickup tl_arms "PINV")) (weapons-pickup tl_arms "XXXX")))
(assert-list-eq "the fist's key, the fist, and the chainsaw once it is had, and held" '((1) (1 8) "chainsaw")
	(list tl_fists (weapons-of-key tl_arms 1) (elem-get (weapons-of (elem-get tl_arms +arsenal_held)) +weapon_name)))
(assert-list-eq "the pistol just fired, and long after" '("B" "A" "A" :nil)
	(cat (weapons-firing +held_pistol 0) (weapons-firing +held_pistol 100)))
(weapons-pickup tl_arms "BPAK")
(assert-list-eq "with the backpack, twice, and some of each" '(100 4)
	(list (weapons-most tl_arms :shells) (weapons-stock tl_arms :shells)))
(assert-list-eq "what falls drops, by its sprite" '("CLIP" :nil) (map (const weapons-drop) '("POSS" "TROO")))
