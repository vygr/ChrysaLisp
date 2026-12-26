;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how a level of Worlds is drawn, as the draws of a (Render-tris),
; lib/gpu/render_farm.inc: the level, the ball that has all of it seen in
; it, and the light's map
;
; What a level looks like is its theme, *themes*, a pixel shader and the
; pictures it reads, the shader of the room it is in, and how the ball
; rolls in it. Every theme is given the same, ./theme.shader's, so one more
; is a line of that table.
;
; All of a level is drawn by one function, (look-draws), from any eye: the
; player's, the light's, and the six from the ball's middle that are what
; is seen in it. So what is added to a level is seen in the ball and casts
; its shade with nothing more to do.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/matrix.inc")
(import "lib/math/view.inc")
(import "lib/gpu/sun.inc")
(import "lib/math/quaternion.inc")
(import "lib/math/random.inc")
(import "lib/gpu/planet.inc")
(import "./shape.inc")
(import "./make.inc")
(import "./happen.inc")
(import "./trail.inc")
(import "./foe.inc")

;a theme: its level's pixel shader and the pictures that reads, its room's
;pixel shader, its feel, a +feels, what is heard of a plain wall that is
;knocked on, a +hap, and of the ball on its floor, a +floor, and the colour
;of its lamps, near white, hundredths; what a chip off its wall is of, two
;colours by day and two by night, hundredths, each a shade lighter than the
;wall's, and how much of its light is its own; and its vertex shader, if it has one
;of its own, whose walls shake, or :nil; is there snow that
;flies; do its walls light the floor by them; and is there a planet past
;its glass, a level's own, ./space.shader
(enums +theme 0
	(enum lit pictures room feel knock floor lamp chip vertex flakes spill planet))
(enums +themes 0
	(enum wood steel gravel brick kitchen stone sand rain ice lunar grass jungle tank jelly globe grid station geode mirror pinball toys))
(defq *themes* (list
	(list "apps/demos/worlds/wood.shader" '("apps/demos/worlds/data/wood.cpm") "apps/demos/worlds/wood_room.shader" +feels_wood +hap_wood +floor_wood '(100 88 70) '((40 18 9) (60 32 17) (50 54 66) (82 86 94) 0))
	(list "apps/demos/worlds/steel.shader" '("apps/demos/worlds/data/steel.cpm") "apps/demos/worlds/steel_room.shader" +feels_wood +hap_tin +floor_steel '(92 97 100) '((5 25 46) (14 36 58) (56 72 66) (74 90 84) 0))
	(list "apps/demos/worlds/gravel.shader" '("apps/demos/worlds/data/gravel.cpm" "apps/demos/worlds/data/leaves.cpm") "apps/demos/worlds/gravel_room.shader" +feels_gravel +hap_leaf +floor_gravel '(97 100 84) '((22 42 11) (60 88 28) (12 42 42) (38 90 82) 0))
	(list "apps/demos/worlds/brick.shader" '("apps/demos/worlds/data/brick.cpm") "apps/demos/worlds/brick_room.shader" +feels_wood +hap_brick +floor_brick '(100 91 80) '((52 18 12) (80 36 23) (24 15 32) (46 32 54) 0))
	(list "apps/demos/worlds/kitchen.shader" '("apps/demos/worlds/data/kitchen.cpm") "apps/demos/worlds/kitchen_room.shader" +feels_wood +hap_china +floor_tile '(100 98 92) '((36 78 60) (50 88 72) (10 48 37) (18 60 48) 0))
	(list "apps/demos/worlds/stone.shader" '("apps/demos/worlds/data/flags.cpm" "apps/demos/worlds/data/granite.cpm") "apps/demos/worlds/stone_room.shader" +feels_wood +hap_granite +floor_flags '(92 100 91) '((36 36 37) (74 74 72) (18 21 28) (48 53 61) 0))
	(list "apps/demos/worlds/sand.shader" '("apps/demos/worlds/data/sand.cpm") "apps/demos/worlds/sand_room.shader" +feels_gravel +hap_castle +floor_sand '(100 94 78) '((78 62 41) (100 94 76) (22 26 40) (48 54 70) 0))
	(list "apps/demos/worlds/rain.shader" '("apps/demos/worlds/data/gravel.cpm") "apps/demos/worlds/rain_room.shader" +feels_wet +hap_coat +floor_rain '(90 96 100) '((92 54 5) (100 82 14) (32 22 12) (56 45 19) 0))
	(list "apps/demos/worlds/ice.shader" '("apps/demos/worlds/data/sand.cpm" "apps/demos/worlds/data/flags.cpm") "apps/demos/worlds/ice_room.shader" +feels_wet +hap_ice +floor_snow '(82 95 100) '((26 58 76) (72 92 100) (12 32 48) (42 64 80) 12))
	(list "apps/demos/worlds/lunar.shader" '("apps/demos/worlds/data/granite.cpm") "apps/demos/worlds/lunar_room.shader" +feels_moon +hap_foil +floor_dust '(100 97 90) '((82 50 14) (100 80 38) (38 31 30) (64 55 53) 0))
	(list "apps/demos/worlds/grass.shader" '() "apps/demos/worlds/grass_room.shader" +feels_gravel +hap_straw +floor_grass '(100 96 80) '((62 42 14) (100 88 50) (18 18 24) (48 49 55) 0))
	(list "apps/demos/worlds/jungle.shader" '("apps/demos/worlds/data/leaves.cpm") "apps/demos/worlds/jungle_room.shader" +feels_wood +hap_cane +floor_litter '(90 100 86) '((54 68 25) (92 82 38) (17 32 36) (32 50 55) 0))
	(list "apps/demos/worlds/tank.shader" '("apps/demos/worlds/data/sand.cpm" "apps/demos/worlds/data/gravel.cpm") "apps/demos/worlds/tank_room.shader" +feels_water +hap_coral +floor_water '(84 100 100) '((93 40 50) (100 84 68) (42 18 23) (48 40 33) 6))
	(list "apps/demos/worlds/jelly.shader" '() "apps/demos/worlds/jelly_room.shader" +feels_jelly +hap_jelly +floor_icing '(100 90 84) '((100 16 22) (100 52 14) (36 100 20) (68 22 100) 25) "apps/demos/worlds/jelly_vertex.shader")
	(list "apps/demos/worlds/globe.shader" '() "apps/demos/worlds/globe_room.shader" +feels_wet +hap_carol +floor_snow '(100 84 58) '((74 28 21) (92 84 68) (24 9 7) (32 28 22) 0) :nil :t)
	(list "apps/demos/worlds/grid.shader" '() "apps/demos/worlds/grid_room.shader" +feels_wood +hap_neon +floor_grid '(70 94 100) '((6 62 100) (100 40 6) (10 85 100) (100 42 5) 85) :nil :nil :t)
	(list "apps/demos/worlds/station.shader" '() "apps/demos/worlds/station_room.shader" +feels_wood +hap_hull +floor_deck '(94 98 100) '((62 64 66) (92 94 96) (12 14 18) (26 50 80) 0) :nil :nil :nil :t)
	(list "apps/demos/worlds/geode.shader" '() "apps/demos/worlds/geode_room.shader" +feels_wood +hap_gem +floor_flags '(100 90 96) '((30 26 22) (54 48 42) (34 10 60) (80 58 100) 15))
	(list "apps/demos/worlds/mirror.shader" '() "apps/demos/worlds/mirror_room.shader" +feels_wood +hap_china +floor_tile '(100 86 62) '((62 68 72) (96 98 100) (20 22 34) (60 66 84) 0))
	(list "apps/demos/worlds/pinball.shader" '() "apps/demos/worlds/pinball_room.shader" +feels_jelly +hap_bumper +floor_deck '(100 92 80) '((60 4 6) (88 84 76) (60 10 20) (100 30 44) 30))
	(list "apps/demos/worlds/toys.shader" '() "apps/demos/worlds/toys_room.shader" +feels_wood +hap_toy +floor_mat '(100 92 78) '((70 6 5) (86 58 6) (8 12 30) (30 36 60) 0))))

;a level as it is shown: it, a +made, the try at it, a (Roll), its theme,
;what is on its cells, are its worlds the same, the numbers of its meshes, its floor, its walls of
;both worlds and of the one and the other, and their bridges, its colours, one for each jump
;and where it goes, the pictures its theme reads, where its
;lamps are, its roofs, the planet it is over, (look-planet), or :nil, and its
;waters, a +water for each world that has some
(enums +level 0
	(enum made try themes on alike)
	(group mesh
		(enum floor both light_walls dark_walls light_bridges dark_bridges light_water dark_water flakes light_spill dark_spill light_slopes dark_slopes))
	(enum jumps pictures lamps roofs planet waters))

;the water of a world: its mesh's number, the world, the gates that are open
;as it is, a +play_open, and as it was before, and its top, (shape-water)
(enums +water 0
	(enum id world open was top))

;module
(env-push)

(defq +look_dir "apps/demos/worlds/" +look_vertex (cat +look_dir "level_vertex.shader")
	*look_sun_files* (list (cat +look_dir "level_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	*look_ball_files* (list +look_vertex (cat +look_dir "ball.shader"))
	*look_thing_files* (list +look_vertex (cat +look_dir "thing.shader"))
	*look_lamp_files* (list +look_vertex (cat +look_dir "lamp.shader"))
	*look_ray_files* (list +look_vertex (cat +look_dir "ray.shader"))
	*look_glow_files* (list +look_vertex (cat +look_dir "glow.shader"))
	*look_bridge_files* (list +look_vertex (cat +look_dir "bridge.shader"))
	*look_water_files* (list (cat +look_dir "water_vertex.shader") (cat +look_dir "water.shader"))
	*look_flake_files* (list (cat +look_dir "flake_vertex.shader") (cat +look_dir "flake.shader"))
	*look_spill_files* (list +look_vertex (cat +look_dir "spill.shader"))
	*look_trail_files* (list (cat +look_dir "trail_vertex.shader") (cat +look_dir "trail.shader"))
	*look_foe_files* (list +look_vertex (cat +look_dir "foe.shader"))
	;how long the black ball takes to be gone, seconds, how far it falls, and
	;how far down it is out of sight in the floor
	+look_foe_gone (n2d 0.6) +look_foe_falls (n2d 1.6) +look_foe_sinks +double_1/2
	;what glows of the black ball, that of one world and that which may go to
	;the other, and the colour of the light each leaves, by day and by night
	*look_foe_glow* (doubles +double_1/2 (const (n2d 0.06)) +double_1) *look_super_glow* (doubles +double_1 (const (n2d 0.07)) (const (n2d 0.02)))
	*look_foe_trail* (list (doubles +double_1/2 (const (n2d 0.14)) +double_1) (doubles (const (n2d 0.66)) (const (n2d 0.32)) +double_1))
	*look_super_trail* (list (doubles +double_1 (const (n2d 0.13)) +double_1/20) (doubles +double_1 (const (n2d 0.24)) +double_1/10))
	;the colour of the light a ball leaves, by day and by night
	*look_trail* (list (doubles +double_0 +double_1/2 +double_1) (doubles +double_1/20 (const (n2d 0.9)) +double_1))
	*look_beam_files* (list +look_vertex (cat +look_dir "beam.shader"))
	;the ball's pictures, how many pixels each is, as passes and as what a
	;draw names, and the ways across, up and on of the eye of each, as
	;./ball.shader has them
	+look_faces ''("east" "west" "up" "down" "south" "north") +look_face_pics ''("p east" "p west" "p up" "p down" "p south" "p north")
	+look_face_size 256 +look_face_near (n2d 0.02) +look_face_far (n2d 60)
	*look_ways* (map (# (map (# (apply (const doubles) (map (const n2d) %0))) %0)) '(
		((0 0 1) (0 1 0) (1 0 0)) ((0 0 -1) (0 1 0) (-1 0 0)) ((1 0 0) (0 0 1) (0 1 0))
		((1 0 0) (0 0 -1) (0 -1 0)) ((-1 0 0) (0 1 0) (0 0 1)) ((1 0 0) (0 1 0) (0 0 -1))))
	;how big a thing's disc is, how thick, how high an enemy's stands, how
	;big the end of a jump is, how big a pool of glue, and a tunnel's mouth,
	;and how wide and high a beam
	+look_thing (n2d 0.33) +look_thick (n2d 0.05) +look_enemy (n2d 0.2) +look_end (n2d 0.2) +look_glue (n2d 0.48) +look_mouth (n2d 0.38) +look_beam (n2d 0.3) +look_beam_high (n2d 1.3)
	;a flipper's bat: how far behind the middle of its cell its foot is, and
	;to a side, how far back it is at rest and how far round it goes, and how
	;long it is going up and coming back
	+bat_behind (n2d 0.33) +bat_aside (n2d 0.3) +bat_rest (n2d 0.1) +bat_swing (n2d 0.65) +bat_up (n2d 0.06) +bat_back (n2d 0.3)
	;a crusher's jaws: how far off the middle of its cell the face of one is,
	;open, shut, and shut on a ball, and where the wall behind it is
	+jaw_open (n2d 0.31) +jaw_shut (n2d 0.004) +jaw_on (n2d 0.16) +jaw_wall (n2d 0.45)
	;how high what is flat is made
	+look_flat (n2d 0.001)
	;a laser's beams: how high, half how long and how thick, and how far the
	;glow of one goes to each side
	+ray_high (n2d 0.2) +ray_long (n2d 0.52) +ray_thick (n2d 0.011) +ray_glow (n2d 0.17)
	;and a furnace's bars: half how long, how far from the middle of the
	;cell, how thick, and half how wide the glow over one is
	+bar_long (n2d 0.38) +bar_off (n2d 0.415) +bar_thick (n2d 0.016) +bar_glow (n2d 0.13)
	;the sign on a roof with something under it, how big, and its colour
	+look_mystery (n2d 0.28) *look_mystery* (doubles +double_1 (const (n2d 0.8)) (const (n2d 0.3)))
	;the lamps: the most there are, one to so many cells, none nearer than
	;this to another, squared; how high one is and how big, and the glow about
	;it; how bright by day and by night, and how far off one that is
	;not there is
	+look_lamps 8 +look_lamp_cells 24 +look_lamps_off 8
	+look_lamp_high (n2d 0.63) +look_lamp (n2d 0.09) +look_glow (n2d 0.55)
	+look_lamp_day (n2d 0.6) +look_lamp_night (n2d 3.2)
	+look_lamp_none (n2d 1000)
	;how much of a world there is to be for what is in it to be drawn
	+look_seen (n2d 0.004)
	;a planet's maps, how big, pixels; how fast it turns, radians a second,
	;and how long its weather takes to go round, seconds; and how far on it
	;is seen to slide for each cell the eye goes, as ./space.shader has it
	+look_planet_size ''(2048 1024) +look_planet_turns (n2d 0.01) +look_planet_weather (n2d 120) +look_space_slides (n2d 0.045)
	;how far down a weak wall goes as it is broken
	+look_hundred (n2d 100)
	*look_unit* (list (doubles +double_1 +double_0 +double_0) (doubles +double_0 +double_1 +double_0) (doubles +double_0 +double_0 +double_1))
	;the colours of what is on a level, by its +trick, the first where the
	;ball began, and of its jumps
	*look_colours* (map (# (apply (const doubles) (map (# (/ (n2d %0) +look_hundred)) %0))) '(
		(75 85 100) (0 0 0) (100 8 5) (100 8 5) (55 85 95) (100 72 10) (45 60 100) (100 66 84) (0 0 0) (25 100 45) (85 45 100) (0 0 0) (95 95 80) (100 34 58) (0 0 0) (0 0 0) (30 50 85) (70 100 12) (100 52 8) (0 0 0) (0 0 0) (100 34 5) (0 0 0) (0 0 0) (100 62 6)))
	*look_jumps* (map (# (apply (const doubles) (map (# (/ (n2d %0) +look_hundred)) %0))) '(
		(20 85 100) (100 85 35) (85 40 100) (35 100 70) (100 60 85) (60 65 100)))
	;the gates', by their number, a key as its gate, and how far down one
	;that is open goes
	*look_gates* (map (# (apply (const doubles) (map (# (/ (n2d %0) +look_hundred)) %0))) '((100 48 6) (12 100 88) (100 32 74)))
	+look_gate_down (n2d 0.56)
	;the signs that ./thing.shader draws by that are of no +trick: where the
	;ball began, or is flung to, a roof that hides something, a flipper's
	;bat, a machine, a gate
	+look_sign_ring +double_0 +look_sign_hidden +double_-1 +look_sign_bat +double_-2 +look_sign_machine +double_-3 +look_sign_gate (n2d 40)
	;and its parts of a machine: a crusher's jaw, what pushes it and the
	;plate it shuts over, a laser's plate, its post and a beam, the last a
	;hot bar too, a furnace's fire, and a trapdoor
	+look_part_jaw +double_0 +look_part_ram +double_1 +look_part_plate +double_2 +look_part_burnt +double_3 +look_part_post +double_4 +look_part_beam +double_5 +look_part_fire +double_6 +look_part_door (n2d 7)
	;how much wider that plate is than it is, to be square
	+look_square (n2d 1.8)
	;the meshes that are of no one level
	+look_ball 1 +look_puck 2 +look_weak 3 +look_sky 4 +look_foot 7 +look_gate 9 +look_bat 10 +look_jaw 11 +look_ram 12 +look_plate 13 +look_ray 14 +look_emitters 15 +look_trail 16 +look_trail_top 17 look_next 100)

(defun look-start (render)
	; (look-start render)
	;the meshes every level is drawn with
	(.-> render (:mesh +look_ball (shape-ball) +look_vertex) (:mesh +look_puck (shape-puck) +look_vertex)
		(:mesh +look_weak (shape-weak) +look_vertex) (:mesh +look_gate (shape-gate) +look_vertex) (:mesh +look_bat (shape-bat) +look_vertex)
		(:mesh +look_jaw (shape-jaw) +look_vertex) (:mesh +look_ram (shape-ram) +look_vertex) (:mesh +look_plate (shape-plate) +look_vertex)
		(:mesh +look_ray (shape-ray) +look_vertex)
		(:mesh +look_trail (trail-mesh (list (list +trail_part_glow -1 1 0 0) (list +trail_part_glow -1 1 1 1) (list +trail_part_side -1 -1 0 1) (list +trail_part_side 1 1 0 1))) (first *look_trail_files*))
		(:mesh +look_trail_top (trail-mesh (list (list +trail_part_top -1 1 1 1))) (first *look_trail_files*)) (:mesh +look_emitters (shape-emitters) +look_vertex) (:mesh +look_foot (shape-foot) +look_vertex) (:mesh +look_sky (sky-verts) "lib/gpu/shaders/sky_vertex.shader")))

(defun look-jumps (items)
	; (look-jumps items) -> (:nil | colour ...)
	;a colour for each jump or tunnel, the next there is, and the one that sends back
	;to it the same, but none for a bridge, whose other end is seen, nor a
	;spring or a flipper, that point to it
	(defq count 0)
	(reduce (lambda (out (trick cell world way uses to there))
			(push out (and (item-is? (list trick) +trait_sends) (not (item-is? (list trick) +trait_straight))
				(ifn (some (lambda ((trick from & & & back &) colour) (and colour (= from to) (= back cell) (/= to cell) colour)) items out)
					(elem-get *look_jumps* (% (dec (++ count)) (length *look_jumps*)))))))
		items (list)))

(defun look-lamps (board world)
	; (look-lamps board world) -> ((x z) ...)
	;where the lamps of a world of a level are, by its walls alone: on posts
	;that are there in it, any of them, so many for how big it is, apart. Not
	;those of its other world, but where the two are the same
	(enum-bind +board board w h start hole walls)
	(defq many (min +look_lamps (inc (/ (* w h) +look_lamp_cells))) posts (list) out (list) seed (rnd-hash (+ (* start 1000) hole) (length (elem-get board +board_items)) (if (and (= world +side_dark) (not (board-alike? board))) 4 3)))
	(each! (lambda ()
			(defq cell (!) x (% cell w) z (/ cell w))
			(when (and (> x 0) (> z 0))
				;the four walls that meet at its corner
				(defq by (logior (wall-at walls cell +go_north) (wall-at walls cell +go_west)
					(wall-at walls (- cell w 1) +go_south) (wall-at walls (- cell w 1) +go_east)))
				(if (bits? by world) (push posts (list (>> (rnd-hash-next (rnd-hash seed cell 5)) 12) x z)))))
		'() 0 (* w h))
	(each (lambda ((& x z))
			(and (< (length out) many) (notany (lambda ((ox oz)) (< (+ (* (- x ox) (- x ox)) (* (- z oz) (- z oz))) +look_lamps_off)) out)
				(push out (list x z))))
		(sort posts (# (- (first %0) (first %1)))))
	(map (# (map (const n2d) %0)) out))

(defun look-lamp (level dark)
	; (look-lamp level dark) -> colour
	;that of a level's lamps, its light world's look's and its dark one's
	(bind '(from to) (map (# (apply (const doubles) (map (# (/ (n2d %0) +look_hundred)) (elem-get %0 +theme_lamp)))) (elem-get level +level_themes)))
	(nums-add from (nums-scale (nums-sub to from) dark)))

(defun look-lamps-lit (level dark)
	; (look-lamps-lit level dark) -> (((x z) ...) much)
	;the lamps of a level that are lit, so much of the dark world there, and
	;how much, 0 to 1: those of the light world go down till half way to the
	;dark one, and then its own come up. All of it where the two are the same
	(bind '(in_light in_dark) (elem-get level +level_lamps))
	(if (elem-get level +level_alike) (list in_light +double_1)
		(list (if (< dark +double_1/2) in_light in_dark) (abs (- (* dark +double_2) +double_1)))))

(defun look-chip (theme night)
	; (look-chip theme night) -> ((name val) ...)
	;what a chip off a theme's wall is of, by day or by night, ./chip.shader's
	(bind '(day_deep day_pale night_deep night_pale own) (elem-get theme +theme_chip))
	(defq colour (# (apply (const doubles) (map (# (/ (n2d %0) +look_hundred)) %0))))
	(list (list 'deep (colour (if night night_deep day_deep))) (list 'pale (colour (if night night_pale day_pale))) (list 'own (/ (n2d own) +look_hundred))))

(defun look-lit (level down dark)
	; (look-lit level down dark) -> ((name val) ...)
	;the lamps of a level so far down, as its shaders are given them, one
	;there is not so far off it lights nothing, brighter in the dark
	(bind '(lamps much) (look-lamps-lit level dark))
	(defq of (lambda (from axis)
			(apply (const doubles) (map! (# (if (< (!) (length lamps)) (elem-get (elem-get lamps (!)) axis) +look_lamp_none)) '() from (+ from 4)))))
	(list (list 'lamps_x (of 0 0)) (list 'lamps_z (of 0 1)) (list 'more_x (of 4 0)) (list 'more_z (of 4 1)) (list 'lamps_y (- +look_lamp_high down))
		(list 'lamp_light (nums-scale (look-lamp level dark) (* much (+ +look_lamp_day (* dark (- +look_lamp_night +look_lamp_day))))))))

(defun look-theme (level dark)
	; (look-theme level dark) -> theme
	;that of a level's light world, or its dark one
	(elem-get (elem-get level +level_themes) (if dark 1 0)))

(defun look-files (theme)
	; (look-files theme) -> (vertex pixel)
	;the shaders a level is drawn with in a theme
	(list (ifn (if (> (length theme) +theme_vertex) (elem-get theme +theme_vertex)) +look_vertex) (elem-get theme +theme_lit)))

(defun look-slopes? (board world)
	; (look-slopes? board world) -> :t | :nil
	;has a world of a level a slope or a chute in it
	(some (# (and (item-is? %0 +trait_leans) (bits? (elem-get %0 +item_world) world))) (elem-get board +board_items)))

(defun look-flakes? (theme)
	; (look-flakes? theme) -> :t | :nil
	(if (> (length theme) +theme_flakes) (elem-get theme +theme_flakes)))

(defun look-spill? (theme)
	; (look-spill? theme) -> :t | :nil
	(if (> (length theme) +theme_spill) (elem-get theme +theme_spill)))

(defun look-planet? (theme)
	; (look-planet? theme) -> :t | :nil
	(if (> (length theme) +theme_planet) (elem-get theme +theme_planet)))

(defun look-planet (name w h)
	; (look-planet name w h) -> (pictures vals pole base facing)
	;the planet a level of w by h cells is over, that of its name, the same
	;one that name is to every app: its maps, and what ./space.shader is
	;given of it that stays as it is, where it is, about under the middle
	;of the level, how near, how its pole leans and how high over it the
	;level's light is, all by the name; and its pole, a way across that, and what longitude of it
	;is seen at first. One with rings is further off, so they are seen, and
	;leans to show them
	(bind '(near round off roll lean sun_up turned) (rnd-picks (rnd-name-seed (cat name " window")) 7))
	(defq planet (planet-of name) maps (planet-maps name planet :nil +look_planet_size) ringed (elem-get planet +globe_rings)
		mix (lambda (at from to) (+ from (* at (- to from))))
		round (* +double_2pi round) off (mix off +double_1/10 (const (n2d 0.4)))
		way (vec-norm (doubles (+ (* (n2d w) +look_space_slides +double_1/2) (* off (cos round))) +double_-1 (+ (* (n2d h) +look_space_slides +double_1/2) (* off (sin round)))))
		;north is up the view, and rolled, and leaned to the eye
		north (quat-vec3-rot (quat-axis-angle way (mix roll (const (n2d -0.7)) (const (n2d 0.7)))) (const (doubles +double_0 +double_0 +double_-1)))
		across (vec-norm (vec-cross-3d north way))
		pole (vec-norm (quat-vec3-rot (quat-axis-angle across (if ringed (mix lean +double_1/4 (const (n2d 0.7))) (mix lean (const (n2d -0.4)) (const (n2d 0.4)))))
			(vec-cross-3d way across)))
		facing (elem-get maps +planet_maps_facing))
	(list (slice maps +planet_maps_colour (inc +planet_maps_cloud))
		(cat (list (list 'planet (nums-scale way (if ringed (mix near (const (n2d 3.2)) (const (n2d 4.2))) (mix near (const (n2d 1.7)) (const (n2d 2.6))))))
				(list 'pole pole) (list 'space_high (mix sun_up +double_1/10 +double_1)))
			(planet-look-vals planet maps) (planet-ring-vals planet))
		pole (vec-norm (vec-cross-3d pole way))
		(if facing (+ facing (* +double_hpi (- turned +double_1/2))) (* +double_2pi turned))))

(defun look-planet-vals (level seconds)
	; (look-planet-vals level seconds) -> ((name val) ...)
	;what ./space.shader is given of a level's planet, turned so far and its
	;weather gone so far, none if it is over none
	(if (defq over (elem-get level +level_planet)) (progn
			(bind '(& vals pole base facing) over)
			(defq clock (/ seconds +look_planet_weather))
			(cat vals (list (list 'cloud_clock (- clock (floor clock)))
				(list 'meridian (quat-vec3-rot (quat-axis-angle pole (+ facing (* seconds +look_planet_turns))) base)))))
		'()))

(defun look-try (board themes &optional helped world)
	; (look-try board themes [helped world]) -> roll
	;a try at a level of two themes, (Roll): how the ball rolls is the light
	;one's, and the water is where there is some, in the one, or the other
	(defq feels (map (# (elem-get *feels* (elem-get %0 +theme_feel))) themes) try (Roll board (first feels) helped world))
	(set try :washes (map (# (elem-get %0 +feel_wash)) feels))
	try)

(defun look-level (render made themes name)
	; (look-level render made themes name) -> level
	;a level ready to be shown and played, its meshes made, of the two
	;themes its worlds are, the light's and the dark's, over the planet of
	;its name if one of those is
	(defq board (elem-get made +made_board) id look_next)
	(setq look_next (+ look_next (- +level_mesh_last +level_mesh_first -1)))
	(each (# (. render :mesh (+ id (!)) %0 +look_vertex))
		(list (shape-floor board) (shape-walls board +side_both) (shape-walls board +side_light) (shape-walls board +side_dark) (shape-bridges board +side_light) (shape-bridges board +side_dark)))
	(defq try (look-try board themes))
	(defq waters (list))
	(each (lambda (id world hard)
			(when (> hard +double_0)
				(. render :mesh id (defq top (shape-water board world)) (first *look_water_files*))
				(push waters (list id world 0 0 top))))
		(list (+ id 6) (+ id 7)) (list +side_light +side_dark) (get :washes try))
	(if (some look-flakes? themes) (. render :mesh (+ id 8) (shape-flakes board) (first *look_flake_files*)))
	(each (lambda (id theme world) (if (look-spill? theme) (. render :mesh id (shape-spill board world) +look_vertex)))
		(list (+ id 9) (+ id 10)) themes (list +side_light +side_dark))
	(each (lambda (id world) (if (look-slopes? board world) (. render :mesh id (shape-slopes board world) +look_vertex)))
		(list (+ id 11) (+ id 12)) (list +side_light +side_dark))
	(defq planet (if (some look-planet? themes) (look-planet name (elem-get board +board_w) (elem-get board +board_h))))
	(list made try themes (board-on board) (board-alike? board) id (inc id) (+ id 2) (+ id 3) (+ id 4) (+ id 5) (+ id 6) (+ id 7) (+ id 8) (+ id 9) (+ id 10) (+ id 11) (+ id 12)
		(look-jumps (elem-get board +board_items))
		(map (lambda (theme)
				(if (look-planet? theme) (first planet) (map (# (. (shader-strip-picture (canvas-load %0 (+ +load_flag_noswap +load_flag_nodes))) :swap +swap_write)) (elem-get theme +theme_pictures))))
			themes)
		(map (# (look-lamps board %0)) (list +side_light +side_dark)) (board-roofs board) planet waters))

(defun look-waters (render level)
	; (look-waters render level)
	;the water of a level made again as a gate of it is opened, or a try
	;begins again with them shut, a world's a frame, before it is drawn
	(defq open (elem-get (get :play (elem-get level +level_try)) +play_open) board (elem-get (elem-get level +level_made) +made_board))
	(some (lambda (water)
			(bind '(id world is & top) water)
			(unless (= is open)
				(. render :mesh id (setq top (shape-water board world open top)) (first *look_water_files*))
				(elem-set water +water_open open)
				(elem-set water +water_was is)
				(elem-set water +water_top top)
				:t))
		(elem-get level +level_waters)))

(defun look-opened (try water)
	; (look-opened try water) -> 0 to 1
	;how far a water has gone from what it was to what it is, as the gates
	;it is newly let through go down
	(defq new (logand (elem-get water +water_open) (lognot (elem-get water +water_was))))
	(defq k (reduce (lambda (least (& & & bit down)) (if (= 0 (logand new bit)) least (min least (ifn down +double_0)))) (get :gates try) +double_1))
	(* k k (- +double_3 (* +double_2 k))))

(defun look-end (render level)
	; (look-end render level)
	;a level's meshes let go of
	(each! (# (. render :unmesh %0)) (list level) +level_mesh_first (inc +level_mesh_last)))

(defun look-model (x y z &optional wide high)
	; (look-model x y z [wide high]) -> mat4
	;a thing at a place, so big across and so high, 1 if not said
	(setd wide +double_1 high wide)
	(bind '(ax ay az) *look_unit*)
	(mat4x4-axes (nums-scale ax wide) (nums-scale ay high) (nums-scale az wide) (list x y z)))

(defun look-nearer (model eye)
	; (look-nearer model eye) -> mat4
	;a thing in the same place on the view, and that much nearer to the eye
	;it goes over what is there: less of it all, about the eye
	(defq k (const (n2d 0.9995)) out (cat model))
	(each! (lambda (part) (elem-set out (!) (* k part))) (list model) 0 12)
	(each (lambda (i at) (elem-set out i (+ (elem-get out i) (* (- +double_1 k) at)))) '(3 7 11) eye)
	out)

(defun look-add (id model vals files pictures &optional cull)
	; (look-add id model vals files pictures [cull])
	;one more to draw, in the light's map too if it is casting, sun_out
	(push draws (list id (cat (list (list 'model model)) view_in) vals pictures files cull)))

(defun look-thing (id model cover sign colour turn bright)
	; (look-thing id model cover sign colour turn bright)
	;one more that ./thing.shader draws, a pad, a gate, what stands on a
	;cell: how much there is of it, which sign it has, a +trick or a
	;+look_sign, its colour, its turn, of a machine which +look_part it is,
	;and how it is lit, 1 as it is. What all of them have is the caller's of_things
	(look-add id model (cat (list (list 'cover cover) (list 'sign sign) (list 'colour colour) (list 'turn turn) (list 'bright bright)) of_things) *look_thing_files* things))

(defun look-cast (id model &optional here)
	; (look-cast id model [here])
	;one more that casts shade, but one of a world of which there is so much,
	;0 to 1, only from half way: the shade is of one world or the other
	(and casts (or (not here) (> here +double_1/2)) (push casts (list id (list (list 'model model) (list 'sun_lens sun_lens)) '() '() *look_sun_files*))))

(defun bat-swung (batted cell seconds)
	; (bat-swung batted cell seconds) -> double
	;how far round a flipper is, 0 at rest to 1, batted the cell of the last
	;to go and when, seconds: up at once, and slowly back
	(defq since (if (= (first batted) cell) (- seconds (second batted)) +double_-1))
	(cond
		((< since +double_0) +double_0)
		((< since +bat_up) (/ since +bat_up))
		((max +double_0 (- +double_1 (/ (- since +bat_up) +bat_back))))))

(defun look-bat (x y z way swung)
	; (look-bat x y z way swung) -> mat4x4
	;where a flipper's bat is, on a cell with its middle there: behind it and
	;across it, turned about its foot towards the way it bats
	(bind '(fx fz) (map (const n2d) (elem-get *roll_ways* way)))
	(defq a (- (* swung (+ +bat_rest +bat_swing)) +bat_rest) c (cos a) s (sin a)
		;along it, and across it
		dx (- (* s fx) (* c fz)) dz (+ (* c fx) (* s fz)))
	(mat4x4-axes (doubles dx +double_0 dz) (second *look_unit*) (doubles (neg dz) +double_0 dx)
		(list (- x (* +bat_behind fx) (* +bat_aside (neg fz))) y (- z (* +bat_behind fz) (* +bat_aside fx)))))

(defun look-ray (x y z side wide high)
	; (look-ray x y z side wide high) -> mat4x4
	;a beam of a laser on a cell with its middle there, from corner to corner,
	;side 1 or -1 the one or the other, half so wide and so high
	(defq k (const (sqrt +double_1/2)) s (* k side))
	(mat4x4-axes (doubles (* k +ray_long) +double_0 (* s +ray_long)) (doubles +double_0 high +double_0) (doubles (* (neg s) wide) +double_0 (* k wide))
		(list x (+ y +ray_high) z)))

(defun look-bars (board cell world y wide high)
	; (look-bars board cell world y wide high) -> (mat4x4 ...)
	;the hot bars of a furnace's cell, one along each wall it has in its
	;world, of a level whose floor is at y, half so wide and so high
	(bind '(x & z) (roll-at (first board) cell))
	(reduce! (lambda (out way)
			(when (wall-stops? (elem-get board +board_walls) cell way world)
				(bind '(east south) (map (const n2d) (elem-get '((0 -1) (1 0) (0 1) (-1 0)) way)))
				(push out (mat4x4-axes (doubles (* south +bar_long) +double_0 (* east +bar_long)) (doubles +double_0 high +double_0)
					(doubles (* (neg east) wide) +double_0 (* south wide)) (list (+ x (* east +bar_off)) (+ y +ray_high) (+ z (* south +bar_off))))))
			out)
		(list (list +go_north +go_east +go_south +go_west)) (list)))

(defun look-rays (level view_in cover dark down seconds)
	; (look-rays level view_in cover dark down seconds) -> draws
	;the glow of each laser's beams, of each furnace, and of the bars on its
	;walls, over all that is under them, of a level so far down
	(defq draws (list) board (first (elem-get level +level_made)) try (elem-get level +level_try) w (first board))
	(each (lambda ((trick cell world &ignore))
			(when (= trick +trick_furnace)
				(defq strong (* cover (if (= world +side_dark) dark (- +double_1 dark)) (+ (const (n2d 0.3)) (* (const (n2d 0.04)) (sin (* +double_3 seconds)))))
					hot (list 'colour (elem-get *look_colours* trick)))
				(when (> strong +double_0)
					(bind '(x & z) (roll-at w cell))
					(look-add +look_puck (look-model x (- +double_1/10 down) z (const (n2d 0.95)) +look_flat)
						(list hot (list 'strong strong)) *look_glow_files* '() :none)
					(each (# (look-add +look_ray %0 (list hot (list 'strong (* +double_3 strong)) (list 'seconds seconds)) *look_ray_files* '() :none))
						(look-bars board cell world (neg down) +bar_glow +look_flat))))
			(when (= trick +trick_laser)
				(defq strong (* cover (. try :lit cell) (if (= world +side_dark) dark (- +double_1 dark))))
				(when (> strong +double_0)
					(bind '(x & z) (roll-at w cell))
					(each (# (look-add +look_ray (look-ray x (neg down) z %0 +ray_glow +look_flat)
							(list (list 'colour (elem-get *look_colours* +trick_trap)) (list 'strong strong) (list 'seconds seconds)) *look_ray_files* '() :none))
						(list +double_1 +double_-1)))))
		(elem-get board +board_items))
	draws)

(defun look-draws (level eye view_in lit_in cover dark down left seconds casts sun_lens sun_pic &optional near)
	; (look-draws level eye view_in lit_in cover dark down left seconds casts sun_lens sun_pic [near]) -> draws
	;a level: view_in its vertex shader's, the eye's, lit_in ./theme.shader's,
	;cover how much of it there is, 0 to 1, dark how much of the dark world,
	;down how far below 0 it is, left is the ball gone through its hole; what casts shade put in casts, for the
	;light's eye, if that is not :nil; sun_pic the light's map, the first
	;picture of every shader that imports ./theme.shader. near is (x z far),
	;the things further off than that, east or south, left out, all there if
	;not said
	(enum-bind +level level made try themes on alike floor both light_walls dark_walls light_bridges dark_bridges light_water dark_water flakes light_spill dark_spill light_slopes dark_slopes jumps pictures lamps roofs)
	(defq lit_in (cat lit_in (look-lit level down dark) (look-planet-vals level seconds) (list (list 'wash (get :wash try)) (list 'stirred (elem-get (get :flurry try) 4)))) sun_pics (list sun_pic) light_pics (cat sun_pics (first pictures)) dark_pics (cat sun_pics (second pictures)) things sun_pics draws (list) y (neg down)
		light_files (look-files (first themes)) dark_files (look-files (second themes))
		;what walls that shake go by
		view_in (cat (list (list 'wobble (doubles (first (get :wobble try)) (second (get :wobble try)) (- (get :clock try) (get :jolted try)) +double_0)) (list 'jolt (get :jolt try))) view_in) mixed (nql (second light_files) (second dark_files)) at (look-model +double_0 y +double_0)
		in_light (* cover (- +double_1 dark)) in_dark (* cover dark) board (elem-get made +made_board) w (first board)
		all (cat (list (list 'cover cover) (list 'only_dark +double_0)) lit_in)
		of_light (cat (list (list 'cover in_light) (list 'only_dark +double_0)) lit_in) of_dark (cat (list (list 'cover in_dark) (list 'only_dark +double_0)) lit_in)
		;what is there in both worlds is of the one theme, or of the light's
		;and the dark's over it as far as that is come, a hair nearer the eye
		there (lambda (id m)
			(if (or (not mixed) (< dark +double_1)) (look-add id m all light_files light_pics))
			(and mixed (> dark +double_0)
				(look-add id (if (< dark +double_1) (look-nearer m eye) m) (cat (list (list 'cover cover) (list 'only_dark (if (< dark +double_1) +double_1 +double_0))) lit_in) dark_files dark_pics)))
		near? (lambda (x z) (or (not near) (and (< (abs (- x (first near))) (third near)) (< (abs (- z (second near))) (third near)))))
		near_cell? (lambda (cell) (near? (+ (n2d (% cell w)) +double_1/2) (+ (n2d (/ cell w)) +double_1/2)))
		seen (# (> %0 +look_seen)) world_cover (# (if (= %0 +side_dark) in_dark (if (= %0 +side_light) in_light cover))))
	(defq of_things (cat (list (list 'seconds seconds)) lit_in)
		;of a crusher or a laser, in the red of what ends a try
		part (lambda (mesh m kind) (look-thing mesh m here +look_sign_machine (elem-get *look_colours* +trick_trap) kind bright)))
	(there floor at)
	(bind '(lamps_on much) (look-lamps-lit level dark))
	(each (lambda ((x z)) (if (near? x z) (look-add +look_ball (look-model x (+ y +look_lamp_high) z +look_lamp) (cat (list (list 'cover (* cover much)) (list 'colour (look-lamp level dark))) lit_in) *look_lamp_files* '()))) (if (seen much) lamps_on '()))
	(look-cast floor at)
	;the hole's foot, gone from one that is left for the next
	(bind '(hx & hz) (roll-at w (elem-get board +board_hole)))
	(unless left (there +look_foot (look-model hx y hz)))
	(there both at)
	(look-cast both at)
	(when (seen in_light)
		(look-add light_walls at of_light light_files light_pics)
		(look-cast light_walls at in_light))
	(when (seen in_dark)
		(look-add dark_walls at of_dark dark_files dark_pics)
		(look-cast dark_walls at in_dark))
	;the slopes of each, of its look's own floor
	(each (lambda (id world here of files pics)
			(when (and (seen here) (look-slopes? board world))
				(look-add id at of files pics)
				(look-cast id at here)))
		(list light_slopes dark_slopes) (list +side_light +side_dark) (list in_light in_dark) (list of_light of_dark) (list light_files dark_files) (list light_pics dark_pics))
	;the bridges of each world, if it has any
	(each (lambda (id world here)
			(when (and (seen here) (some (# (and (= (first %0) +trick_bridge) (= (elem-get %0 +item_world) world))) (elem-get board +board_items)))
				(look-add id at (cat (list (list 'cover here)) lit_in) *look_bridge_files* things)
				(look-cast id at here)))
		(list light_bridges dark_bridges) (list +side_light +side_dark) (list in_light in_dark))
	;the weak walls that stand
	(each (lambda ((cell way (px & pz) gone))
			(unless (or gone (not (near? px pz)))
				(bind '(ax ay az) *look_unit*)
				(defq m (if (or (= way +go_north) (= way +go_south)) (look-model px y pz) (mat4x4-axes az ay (nums-scale ax +double_-1) (list px y pz))))
				(there +look_weak m)
				(look-cast +look_weak m)))
		(get :weaks try))
	;the gates, going down as they are opened
	(each (lambda ((cell way (px & pz) bit down))
			(setd down +double_0)
			(when (and (< down +double_1) (near? px pz))
				(bind '(ax ay az) *look_unit*)
				(defq which (find bit '(1 2 4)) py (- y (* +look_gate_down down down))
					m (if (or (= way +go_north) (= way +go_south)) (look-model px py pz) (mat4x4-axes az ay (nums-scale ax +double_-1) (list px py pz))))
				(look-thing +look_gate m cover +look_sign_gate (elem-get *look_gates* which) (n2d which) +double_1)
				(if (< down +double_1/2) (look-cast +look_gate m))))
		(get :gates try))
	;what is on the floor, in its own world, dim if it is asleep, or a key
	;whose gate is open, or a help that has been had, or a pad that is spent
	;where the ball began, in both
	(bind '(x & z) (roll-at w (elem-get board +board_start)))
	(look-thing +look_puck (look-model x y z +look_thing (* +look_thick +double_1/2)) cover +look_sign_ring (first *look_colours*) +double_0 (const (n2d 0.6)))
	;a sign on a roof that hides something, that goes with it where walls
	;shake: drawn by the look of the world the roof is in
	(each (lambda ((world cell step long hides))
			(when (and hides (seen (defq here (world_cover world))))
				(defq east (= step 1) half (/ (n2d long) +double_2) x (+ (n2d (% cell w)) (if east half +double_1/2)) z (+ (n2d (/ cell w)) (if east +double_1/2 half)))
				(defq view_in (cat (list (list 'rides +shape_ridge)) view_in)
					*look_thing_files* (list (first (if (or (= world +side_dark) (and (/= world +side_light) (> dark +double_1/2))) dark_files light_files)) (second *look_thing_files*)))
				(look-thing +look_puck (look-model x (+ y (const (- +shape_ridge (n2d 0.03)))) z +look_mystery +look_thick) here +look_sign_hidden *look_mystery* +double_0 +double_1)))
		roofs)
	;the water of each world that has some, seen through, so over all that
	(each (lambda (water)
			(when (seen (defq here (world_cover (elem-get water +water_world))))
				;what is as high as the water says is for the vertices to know
				(defq view_in (cat (list (list 'wash (get :wash try)) (list 'opened (look-opened try water))) view_in))
				(look-add (elem-get water +water_id) at (cat (list (list 'cover here)) lit_in) *look_water_files* things :none)))
		(elem-get level +level_waters))
	(defq asleep (get :spared try) open (elem-get (get :play try) +play_open))
	(each (lambda (item jump)
			(enum-bind +item item trick cell world way uses to there)
			(defq here (if (near_cell? cell) (world_cover world) +double_0) across :nil along :nil)
			(when (and (= trick +trick_crusher) (seen here))
				(bind '(x & z) (roll-at w cell))
				(bind '(ax ay az) *look_unit*)
				(defq bright (. try :shut cell) face (max (if (= cell (get :crushed try)) +jaw_on +jaw_shut) (* +jaw_open (- +double_1 bright))))
				;across the passage, down the board or along it
				(if (= way +go_east) (setq across az along ax) (setq across (nums-scale ax +double_-1) along az))
				(part +look_plate (mat4x4-axes along ay across (list x y z)) +look_part_plate)
				(each (lambda (side)
						(defq to (nums-scale across side) from (nums-scale along side) long (- +jaw_wall face (const (n2d 0.12)))
							at (nums-add (doubles x y z) (nums-scale to face)) m (mat4x4-axes from ay to at))
						(part +look_jaw m +look_part_jaw)
						(look-cast +look_jaw m here)
						(if (> long +double_0) (part +look_ram (mat4x4-axes from ay (nums-scale to long) (nums-add at (nums-scale to (const (n2d 0.12))))) +look_part_ram)))
					(const (doubles +double_1 +double_-1))))
			(when (and (= trick +trick_laser) (seen here))
				(bind '(x & z) (roll-at w cell))
				(defq bright (. try :lit cell))
				(bind '(ax ay az) *look_unit*)
				(part +look_plate (mat4x4-axes (nums-scale ax +look_square) ay az (list x y z)) +look_part_burnt)
				(part +look_emitters (look-model x y z) +look_part_post)
				(look-cast +look_emitters (look-model x y z) here)
				(if (> bright +double_1/2) (each (# (part +look_ray (look-ray x y z %0 +ray_thick +ray_thick) +look_part_beam)) (list +double_1 +double_-1))))
			(when (and (= trick +trick_furnace) (seen here))
				(bind '(x & z) (roll-at w cell))
				(bind '(ax ay az) *look_unit*)
				(look-thing +look_plate (mat4x4-axes (nums-scale ax +look_square) ay az (list x y z)) here +look_sign_machine (elem-get *look_colours* trick) +look_part_fire +double_1)
				(each (# (look-thing +look_ray %0 here +look_sign_machine (elem-get *look_colours* trick) +look_part_beam (const (n2d 0.35))))
					(look-bars board cell world y +bar_thick +bar_thick)))
			(when (and (= trick +trick_trapdoor) (seen here))
				(bind '(x & z) (roll-at w cell))
				(bind '(ax ay az) *look_unit*)
				(look-thing +look_plate (mat4x4-axes (nums-scale ax +look_square) ay az (list x y z)) here +look_sign_machine (elem-get *look_colours* trick) +look_part_door
					(if (= cell (get :dropped try)) +double_1 +double_0)))
			(when (and (item-is? (list trick) +trait_sign) (seen here))
				(bind '(x & z) (roll-at w cell))
				(defq enemy (= trick +trick_enemy) key (= trick +trick_key) dim (or (= cell asleep) (find cell (. try :spent)) (and key (/= 0 (logand open (<< 1 way)))) (and (= trick +trick_help) (find cell (get :helped try))))
					m (look-model x y z (case trick (+trick_glue +look_glue) (+trick_tunnel +look_mouth) (:t +look_thing)) (if (or (= trick +trick_glue) (= trick +trick_tunnel)) (const (* +look_thick +double_1/4)) (if enemy (* +look_enemy (if (= cell asleep) +double_1 (+ +double_1 (* +double_1/8 (sin (* +double_4 seconds)))))) +look_thick))))
				(look-thing +look_puck m here (n2d trick) (ifn jump (if key (elem-get *look_gates* way) (elem-get *look_colours* trick))) (if key (n2d way) (* +double_hpi (n2d way))) (if dim (const (n2d 0.15)) +double_1))
				(if enemy (look-cast +look_puck m here))
				(when (= trick +trick_flipper)
					(defq m (look-bat x y z way (bat-swung (get :batted try) cell seconds)))
					(look-thing +look_bat m here +look_sign_bat (elem-get *look_colours* trick) +double_0 +double_1)
					(look-cast +look_bat m here)))
			;where a jump goes to, a small one of its colour, and a mark where a
			;spring or a flipper sends to
			(defq flung (item-is? (list trick) +trait_straight))
			(when (and (or jump flung) (/= to cell) (not (elem-get on to)) (near_cell? to) (seen (defq end (world_cover there))))
				(bind '(x & z) (roll-at w to))
				(look-thing +look_puck (look-model x y z +look_end (* +look_thick +double_1/2)) end (if flung +look_sign_ring (const (n2d +trick_jump))) (ifn jump (elem-get *look_colours* trick)) +double_0 +double_1/2)))
		(elem-get board +board_items) jumps)
	;the light on the floor by the walls of a world whose walls glow
	(each (lambda (id theme here dusk)
			(and (look-spill? theme) (seen here)
				(look-add id at (list (list 'cover here) (list 'dusk dusk) (list 'seconds seconds)) *look_spill_files* '() :none)))
		(list light_spill dark_spill) themes (list in_light in_dark) (list +double_0 +double_1))
	draws)

(defun look-snow (level eye view_in lit_in cover dark down)
	; (look-snow level eye view_in lit_in cover dark down) -> draws
	;the snow of each world of a level that is in a globe, as (look-draws) has
	;them. It is seen through, so it is to be drawn after all it may fly
	;over: the level, the balls and the room
	(enum-bind +level level made try themes on alike floor both light_walls dark_walls light_bridges dark_bridges light_water dark_water flakes)
	(defq draws (list))
	(each (lambda (theme here)
			(when (and (look-flakes? theme) (> here +look_seen))
				(bind '(east south & & up round) (get :flurry try))
				(defq view_in (cat (list (list 'eye eye) (list 'flurry (doubles east south up round))) view_in))
				(look-add flakes (look-model +double_0 (neg down) +double_0) (cat (list (list 'cover here)) lit_in) *look_flake_files* '() :none)))
		themes (list (* cover (- +double_1 dark)) (* cover dark)))
	draws)

(defun look-ball (at size view_in lit_in whole cracked melted heat weight colour seconds casts sun_lens sun_pic)
	; (look-ball at size view_in lit_in whole cracked melted heat weight colour seconds casts sun_lens sun_pic) -> draws
	;the ball, whole 1 all of it to 0 none, as a jump of that colour takes it,
	;or cracked, 0 not to 1, and gone a piece at a time, or melted, 0 not to 1
	;a pool, and how hot, 0 to 1, and how heavy, 1, or light, -1
	(defq draws (list) m (look-model (first at) (second at) (third at) (* size (+ +double_1 (* melted (const (n2d 0.45))))) (* size (- +double_1 (* melted (const (n2d 0.8)))))))
	(when (> whole +double_0)
		(look-add +look_ball m (cat (list (list 'cover +double_1) (list 'whole whole) (list 'cracked cracked) (list 'melted melted) (list 'heat heat) (list 'weight weight) (list 'colour colour) (list 'seconds seconds)) lit_in) *look_ball_files* (cat (list sun_pic) +look_face_pics))
		(look-cast +look_ball m whole))
	draws)

(defun look-beam (at strong view_in colour seconds)
	; (look-beam at strong view_in colour seconds) -> draws
	;the column of light at a place, strong 0 none to 1
	(defq draws (list))
	(if (> strong +double_0)
		(look-add +look_puck (look-model (first at) (second at) (third at) +look_beam +look_beam_high)
			(list (list 'colour colour) (list 'strong strong) (list 'seconds seconds)) *look_beam_files* '() :none))
	draws)

(defun look-trail (trail at dusk lens eye cover seconds &optional colours)
	; (look-trail trail at dusk lens eye cover seconds [colours]) -> draws
	;the light a ball that is at a place has left, by day or, dusk :t, by
	;night, of two colours, *look_trail* if not said: its top over the rest of it
	(setd colours *look_trail*)
	(defq pieces (trail-pieces trail at seconds))
	(if (empty? pieces) '()
		(map (# (list (list %0 pieces) (list (list 'lens lens) (list 'eye eye) (list 'down +double_0))
				(list (list 'colour (elem-get colours (if dusk 1 0))) (list 'cover cover)) '() *look_trail_files* :none))
			(list +look_trail +look_trail_top))))

(defun look-glows (level view_in cover dark down)
	; (look-glows level view_in cover dark down) -> draws
	;the glow about each lamp of a level that is lit, so far down
	(bind '(lamps much) (look-lamps-lit level dark))
	(defq draws (list) strong (* cover much (+ +double_1/4 (* +double_1/2 dark))))
	(each (lambda ((x z))
			(look-add +look_puck (look-model x (- +look_lamp_high down) z +look_glow +look_flat)
				(list (list 'colour (look-lamp level dark)) (list 'strong strong)) *look_glow_files* '() :none))
		(if (> strong +double_0) lamps '()))
	draws)

(defun look-room (level theme seconds forward right up spread sun_room sun_light dark)
	; (look-room level theme seconds forward right up spread sun_room sun_light dark) -> draws
	;the room a level is in, its theme's, from an eye whose ways these are
	(list (list +look_sky '() (cat (if (look-planet? theme) (look-planet-vals level seconds) '()) (list (list 'forward forward) (list 'right right) (list 'up up) (list 'spread (doubles spread spread))
			(list 'sun_room sun_room) (list 'sun_light sun_light) (list 'dark dark) (list 'lit_up +double_1)))
		(if (look-planet? theme) (first (elem-get level +level_planet)) '()) (list "lib/gpu/shaders/sky_vertex.shader" (elem-get theme +theme_room)))))

(defun look-faces (middle seen_by &optional turn)
	; (look-faces middle seen_by [turn]) -> passes
	;what is seen from the ball's middle, six passes, each what (seen_by view
	;forward right up) gives of an eye that sees a quarter round. With turn, a
	;count of the frames, two of them, that go by turns: the others are as
	;they were last drawn
	(defq lens (view-lens +double_1 +double_1 +look_face_near +look_face_far))
	(defq out (list))
	(each (lambda (name (right up forward))
			(if (or (not turn) (= (% (!) 3) (% turn 3)))
				(push out (list name +look_face_size +look_face_size :t (seen_by (view-matrix lens (view-look right up forward) middle) forward right up)))))
		+look_faces *look_ways*)
	out)

;module
(defun look-foe (foe view_in lit_in here seconds casts sun_lens sun_pic)
	; (look-foe foe view_in lit_in here seconds casts sun_lens sun_pic) -> draws
	;the black ball, ./foe.inc, here how much there is of its world, 0 to 1:
	;down a hole if that had it, and drawn in to nothing by what else did, and
	;as far into the floor as it has sunk
	(defq draws (list) by (. foe :gone) k (if by (/ (get :gone_for foe) +look_foe_gone) +double_0) at (. foe :stands) falls (or (eql by +trick_gap) (eql by +trick_trapdoor)))
	(when (and (< k +double_1) (> here +look_seen))
		(defq m (look-model (first at) (- (+ (second at) (const (- +foe_radius +foe_body))) (if falls (* +look_foe_falls k k) (* +look_foe_sinks (- +double_1 (get :up foe))))) (third at) (* +foe_radius (if falls +double_1 (- +double_1 (* k k))))))
		(look-add +look_ball m (cat (list (list 'cover here) (list 'looks (doubles (first (get :look foe)) +double_0 (second (get :look foe))))
			(list 'ember (if (get :super foe) *look_super_glow* *look_foe_glow*)) (list 'angry (get :lit foe)) (list 'seconds seconds)) lit_in) *look_foe_files* (list sun_pic))
		(look-cast +look_ball m here))
	draws)

(export-symbols '(look-waters look-slopes? look-lamps-lit look-chip look-foe *look_foe_trail* *look_super_trail* *look_foe_glow* *look_super_glow* *look_foe_files* look-files look-trail *look_trail* *look_trail_files* look-flakes? look-spill? look-planet? look-planet look-planet-vals look-bat bat-swung look-start look-level look-try look-theme look-jumps look-nearer look-end look-draws look-snow look-ball look-beam look-glows look-lamps look-lit look-room look-faces look-model look-add look-cast
	*look_colours* *look_gates* *look_jumps* *look_ways* *look_unit* *look_sun_files* *look_ball_files* *look_thing_files* *look_bridge_files* *look_lamp_files* *look_glow_files* *look_ray_files* *look_flake_files* *look_spill_files* look-rays *look_mystery* *look_beam_files* *look_water_files* look_next +look_puck +look_sky))
(env-pop)
