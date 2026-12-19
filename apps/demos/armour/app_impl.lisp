(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/math/matrix.inc")
(import "lib/math/view.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/detail.inc")
(import "lib/gpu/sub_frames.inc")
(import "lib/gpu/shapes.inc")
(import "lib/gpu/day.inc")
(import "lib/gpu/sun.inc")
(import "lib/gpu/particles.inc")
(import "lib/gpu/bolts.inc")
(import "lib/gpu/fires.inc")
(import "lib/gpu/lights.inc")
(import "lib/math/random.inc")
(import "apps/media/jukebox/music.inc")
(import "service/audio/app.inc")
(import "lib/audio/grains.inc")
(import "lib/consts/numbers.inc")
(import "lib/consts/scodes.inc")
(import "./buildings.inc")
(import "./jobs.inc")
(import "./wreck.inc")
(import "./damage.inc")
(import "./trees.inc")

;A walking machine in a city made from the name typed, its seed, city.inc:
;its blocks and roads a tile at a time by a farm of children, the nearest
;first, and the badlands round it, under the sky of a day that goes round,
;lib/gpu/day.inc, drawn by a (Render-tris), lib/gpu/render_farm.inc. You
;are in its cockpit: its legs walk where the arrow keys say, or the
;autopilot's, and its body turns from the hip to face where the pointer
;is, slowly, as a heavy machine does. docs/apps/armour.md

(enums +event +event_user
	(enum name walk mode prev music next day))

;the timer is last, what is first in the list is what is read first, and
;a frame can take longer than a tick
(enums +select 0
	(enum main tip task reply music music_song music_tick timer))

;the frame's sizes, the min and max buttons
(defq +sizes ''((854 480) (1366 768) (1706 960)) +small ''(854 480))

(defq +timer_rate (/ 1000000 60)
	;how many times what this task took over a frame till the next, so it
	;has a quarter of its node at most, half when the GPU draws the frames
	+pace 4 +pace_gpu 2
	;how high the frame is at a distance of 1, and how near and far it sees
	+spread_y +double_1/2 +near +double_1 +far (n2d 9000)
	;the walker: how high its eye, how fast it walks at most, forward and
	;back, how fast it gets up to it and how fast it stops, how fast its
	;legs turn, a second
	+eye_high +double_10 +walk_most (n2d 8) +walk_back +double_3 +walk_up (n2d 2.5) +walk_down +double_5
	+leg_turn (n2d 0.45)
	;its body: how fast it turns at most, a second, and how fast for each of
	;the angle to where it is to face, the share of the picture's half
	;either side of its middle in which the pointer turns it not, how far it
	;turns from its legs before they step round to follow, and how far it
	;looks down and up
	+body_turn (n2d 0.9) +body_follow +double_2 +stick_dead (n2d 0.3) +twist_most (n2d 2.09) +look_down (n2d -0.4) +look_up (n2d 0.6)
	;a step: how far, how far the eye dips and sways as it goes, and how
	;hard the view is jolted as a foot comes down
	+stride (n2d 6.5) +dip (n2d 0.22) +sway (n2d 0.12) +jolt (n2d 0.012)
	;a step's sounds, the left foot's and the right's, how far into each the
	;foot comes down, how loud and how far to the side of the foot; how slow a step under way is finished at
	;the least, and how long the jolt of a foot coming down lasts
	+step_files ''("media/sounds/mechs/step_1.wav" "media/sounds/mechs/step_2.wav") +step_lead (n2d 0.44) +step_loud (n2d 0.8) +step_pan 40
	+step_least (n2d 1.5) +jolt_for (n2d 0.15)
	;how near the edge it may go, and how near a junction the autopilot
	;counts as there
	+edge_keep (n2d 10) +auto_there (n2d 6)
	;crashing through what stands: the ball of its body that meets it, how
	;far ahead of its feet its middle and how high, how big; how fast it
	;goes at most as it pushes through, and how often it breaks what it
	;meets, in seconds
	+crash_ahead (n2d 1.5) +crash_high (n2d 5) +crash_reach (n2d 3.5) +crash_speed (n2d 1.5) +crash_every (n2d 0.3)
	;a foot come down on rubble: how far to the side of the middle, and the
	;ball round it that crushes what it meets, how high and how big
	+foot_apart (n2d 2.5) +foot_high +double_1 +foot_crush (n2d 2.5)
	;the day: how many times slower it goes than lib/gpu/day.inc's, its 11
	;minutes, so the light and the shade move slowly as a fight goes on, the
	;day 50 minutes, all of it 1 hour 50; and the steps of its slider
	+day_slow +double_10
	+second (n2d 1000000) +thousand (n2d 1000)
	;how often the place is kept if it has changed, in us
	+keep_every 5000000
	;how long the farm is kept with nothing to do before it is let go of,
	;in us: less than its children's orphan time, child.lisp
	+farm_idle 10000000
	;the meshes by their numbers: the sky, the moon, then the city's from
	;+mesh_city,
	;+city_meshes a city, its tiles and its badlands last, and the far
	;buildings, the last city's let go of
	+mesh_sky 1 +mesh_moon 3 +mesh_city 100 +mesh_built (inc (* +tiles +tiles))
	+city_meshes (inc (* 2 +tiles +tiles))
	;the blocks round the walker's own whose buildings are drawn as objects,
	;each the top of its tree, so many either way, those whose objects are
	;made ahead, before the walker comes to them, and from how many either
	;way those made are let go
	+object_near 1 +object_ahead 2 +object_keep 3
	sky_files (list "lib/gpu/shaders/sky_reversed_vertex.shader" "lib/gpu/shaders/day_sky.shader")
	moon_files (list "lib/gpu/shaders/moon_reversed_vertex.shader" "lib/gpu/shaders/moon_lit.shader")
	;the moon, opposite the sun, lib/gpu/day.inc: how far, in front of the
	;sky and behind all the city, how big, how it leans and how fast it
	;turns, a second, its map, and the sky's brightness it is seen through
	+moon_far (n2d 4000) +moon_size (n2d 306) +moon_lean (n2d 0.12) +moon_turn (n2d 0.02) moon_map :nil
	+sky_bright (n2d 0.7)
	+ground_vertex (cat *app_root* "ground_vertex.shader") +ground_lit (cat *app_root* "ground_lit.shader")
	+building_vertex (cat *app_root* "building_vertex.shader")
	*built_files* (list +building_vertex (cat *app_root* "building_lit.shader"))
	;the light's three maps, lib/gpu/sun.inc, shade.shader: the wide one,
	;of all the buildings, round the walker, the near one, much finer, of
	;those near, ahead of it, and the close one, finer again, round it,
	;each so many pixels across, so many metres across and deep along the
	;light, the near and close ones' middles so far of their size ahead; how far out from a face each is looked up, of a pixel;
	;none with the light this low, or by the nodes
	sun_files (list (cat *app_root* "building_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	+sun_texels 4096 +sun_size (n2d 2000) +sun_deep (n2d 3000)
	+near_texels 4096 +near_size (n2d 400) +near_deep (n2d 1200) +near_ahead (n2d 0.3)
	+close_texels 4096 +close_size (n2d 120) +close_deep (n2d 600) +close_ahead (n2d 0.25)
	+sun_push +double_2 +sun_low (n2d 0.08)
	;how many of a map's pixels deep a face may be under its own, so it is
	;not in its own shade
	+bias_texels +double_4
	;the light's way the maps are drawn by, held till the light has turned
	;so far, some 0.0005 radians, that the shade of a thing 100 m tall
	;moves less than half a pixel of the near map: held still between, the
	;maps' pixels do not turn under the shade, so no face shimmers in view;
	;the shade moves on in small steps
	+sun_turned (- +double_1 (/ +double_1 (n2d 8000000)))
	;the street lamps, lamps.shader: on from so much night, all on so much
	;more on
	+lamps_from (n2d 0.15) +lamps_rise +double_3
	;the views the maps were drawn with, (wide near close), and the light's
	;way they were, held, +sun_turned; a picture for a map that is not drawn
	sun_drawn :nil sun_way :nil sun_blank :nil
	;the city: its name and seed, its plan, the numbers of its meshes, which
	;tiles have come, each tile's buildings' mesh, :nil till it has, and
	;whether the badlands have; a tile's buildings made again without what
	;is broken given a new number, never one before, as the render's
	;children keep a mesh by its number, (. render :mesh), from built_next
	name "first light" seed 0 plan :nil city_ids :nil had :nil built :nil bad_had :nil built_next 5000000
	;the blocks near: of each, :nil, or how many of its buildings' objects
	;are still to come and those come, each (n lo hi id), its place in its
	;block, its bounds and its number; and those all come, (bi0 bj0 bi1 bj1)
	nears :nil near_shown :nil
	;the shots at buildings waiting for their sub-objects from the farm,
	;each (job at quiet), and the buildings broken into them, (id b n)
	tree_shots (list) broken (list) tiles_out (Fmap 11)
	;the city's map for the glass, building_lit.shader's city_map, and the
	;phases of its ground's waves; the farm making its meshes, :nil when it
	;has been let go of, and when it last had work; when the small rubble
	;far off was last let go of
	city_pic :nil waves :nil jobs :nil jobs_at 0
	;the lamps' picture, lamps.shader's lamps_map, which stand lit, and its
	;generation, trees.inc
	lamp_pic :nil lamp_gen 0
	;the battle's marks on the ground, damage.inc
	damage :nil
	;the walker: where it is, the way its legs face and its body, and how far
	;up it looks, 0 north, a turn to the right more; how fast it walks, how
	;far through its steps; who walks and who aims, :auto the autopilot
	;both, :semi it walks and the pointer aims, :manual the arrow keys walk;
	;the junction the autopilot walks to and the one it came from, (i j)
	;each
	wx +double_0 wz +double_0 legs +double_0 body +double_0 pitch +double_0 speed +double_0 pace_at +double_0
	;the place as it was last kept, and when
	kept "" kept_at 0
	;the step sounds' handles; the step whose sound has played, and its foot
	;coming down: when, from where in the pace and when it began; when the
	;last came down
	step_sounds :nil step_said 0 fall_at :nil fall_from +double_0 fall_start +double_0 fell_at (const (n2d -1000))
	mode :auto modes '(:auto :semi :manual) auto_to :nil auto_from :nil
	;whether it walks, or is held where it is, its clock stopped too; the
	;keys held; the pointer over the picture; when it last broke what it
	;crashed into, when the next grain of the rubble crashing may begin,
	;(building-crash), and when it last met what stands
	walking :t held (list) stick :nil crash_at +double_0 crash_heard +double_0 crash_met (const (n2d -1000))
	;the day: where in it it started, where it is, when a hand last had its
	;slider, and what it is, (day-state)
	day_start +double_0 day_at +double_0 day_dragged 0
	sun_at (doubles +double_0 +double_1 +double_0) moon_way (doubles +double_0 +double_1 +double_0)
	sun (doubles +double_0 +double_1 +double_0) haze (doubles +double_1/2 +double_1/2 +double_1/2)
	above (doubles +double_1/2 +double_1/2 +double_1/2) daylight (doubles +double_1 +double_1 +double_1)
	night +double_0
	select :nil id :t render :nil frames 0 since (pii-time) began (pii-time) frame_last (pii-time)
	given 0 frame_took 0 due 0
	want +small size +small shown :nil zoom 0
	;the most sub-frames a frame has while things fall and frames run long,
	;(smooth-fit), when it last changed, how long a frame may take then, how
	;long till it changes again, less, and more, in us
	smooth_most +sub_frames_most smooth_at 0 +smooth_slow 22000 +smooth_wait 80000 +smooth_back 500000
	sub_frames 1 ladder :nil +rate_least 28 +rate_most 50
	;the CPU's rungs, the effects only, never the battle, each (dust shards
	;near tidy): the share of the dust's specks, the most shards a pane
	;bursts into, how near debris at rest out of view is let go of, a
	;share of the furthest, and how many at most a frame; rung 0 all of them, the last
	;the least, a slow machine's, to be tuned
	cpu_rungs (list (list +double_1 10 +double_1 4) (list (const (n2d 0.65)) 6 (const (n2d 0.75)) 4)
		(list (const (n2d 0.35)) 3 +double_1/2 8) (list +double_1/5 1 (const (n2d 0.35)) 8))
	music :nil music_on :t
	*config* :nil +config_version 101 +config_file (cat (get :home *env*) "armour.tre")
	;what is shot down, wreck.inc: its parts' shaders, as seen and in the
	;light's maps; the wreck of this city and the first number of its
	;meshes, a wreck's own; how far a shot reaches, the eye and way it was
	;last aimed, the shots' sounds and a fall's, and how many must fall to
	;be heard
	box_files (list (cat *app_root* "box_vertex.shader") (cat *app_root* "building_lit.shader"))
	box_sun_files (list (cat *app_root* "box_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	wreck :nil wreck_ids 20000000 +aim_far (n2d 600)
	;each block's masses and its buildings' numbers as a shot looks for
	;them, (block-masses), and how far a shot looks on at a time, under a
	;block's corner past its roads
	block_masses (Fmap 101) +aim_step (n2d 16)
	;the near buildings, each an object drawn as its leaves of the library,
	;leaves.inc: their shaders, as seen and in the light's maps; each
	;object's leaves, (keys counts insts) by its key, (object-key); each
	;shape's mesh, by its key, and the next number of a mesh of theirs;
	;each group of near blocks' draws, (shown draws lo hi) by its number,
	;(leaf-group), (leaf-block)
	leaf_files (list (cat *app_root* "leaf_vertex.shader") (cat *app_root* "building_lit.shader"))
	leaf_sun_files (list (cat *app_root* "leaf_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	object_leaves (Fmap 101) leaf_meshes (Fmap 101) leaf_next 10000000 block_leaves (Fmap 31) +leaf_group 0
	;the city's trees, trees.inc, each tile's (draws lo hi bufs dirty), its
	;shapes' instances each one mesh, bufs each (key insts mesh); each
	;tree's tile and instances, by its number, and a stump's height, its
	;trunk's size up from its foot sunk in the ground
	tree_tiles (list) tree_parts (Fmap 101) +stump_size (n2f (+ +tree_sink +stump_high))
	;the view a shot is aimed by, as the last frame had it: the eye, its
	;way, its right and up, and how wide and high the frame is at a
	;distance of 1
	aim_eye :nil aim_way :nil aim_right :nil aim_up :nil aim_wide +double_1
	;the bolts and missiles in flight, lib/gpu/bolts.inc, each (at vel born
	;turn to from launched took hit missile), where it is, how fast, when
	;it was launched, turn 1 or -1 the way it spins, its gun's, where it is
	;sent and from where, how fast then and how long it takes, (arc-to),
	;missile :t if one; a bolt's mesh, its sides, how fast, long and wide
	;one is, how many pixels at least, how fast it spins, radians a second,
	;its colour and light; which gun fires next and where the guns are,
	;right and down from the eye; a missile's the same, faster beyond how
	;far, and how fast it falls, so its arc is seen; and how far its blast
	;reaches, what it breaks half of, wreck.inc
	;the left button held fires on, a bolt so often at most, one clicked
	;quicker than a frame still one; when the last went
	;a missile's trail, specks so far apart behind it, so big and lasting so
	;long, the most a frame; and its fire as it goes off, specks flung out,
	;how many, how far out they begin, how fast, big and long lasting, the
	;colours, and its smoke, so big
	;the flashes lighting what is round, (at born life bright)
	;the dust a part blasted out of being leaves, lib/gpu/particles.inc,
	;specks, the one draw: its mesh, shaders, how long a speck lasts, how
	;many a metre of the part, at least, how fast they are thrown out at
	;most, how big, how little gravity pulls them and the least pixels one
	;is across
	dust :nil +mesh_dust 2 dust_files (list +particle_reversed_vertex (cat *app_root* "dust_lit.shader"))
	;the dust's colours, of concrete and plaster, and of a tree's leaves,
	;each its own specks
	leaf_dust :nil +dust_grey (doubles (n2d 0.78) (n2d 0.75) (n2d 0.7)) +dust_green (doubles (n2d 0.2) (n2d 0.32) (n2d 0.1))
	+dust_life (n2d 2.2) +dust_specks (n2d 14) +dust_least 6 +dust_most 24 +dust_throw (n2d 3.5) +dust_size (n2d 0.45)
	dust_specks +dust_specks dust_least +dust_least
	;how many times over the dust in the air may fill the view, and does; a
	;speck's share of it, so many of its size squared over how far off it
	;is, squared; from how far off a puff is of fewer, and the nearest any
	;is counted as
	+dust_full (n2d 12) dust_cover +double_0 +dust_fill (n2d 2.44) +dust_near (n2d 50) +dust_edge (n2d 12) +dust_wider (n2d 1.5) +dust_close +double_6
	;a whole's specks, the most and how many a metre
	+dust_whole 64 +dust_wholes (n2d 1.5)
	+dust_fall (doubles +double_0 (n2d -0.6) +double_0) +dust_pixels +double_2
	bolts (list) +mesh_bolt 4 +bolt_sides 4 +bolt_speed (n2d 400) +bolt_long +double_8 +bolt_wide (n2d 0.4) +bolt_pixels (n2d 2.5)
	+bolt_spin (n2d 25) +bolt_colour (doubles (n2d 0.3) (n2d 0.6) +double_1) +bolt_bright (n2d 2.5)
	gun 1 +gun_out (n2d 2.5) +gun_down +double_2 +left_button 1 +right_button 3
	firing :nil fired_at +double_-1 fire_asked :nil +fire_every (n2d 0.14)
	+mesh_missile 5 +missile_speed (n2d 110) +missile_far (n2d 200) +missile_fall (doubles +double_0 (n2d -40) +double_0) +missile_long +double_4 +missile_wide +double_1 +missile_spin +double_9
	+missile_colour (doubles +double_1 (n2d 0.55) (n2d 0.15)) +missile_bright +double_5 +missile_reach (n2d 18)
	trail :nil flare :nil +trail_life (n2d 0.35) +trail_apart (n2d 0.45) +trail_size (n2d 0.6) +trail_specks 24 +trail_hide +double_1
	+trail_colour (doubles (n2d 0.55) (n2d 0.75) +double_1)
	+flare_life (n2d 0.7) +flare_specks 90 +flare_out +double_4 +flare_fast (n2d 22) +flare_size (n2d 2.2) +flare_hide (n2d 0.8) +smoke_big (n2d 16)
	flashes (list) +flash_life (n2d 0.15) +flash_bright +double_4 +burst_life (n2d 0.8) +burst_bright (n2d 40)
	;the fires left burning, lib/gpu/fires.inc, at most 48: how many a
	;missile lights on the rubble it throws, and how many sparks it throws
	;out, how fast and how fast up at most, each a fire where it lands, and
	;one bolt in how many one,
	;each its size from and to and how long it burns from and to; how
	;bright a fire is a metre of its size, how far off its light is none,
	;and how near what is under one falling it burns on that; and how near
	;the walker's foot or its crashing puts one out
	+mesh_fire 6 fires (Fires 6 48) +fires_missile 2 +sparks_missile 3 +spark_fast (n2d 16) +spark_up (n2d 12) +fires_bolt 6 +fire_big (n2d 1.4) +fire_bigger (n2d 3)
	+fire_small (n2d 0.9) +fire_smaller (n2d 1.8) +fire_long (n2d 25) +fire_longer (n2d 60) +fire_bright (n2d 0.9) +fire_far (n2d 160) +fire_on +double_2 +fire_stamped +double_6
	;the smoke off them, puffs a second each, how long one lasts, the wind
	;that takes it, and its colour
	smoke :nil +smoke_rate (n2d 2.5) +smoke_life (n2d 6) +smoke_wind (doubles (n2d 0.35) (n2d -0.08) (n2d 0.2)) +smoke_grey (doubles (n2d 0.17) (n2d 0.16) (n2d 0.15))
	embers :nil +ember_life (n2d 0.7) +ember_colour (doubles +double_1 (n2d 0.5) (n2d 0.14))
	+beam_files ''("media/sounds/weapons/laser.wav")
	+shot_files ''("media/sounds/weapons/tank_large_1.wav" "media/sounds/weapons/tank_large_2.wav"
		"media/sounds/weapons/tank_large_3.wav" "media/sounds/weapons/tank_large_4.wav")
	beam_sounds :nil shot_sounds :nil launch_sound :nil boom_sound :nil
	+launch_file "media/sounds/engines/launch.wav" +boom_file "media/sounds/explosions/boom.wav"
	;the buildings crashing, grains of the collapse, lib/audio/grains.inc,
	;(building-crash), a section of it from a place at random, running
	;round from its end to its start, cut to loop, one played through and
	;the next begun as it dies away so long as what falls crashes onto
	;what it meets: its file, rate and peak; a grain +crash_short long, and
	;as much more as +crash_long and up to +crash_longer more of the share
	;of +crash_many that crashed, so the sound dies as what falls lands,
	;risen over +crash_rise and dying away over +crash_die, or half the
	;grain if shorter, as loud as
	;+crash_loud less up to +crash_softer; the thud of the walker first meeting a building whole, not yet
	;broken, once it has met nothing for +thud_after seconds, as loud as
	;+thud_loud, all of it; and the crunch of the rubble a foot comes down on, one of
	;+crush_files at random, as loud as +crush_loud and +crush_more for each
	;thing crushed, to +crush_most, from the foot's side, +step_pan
	rubble :nil +rubble_file "media/sounds/impacts/collapse.wav" +rubble_rate 22050 +rubble_peak (n2d 20000)
	+crash_short (n2d 0.25) +crash_long (n2d 0.75) +crash_longer +double_1/2 +crash_rise (n2d 0.015) +crash_die (n2d 0.35)
	+thud_file "media/sounds/impacts/thud.wav" thud_sound :nil +thud_after (n2d 0.6) +thud_loud +double_1
	+crash_loud +double_1 +crash_softer (n2d 0.2) +crash_many (n2d 30) +crash_louder (n2d 2.5) +crash_loudest (n2d 1.6)
	;a blast's rubble heard, a grain of what it broke, as long as
	;+broke_long and +broke_longer for each thing, to +broke_most, as loud
	;as +broke_loud and +broke_louder each, to a whole, dying away over
	;+blast_die of it, from the blast's side; it and what crashes the
	;quieter the further off, half as loud at +blast_heard
	+broke_long (n2d 0.5) +broke_longer (n2d 0.12) +broke_most (n2d 2.5) +broke_loud (n2d 0.35) +broke_louder (n2d 0.05)
	+blast_die +double_1/2 +blast_heard (n2d 60)
	;the same of a bolt's hit and a missile's, which carries, and how far
	;to a side, of 255, either is panned at most
	+bolt_heard (n2d 120) +missile_heard (n2d 250) +hit_pan (n2d 200)
	;how high above the ground a blast marks it, damage.inc, the nearer the
	;more, and how high a part blasted to dust leaves its grit
	+scorch_high (n2d 8) +grit_high +double_2
	+crush_files ''("media/sounds/impacts/crunch_1.wav" "media/sounds/impacts/crunch_2.wav"
		"media/sounds/impacts/crunch_3.wav" "media/sounds/impacts/crunch_4.wav" "media/sounds/impacts/crunch_5.wav"
		"media/sounds/impacts/crunch_6.wav" "media/sounds/impacts/crunch_7.wav")
	crush_sounds :nil +crush_loud (n2d 0.35) +crush_more (n2d 0.05) +crush_most (n2d 0.75))

(defun make-canvas (size)
	; (make-canvas size) -> canvas
	;only ever shown, every frame of it the render's, so it has no pixmap,
	;+canvas_flag_free; opaque, black till the first
	(bind '(w h) size)
	(.-> (Canvas w h 1 +canvas_flag_free)
		(:set_flags +view_flag_opaque +view_flag_opaque)))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Armour" (+sym_close +sym_max +sym_min) +event_close)
	;the city by its name, any name; the walk, held and let go; who walks and
	;aims; the music, the song last, cut off where the row ends; the bars of
	;tools each the other toolbar colour from the last
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-textfield *name* (:paper +argb_white :font :font_body :hint_text "any name..." :clear_text "" :min_width 110)) :connect +event_name)
		(ui-tool-bar *walk* (:paper :paper_toolbar2)
			(ui-buttons (+sym_run_hold) +event_walk))
		(. (ui-radio-bar *mode* (+sym_full_auto +sym_semi_auto +sym_manual)) :connect +event_mode)
		(ui-grid *music* (:grid_height 1 :paper :paper_toolbar2 :font :font_symbol)
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_prev))
		(ui-label *status* (:text "..." :font :font_body)))
	;the time of day, which goes on, and is dragged to another
	(. (ui-slider *day* (:value 0 :maximum 1000 :portion 1 :min_height 12)) :connect +event_day)
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first +small) :min_height (second +small))
		(ui-element *canvas* (make-canvas +small))))

(ui-tool-tips *mode* '("autopilot" "it walks, you aim" "manual"))
(ui-tool-tips *music* '("prev" "play" "next"))

(defun argb (rgb)
	; (argb rgb) -> num
	;a colour of three, 0 to 1, as the render clears to
	(+ 0xff000000 (reduce (lambda (c v) (+ (* c 256) (max 0 (min 255 (n2i (* v (const (n2d 255)))))))) rgb 0)))

(defun angle-near (a)
	; (angle-near a) -> double
	;an angle brought to between -pi and pi
	(- a (* +double_2pi (floor (/ (+ a +double_pi) +double_2pi)))))

(defun line-at (i)
	; (line-at i) -> double
	;where road line i is, across x or z
	(- (* (n2d i) +block) +city_half))

(defun tile-near (k)
	; (tile-near k) -> double
	;how far tile k's middle is from the walker
	(bind '(lo hi) (city-tile-box k))
	(defq dx (- (* (+ (first lo) (first hi)) +double_1/2) wx) dz (- (* (+ (third lo) (third hi)) +double_1/2) wz))
	(sqrt (+ (* dx dx) (* dz dz))))

(defun block-near (b)
	; (block-near b) -> double
	;how far block b's middle is from the walker
	(defq dx (- (+ (line-at (% b +blocks)) (const (* +block +double_1/2))) wx)
		dz (- (+ (line-at (/ b +blocks)) (const (* +block +double_1/2))) wz))
	(sqrt (+ (* dx dx) (* dz dz))))

(defun near-want (n)
	; (near-want n) -> (bi0 bj0 bi1 bj1)
	;the blocks round the walker's own, n either way
	(defq bi (max 0 (min (dec +blocks) (n2i (floor (/ (+ wx +city_half) +block)))))
		bj (max 0 (min (dec +blocks) (n2i (floor (/ (+ wz +city_half) +block))))))
	(list (max 0 (- bi n)) (max 0 (- bj n)) (min (dec +blocks) (+ bi n)) (min (dec +blocks) (+ bj n))))

(defun jobs-open ()
	;the farm, made if there is none: a herd of children on the nodes of
	;this machine, as there is work, let go of when there has been none for
	;+farm_idle, (jobs-idle), the next work making a new one
	(unless jobs
		(setq jobs (Jobs (cat *app_root* "child.lisp") (elem-get select +select_task)
			(elem-get select +select_reply) '(8 2) :t)))
	(setq jobs_at (pii-time)))

(defun jobs-idle ()
	;the farm let go of if it has had nothing to do for +farm_idle: every
	;child told to go, each of them with an orphan time longer than that,
	;child.lisp, so none goes of its own accord while the farm is open
	(and jobs (= (. jobs :out) 0) (> (- (pii-time) jobs_at) +farm_idle)
		(setq jobs (jobs-end jobs select +select_task +select_reply))))

(defun jobs-order ()
	;what is not yet made, the nearest first: before all the sub-objects
	;a shot waits for, then a far tile without what shots broke, the
	;badlands after the nearest few
	(if jobs (. jobs :order (# (cond
		((>= (defq k (getf %0 +city_job_num)) +object_job) (block-near (/ (- k +object_job) +tree_block)))
		((>= k +tree_job) +double_-1)
		((> (length %0) +city_job_size) +double_0)
		((= k +bad_job) (const (n2d 600)))
		((>= k +build_job) (+ (tile-near (- k +build_job)) +double_1))
		((tile-near k)))))))

(defun object-key (b n)
	; (object-key b n) -> num
	;the key of building n of block b as one object
	(+ (* b +tree_block) n))

(defun object-forget (b n)
	;building n of block b as one object let go of, its leaves
	(. object_leaves :erase (object-key b n)))

(defun leaf-mesh (key)
	; (leaf-mesh key) -> num
	;the number of the mesh of a shape of the library, made the first time
	(unless (defq id (. leaf_meshes :find key))
		(. render :mesh (setq id leaf_next) (nums-convert (leaf-shape key) (floats)) (first leaf_files))
		(. leaf_meshes :insert key id)
		(setq leaf_next (inc leaf_next)))
	id)

(defun leaf-group (b)
	; (leaf-group b) -> num
	;the group a block's leaves are drawn in, +leaf_group blocks a side,
	;all one group if 0
	(if (= +leaf_group 0) 0
		(+ (/ (% b +blocks) +leaf_group) (* (/ (/ b +blocks) +leaf_group) +blocks))))

(defun leaf-shown (members)
	; (leaf-shown members) -> str
	;which buildings of which blocks a group's draws are of
	(str (map (lambda ((b objects)) (list b (map (const first) objects))) members)))

(defun leaf-block (members)
	; (leaf-block members) -> (shown draws lo hi)
	;the draws of the leaves of some blocks' buildings as objects, each
	;member (b objects), each object (n lo hi id), a shape's instances all
	;one mesh, and the box of them all
	(defq groups (Fmap 101) keys (list) lo :nil hi :nil)
	(each (lambda ((b objects))
			(each (lambda ((n olo ohi &))
					(setq lo (if lo (nums-min lo olo) olo) hi (if hi (nums-max hi ohi) ohi))
					(when (defq got (. object_leaves :find (object-key b n)))
						(bind '(ks counts insts) got)
						(defq at 0)
						(each (lambda (key count)
								(defq n (* count +leaf_inst))
								(unless (defq g (. groups :find key)) (push keys key) (. groups :insert key (setq g (list))))
								(push g (slice insts at (+ at n)))
								(setq at (+ at n)))
							ks counts)))
				objects))
		members)
	(list (leaf-shown members)
		(map (lambda (key)
				(defq id leaf_next)
				(setq leaf_next (inc leaf_next))
				(. render :mesh id (apply (const cat) (. groups :find key)) (first leaf_files))
				(list (leaf-mesh key) id))
			keys)
		lo hi))

(defun leaf-forget (g)
	;a group's draws of leaves let go of
	(when (defq got (. block_leaves :find g))
		(each (# (. render :unmesh (second %0))) (second got))
		(. block_leaves :erase g)))

(defun leaf-update ()
	;the draws of the leaves of each group of the blocks shown near, made
	;again only as the buildings shown of it change, those of groups no
	;longer shown let go of
	(defq groups (Fmap 31) shown (list) gone (list))
	(when near_shown
		(bind '(bi0 bj0 bi1 bj1) near_shown)
		(each (lambda (got)
				(defq b (!))
				(when (and got (<= bi0 (% b +blocks) bi1) (<= bj0 (/ b +blocks) bj1))
					(defq g (leaf-group b))
					(unless (defq members (. groups :find g)) (push shown g) (. groups :insert g (setq members (list))))
					(push members (list b (second got)))))
			nears))
	(each (lambda (g)
			(defq members (. groups :find g) kept (. block_leaves :find g))
			(unless (and kept (eql (first kept) (leaf-shown members)))
				(leaf-forget g)
				(. block_leaves :insert g (leaf-block members))))
		shown)
	(. block_leaves :each (lambda (g &) (unless (find g shown) (push gone g))))
	(each (const leaf-forget) gone))

(defun tree-meshes (tile)
	; (tree-meshes tile)
	;a tile's trees' instances made into meshes again, their last let go
	;of, and its draws of them
	(bind '(& & & bufs &ignore) tile)
	(elem-set tile 0 (map (lambda (buf)
			(bind '(key insts old) buf)
			(if old (. render :unmesh old))
			(defq id leaf_next)
			(setq leaf_next (inc leaf_next))
			(. render :mesh id insts (first leaf_files))
			(elem-set buf 2 id)
			(list (leaf-mesh key) id))
		bufs))
	(elem-set tile 4 :nil))

(defun trees-set ()
	;the city's trees, the last's let go of, each tile's shapes' instances
	;one mesh each, each tree planted in the wreck, standing till felled
	(each (lambda ((& & & bufs &ignore)) (each (# (. render :unmesh (third %0))) bufs)) tree_tiles)
	(setq tree_tiles (list) tree_parts (Fmap 101) lamp_gen 0)
	;the lamps' picture, lamps.shader's lamps_map, each lamp's texel white
	;while it stands
	(defq n 0 c (Canvas +lamp_texels +lamp_texels 1))
	(.-> c (:set_color 0xff000000) (:fbox 0 0 +lamp_texels +lamp_texels))
	(setq lamp_pic (shader-strip-picture c))
	(. lamp_pic :set_color 0xffffffff)
	(times (* +tiles +tiles)
		(when (defq got (city-trees plan (!)))
			(bind '(groups lo hi trees) got)
			(defq tile (list :nil lo hi (map (lambda ((key insts)) (list key insts :nil)) groups) :nil))
			(tree-meshes tile)
			(push tree_tiles tile)
			(each (lambda ((parts slot))
					(. tree_parts :insert n (list tile parts slot))
					(. wreck :plant plan n parts)
					(when slot
						(bind '(i j) (lamp-texel slot))
						(. lamp_pic :plot i j))
					(++ n))
				trees))))

(defun trees-felled ()
	;the trees felled since last, (. wreck :felled): each its stump left,
	;the rest of it gone from its tile's instances, each tile changed made
	;into meshes again; a lamp's light out, its texel black, the lamps'
	;picture given the GPU again, a generation on
	(defq dark :nil)
	(each (lambda (id)
			(bind '(tile parts slot) (. tree_parts :find id))
			(when slot
				(bind '(i j) (lamp-texel slot))
				(.-> lamp_pic (:set_color 0xff000000) (:plot i j))
				(setq dark :t))
			(. tree_parts :erase id)
			(each (lambda ((key at &))
					(defq insts (second (some (# (if (eql (first %0) key) %0)) (elem-get tile 3))) i (+ (* at +leaf_inst) +inst_size))
					(cond
						((= (!) 0) (elem-set insts (inc i) +stump_size))
						(:t (elem-set insts i +float_0) (elem-set insts (inc i) +float_0) (elem-set insts (+ i 2) +float_0))))
				parts)
			(elem-set tile 4 :t))
		(. wreck :felled))
	(each (lambda (tile) (if (elem-get tile 4) (tree-meshes tile))) tree_tiles)
	(when dark (def lamp_pic :picture_gen (setq lamp_gen (inc lamp_gen)))))

(defun tree-draws (vals pvals pics files &optional sides eye lens)
	; (tree-draws vals pvals pics files [sides eye lens]) -> draws
	;the trees' draws, with those shaders, those in view if sides, in a
	;sun's map's if lens, (sun-box?)
	(defq out (list))
	(each (lambda ((draws lo hi &ignore))
			(and (or (not sides) (view-box? sides eye lo hi)) (or (not lens) (sun-box? lens lo hi))
				(each (# (push out (list %0 vals pvals pics files))) draws)))
		tree_tiles)
	out)

(defun leaf-draws (vals pvals pics files &optional sides eye lens)
	; (leaf-draws vals pvals pics files [sides eye lens]) -> draws
	;the near blocks' draws of leaves, with those shaders, those in view
	;if sides, in a sun's map's if lens, (sun-box?)
	(defq out (list))
	(. block_leaves :each (lambda (& (& draws lo hi))
		(and lo (or (not sides) (view-box? sides eye lo hi)) (or (not lens) (sun-box? lens lo hi))
			(each (# (push out (list %0 vals pvals pics files))) draws))))
	out)

(defun broken? (b n)
	; (broken? b n) -> :t | :nil
	(some (# (and (= (second %0) b) (= (third %0) n) :t)) broken))

(defun near-update ()
	;the buildings of the blocks round, +object_ahead either way, each asked
	;for as one object if not yet, so each is made before the walker comes
	;to it, those broken not; once those +object_near either way all have
	;come, they are those drawn; those of blocks far off let go
	(bind '(bi0 bj0 bi1 bj1) (defq want (near-want +object_near)))
	(bind '(ai0 aj0 ai1 aj1) (near-want +object_ahead))
	(defq asks (list) all :t)
	(each! (lambda (got)
			(defq b (!) bi (% b +blocks) bj (/ b +blocks))
			(and (<= ai0 bi ai1) (<= aj0 bj aj1)
				(cond
					((and got (= (first got) 0)))
					(:t (and (<= bi0 bi bi1) (<= bj0 bj bj1) (setq all :nil))
						(unless got
							(defq left 0)
							(each (lambda (&)
									(unless (broken? b (!))
										(setq left (inc left))
										(push asks (setf-> (str-alloc +city_job_size) (+city_job_seed seed)
											(+city_job_num (+ +object_job (* b +tree_block) (!)))))))
								(parts-ids plan b))
							(elem-set nears b (list left (list)))))))
			(when (and got (or (< bi (- bi0 +object_keep)) (> bi (+ bi1 +object_keep)) (< bj (- bj0 +object_keep)) (> bj (+ bj1 +object_keep))))
				(each (lambda ((n & & id)) (object-forget b n) (. wreck :unwhole id)) (second got))
				(elem-set nears b :nil)))
		(list nears))
	(when (nempty? asks) (jobs-open) (. jobs :add asks) (jobs-order))
	(if all (setq near_shown want)))

(defun leaf-sheets (sheets)
	;the whole shapes of a building's own, a sheet's, as the library has
	;them, those not yet had
	(each (lambda ((key v)) (unless (. *leaf_shapes* :find key) (. *leaf_shapes* :insert key (nums-convert v (doubles))))) sheets))

(defun leaf-tree (data)
	; (leaf-tree data) -> (keys names sheets masses)
	;a building's tree as it came from the farm, (parts-tree), its sheets
	;the library's
	(defq tree (tree-load (string-stream data)))
	(leaf-sheets (third tree))
	tree)

(defun object-come (k data)
	;a building as one object come from the farm: drawn if its block is
	;still near and it is not broken
	(defq t (- k +object_job) b (/ t +tree_block) n (% t +tree_block) got (elem-get nears b))
	(when got
		(elem-set got 0 (dec (first got)))
		(unless (broken? b n)
			(defq id (elem-get (parts-ids plan b) n) lo :nil hi :nil)
			(each (lambda ((x0 z0 x1 z1 & y1 &ignore))
					(setq lo (if lo (doubles (min (first lo) x0) (neg +wave_high) (min (third lo) z0)) (doubles x0 (neg +wave_high) z0))
						hi (if hi (doubles (max (first hi) x1) (max (second hi) y1) (max (third hi) z1)) (doubles x1 y1 z1))))
				(filter (# (= (elem-get %0 7) id)) (city-masses plan (% b +blocks) (/ b +blocks))))
			(bind '(keys counts insts sheets) (tree-load (string-stream data)))
			(leaf-sheets sheets)
			(. object_leaves :insert (object-key b n) (list keys counts insts))
			(. wreck :whole id b n (filter (# (= (elem-get %0 7) id)) (city-masses plan (% b +blocks) (/ b +blocks))))
			(push (second got) (list n lo hi id)))
		(if (= (first got) 0) (near-update))))

(defun tile-ask (t)
	; (tile-ask t) -> str
	;the job of tile t's buildings as seen far off, but those broken
	(defq gone (map (const first) (filter (lambda ((& b &))
			(and (= (/ (% b +blocks) +tile_blocks) (% t +tiles)) (= (/ (/ b +blocks) +tile_blocks) (/ t +tiles))))
		broken)))
	(cat (setf-> (str-alloc +city_job_size) (+city_job_seed seed) (+city_job_num (+ +build_job t)))
		(if (nempty? gone) (doubles-str (apply (const doubles) gone)) "")))

(defun auto-next ()
	;the junction the autopilot walks to next from the one it is at, any
	;way but back unless there is no other, never onto the city's edge
	(bind '(i j) auto_to)
	(defq ways (filter (lambda ((di dj))
			(defq ni (+ i di) nj (+ j dj))
			(and (< 0 ni +blocks) (< 0 nj +blocks)
				(nand auto_from (= ni (first auto_from)) (= nj (second auto_from)))))
		'((1 0) (-1 0) (0 1) (0 -1))))
	(if (empty? ways) (setq ways (list (list (- (first auto_from) i) (- (second auto_from) j)))))
	(bind '(di dj) (elem-get ways (random (length ways))))
	(setq auto_from auto_to auto_to (list (+ i di) (+ j dj))))

(defun start-junction ()
	; (start-junction) -> (i j)
	;the junction the walker starts at, near the middle of the seed's
	(bind '(a b) (rnd-picks (+ seed 1) 2))
	(list (+ (/ +blocks 4) (n2i (* a (const (n2d (/ +blocks 2)))))) (+ (/ +blocks 4) (n2i (* b (const (n2d (/ +blocks 2))))))))

(defun place-start ()
	;the walker at a junction near the middle of the seed's, still, facing
	;the way it walks first
	(bind '(i j) (start-junction))
	(setq wx (line-at i) wz (line-at j) speed +double_0 pace_at +double_0 fall_at :nil step_said 0 pitch +double_0
		auto_from :nil auto_to (list i j))
	(auto-next)
	(setq legs (atan2 (- (line-at (first auto_to)) wx) (- wz (line-at (second auto_to)))) body legs))

(defun city-map ()
	; (city-map) -> canvas
	;the plan as a picture for the glass to see the streets by: its first
	;row the lanes of each line across x, its second those across z, then a
	;row of blocks a row, each its ground's kind, each in 16 steps of grey
	(bind '(lanes_x lanes_z & grounds &ignore) plan)
	(defq c (Canvas (inc +blocks) (+ +blocks 2) 1)
		put (lambda (x y v) (. c :set_color (+ 0xff000000 (* (* v 16) 0x10101))) (. c :plot x y)))
	(each (lambda (v) (put (!) 0 v)) lanes_x)
	(each (lambda (v) (put (!) 1 v)) lanes_z)
	(each (lambda (g) (put (% (!) +blocks) (+ 2 (/ (!) +blocks)) (n2i g))) grounds)
	(. (shader-strip-picture c) :swap +swap_write))

(defun effects-set ()
	; (effects-set)
	;the effects as the CPU's rung says, cpu_rungs: the dust's specks, and
	;the wreck's shards and debris let go of, once there are a ladder and a
	;wreck
	(when ladder
		(bind '(share shards near most) (elem-get cpu_rungs (. (. ladder :cpu) :rung)))
		(setq dust_specks (* +dust_specks share) dust_least (max 1 (n2i (* (const (n2d +dust_least)) share))))
		(if wreck (. wreck :effects shards near most))))

(defun city-set (new_name)
	;the city of a name: its seed and plan, the tiles it has none of yet,
	;numbers of their own, the last's let go of, and a farm to make them,
	;the nearest first
	(when city_ids
		(each (lambda (got) (if got (. render :unmesh (+ city_ids (!))))) had)
		(each (lambda (got) (if got (. render :unmesh got))) built)
		(defq gone (list))
		(. block_leaves :each (lambda (b &) (push gone b)))
		(each (const leaf-forget) gone)
		(setq object_leaves (Fmap 101))
		(if bad_had (. render :unmesh (+ city_ids (* +tiles +tiles)))))
	(setq city_ids (if city_ids (+ city_ids +city_meshes) +mesh_city))
	(setq wreck (Wreck render box_files wreck_ids (first leaf_files) (const leaf-mesh)) wreck_ids (+ wreck_ids +wreck_meshes))
	;its rubble kept in view as far as the buildings round are drawn in
	;full, the middle of the blocks +object_near either way, a block and
	;a half
	(. wreck :sweep (const (* (+ (n2d +object_near) +double_1/2) +block)))
	(setq damage (Damage))
	(. fires :clear)
	(effects-set)
	(setq name new_name seed (rnd-name-seed name) plan (city-plan seed) block_masses (Fmap 101)
		city_pic (city-map) waves (apply (const doubles) (elem-get plan 4)))
	(trees-set)
	(setq
		had (map! (const (lambda () :nil)) '() 0 (* +tiles +tiles)) built (cat had) bad_had :nil
		nears (map! (const (lambda () :nil)) '() 0 (* +blocks +blocks)) near_shown :nil
		tree_shots (list) broken (list) tiles_out (Fmap 11))
	(. *name* :set_text name)
	;the farm's answers to a new mailbox, (:reply_to), its queue emptied,
	;so nothing it was making for the last city comes in; this one's sent
	;to the farm that is open, or a new one
	(when jobs
		(elem-set select +select_reply (mail-mbox))
		(. jobs :reply_to (elem-get select +select_reply)))
	(jobs-open)
	(. jobs :add (map! (lambda ()
			(setf-> (str-alloc +city_job_size) (+city_job_seed seed) (+city_job_num (!))))
		'() 0 (* +tiles +tiles)))
	(. jobs :add (map! (lambda () (tile-ask (!))) '() 0 (* +tiles +tiles)))
	(. jobs :add (list (setf-> (str-alloc +city_job_size) (+city_job_seed seed) (+city_job_num +bad_job))))
	(jobs-order))

(defun walk-steps (dt seconds want)
	; (walk-steps dt seconds want)
	;the pace on: once a step's sound has begun, its foot comes down as the
	;sound has it, +step_lead on, the rest of the step paced to it whatever
	;the speed; and the sound begun as the next foot is that far off
	(cond
		(fall_at
			(defq k (min +double_1 (/ (- seconds fall_start) (- fall_at fall_start))))
			(setq pace_at (+ fall_from (* k (- (n2d step_said) fall_from))))
			(when (>= k +double_1)
				(setq pace_at (n2d step_said) fall_at :nil fell_at seconds)
				;stood still once the foot is down, if no more is wanted
				(if (= want +double_0) (setq speed +double_0))))
		((> (abs speed) +double_0)
			(setq pace_at (+ pace_at (/ (* (abs speed) dt) +stride)))
			(defq next (inc (n2i (floor pace_at))))
			(when (<= (/ (* (- (n2d next) pace_at) +stride) (abs speed)) +step_lead)
				(setq step_said next fall_from pace_at fall_start seconds fall_at (+ seconds +step_lead))
				(if step_sounds (audio-play-rpc (elem-get step_sounds (logand (inc next) 1)) (if (odd? next) (neg +step_pan) +step_pan) +step_loud))))))

(defun walk (dt seconds)
	; (walk dt seconds)
	;the walker on: its legs, by the arrow keys or the autopilot, its body
	;to where the pointer is, or the autopilot's look about, and its steps
	(defq want +double_0 turn +double_0)
	(cond
		((eql mode :manual)
			;the arrows, or W A S D
			(if (or (find +sc_up held) (find +sc_w held)) (setq want +walk_most))
			(if (or (find +sc_down held) (find +sc_s held)) (setq want (neg +walk_back)))
			(if (or (find +sc_left held) (find +sc_a held)) (setq turn (neg +leg_turn)))
			(if (or (find +sc_right held) (find +sc_d held)) (setq turn +leg_turn))
			;walking with no turn held, the legs step round to line up with the
			;body, so the way gone to, or backed away from, is the middle of
			;the view, slower the nearer they are
			(when (and (/= want +double_0) (= turn +double_0))
				(defq off (angle-near (- body legs)))
				(setq turn (* (if (< off +double_0) (neg +leg_turn) +leg_turn) (min +double_1 (* (abs off) +double_4))))))
		(:t ;the autopilot: to the junction it walks to, turning first, slow
			;while the way is far off its legs
			(defq tx (line-at (first auto_to)) tz (line-at (second auto_to)) dx (- tx wx) dz (- tz wz))
			(when (< (+ (* dx dx) (* dz dz)) (const (* +auto_there +auto_there)))
				(auto-next)
				(setq tx (line-at (first auto_to)) tz (line-at (second auto_to)) dx (- tx wx) dz (- tz wz)))
			(defq off (angle-near (- (atan2 dx (neg dz)) legs)))
			(setq turn (* (if (< off +double_0) (neg +leg_turn) +leg_turn) (min +double_1 (* (abs off) +double_4)))
				want (* +walk_most (max +double_0 (cos (min (abs off) +double_hpi)))))))
	(setq legs (angle-near (+ legs (* turn dt)))
		speed (if (> want speed) (min want (+ speed (* +walk_up dt))) (max want (- speed (* +walk_down dt)))))
	;a step under way is always finished, its foot set down
	(and (or fall_at (> pace_at (floor pace_at))) (< (abs speed) +step_least)
		(setq speed (if (< want +double_0) (neg +step_least) +step_least)))
	(defq edge (- +city_half +edge_keep))
	(setq wx (max (neg edge) (min edge (+ wx (* (sin legs) speed dt))))
		wz (max (neg edge) (min edge (- wz (* (cos legs) speed dt)))))
	(walk-steps dt seconds want)
	;the body: to the pointer, so long as it is over the picture, faster the
	;further it is off, still while it is near the middle, within
	;+stick_dead of it either way, else the autopilot's look about, either
	;side of the legs' way
	(defq to_yaw +double_0 to_pitch +double_0)
	(cond
		((eql mode :auto)
			(setq to_yaw (angle-near (- (+ legs (* (const (n2d 0.6)) (sin (* seconds (const (n2d 0.21)))))) body))
				to_pitch (- (* (const (n2d -0.06)) (+ +double_1 (sin (* seconds (const (n2d 0.13)))))) pitch)))
		(stick
			(defq spread_x (view-spread +spread_y (first size) (second size))
				out (# (defq a (abs %0)) (if (> a +stick_dead) (* (if (< %0 +double_0) +double_-1 +double_1) (/ (- a +stick_dead) (const (- +double_1 +stick_dead)))) +double_0)))
			(setq to_yaw (atan2 (* (out (first stick)) spread_x) +double_1) to_pitch (atan2 (* (out (second stick)) +spread_y) +double_1))))
	(defq most (* +body_turn dt))
	(setq body (angle-near (+ body (max (neg most) (min most (* to_yaw +body_follow dt)))))
		pitch (max +look_down (min +look_up (+ pitch (max (neg most) (min most (* to_pitch +body_follow dt)))))))
	;turned too far from the legs, the body held and the legs stepping round
	;to follow
	(defq twist (angle-near (- body legs)))
	(when (> (abs twist) +twist_most)
		(defq over (if (> twist +double_0) (- twist +twist_most) (+ twist +twist_most)))
		(setq body (angle-near (- body over)))
		(unless (eql mode :manual) (setq legs (angle-near (+ legs (* over +double_1/2)))))
		(if (eql mode :manual) (setq legs (angle-near (+ legs (* (if (> twist +double_0) +leg_turn (neg +leg_turn)) dt)))))))

(defun day-now (seconds)
	; (day-now seconds)
	;the day as it is, so many seconds on from where it started, slowed; the
	;slider where it is, unless a hand has had it in the last second
	(defq at (+ (/ seconds +day_slow) day_start) at (- at (* +day_total (floor (/ at +day_total)))))
	(setq day_at at)
	(and (> (- (pii-time) day_dragged) 1000000)
		(/= (get :value *day*) (defq v (n2i (/ (* at +day_steps) +day_total))))
		(def (. *day* :dirty) :value v))
	(bind '(s m l h a d & n) (day-state at))
	(setq sun_at s moon_way m sun l haze h above a daylight d night n))

(defun near-hole ()
	; (near-hole) -> doubles
	;where the buildings are drawn as objects, (x0 z0 x1 z1), and the far
	;buildings not; none, a hole the wrong way round, if none are
	(cond
		(near_shown
			(bind '(bi0 bj0 bi1 bj1) near_shown)
			(doubles (line-at bi0) (line-at bj0) (line-at (inc bi1)) (line-at (inc bj1))))
		((const (doubles +double_1 +double_1 +double_0 +double_0)))))

(defun sun-on-gpu? ()
	; (sun-on-gpu?) -> :nil | :t
	;are the frames drawn by the GPU, so the light's maps can be passes of one
	(and (eql (. render :mode) :gpu) (eql (get :kind render) :gpu)
		(not (get :parked render)) (not (get :no_gpu render)) :t))

(defun sun-casts (lens hole near)
	; (sun-casts lens hole near) -> draws
	;the buildings made into a map of the light of this view: those far
	;off, let go in the hole, and if near the objects there, and what is
	;broken; only those in the map, (sun-box?)
	(defq vals (list (list 'sun_lens lens) (list 'hole hole))
		out (. wreck :draws (list (list 'sun_lens lens)) '() '() leaf_sun_files box_sun_files (# (sun-box? lens %0 %1))))
	(each (lambda (got)
			(when got
				(bind '(lo hi) (city-buildings-box (!)))
				(if (sun-box? lens lo hi) (push out (list got vals '() '() sun_files)))))
		built)
	(if near (setq out (cat out (leaf-draws (list (list 'sun_lens lens)) '() '() leaf_sun_files :nil :nil lens))))
	(cat out (tree-draws (list (list 'sun_lens lens)) '() '() leaf_sun_files :nil :nil lens)))

(defun sun-passes (eye forward hole)
	; (sun-passes eye forward hole) -> passes
	;the light's three maps as passes before the frame, every frame, by the
	;light's way held, +sun_turned: the wide one of the far boxes alone,
	;the near objects' own shapes, cheap, the near and close ones of them where
	;they are and the far boxes round them. None if the light is low or the
	;frames are not the GPU's, sun_drawn :nil
	(cond
		((nand (sun-on-gpu?) (> (second sun) +sun_low))
			(setq sun_drawn :nil) '())
		(:t (if (or (not sun_way) (< (nums-dot sun sun_way) +sun_turned)) (setq sun_way (cat sun)))
			(defq level (vec-norm (doubles (first forward) +double_0 (third forward)))
				wide (sun-lens eye sun_way +sun_size +sun_deep +sun_texels)
				near (sun-lens (nums-add eye (nums-scale level (* +near_size +near_ahead))) sun_way +near_size +near_deep +near_texels)
				close (sun-lens (nums-add eye (nums-scale level (* +close_size +close_ahead))) sun_way +close_size +close_deep +close_texels))
			(setq sun_drawn (list wide near close))
			(list (list "sun" +sun_texels +sun_texels :nil (sun-casts wide (const (doubles +double_1 +double_1 +double_0 +double_0)) :nil))
				(list "near" +near_texels +near_texels :nil (sun-casts near hole :t))
				(list "close" +close_texels +close_texels :nil (sun-casts close hole :t))))))

(defun block-masses (b)
	; (block-masses b) -> (masses ids)
	;block b's masses and its buildings' numbers, (parts-ids), kept
	(unless (defq got (. block_masses :find b))
		(. block_masses :insert b (setq got (list (city-masses plan (% b +blocks) (/ b +blocks)) (parts-ids plan b)))))
	got)

(defun ray-box (o d lo hi)
	; (ray-box o d lo hi) -> :nil | along
	;how far along a way d from o it meets the box lo to hi, if it does
	(defq near +double_0 far +aim_far)
	(each (lambda (a)
			(defq oa (elem-get o a) da (elem-get d a) la (elem-get lo a) ha (elem-get hi a))
			(cond
				((< (abs da) (const (/ +double_1 (n2d 1000000)))) (if (or (< oa la) (> oa ha)) (setq far +double_-1)))
				(:t (defq s0 (/ (- la oa) da) s1 (/ (- ha oa) da))
					(setq near (max near (min s0 s1)) far (min far (max s0 s1))))))
		'(0 1 2))
	(if (<= near far) near))

(defun far-aim (eye way far)
	; (far-aim eye way far) -> :nil | (along (b n id))
	;the first building not broken a way from the eye meets before far,
	;of the masses of the blocks it passes over, so one far off, not an
	;object of the world, is hit as one near is, (. wreck :whole)
	(defq best :nil seen (list) s +double_0)
	(while (and (< s far) (or (not best) (< s (+ (first best) +block))))
		(defq x (+ (first eye) (* (first way) s)) z (+ (third eye) (* (third way) s))
			bi (n2i (floor (/ (+ x +city_half) +block))) bj (n2i (floor (/ (+ z +city_half) +block))) b (+ bi (* bj +blocks)))
		(when (and (< -1 bi +blocks) (< -1 bj +blocks) (not (find b seen)))
			(push seen b)
			(bind '(ms ids) (block-masses b))
			(each (lambda (m)
					(bind '(x0 z0 x1 z1 y0 & & id) m)
					(and (not (. wreck :live? id))
						(defq a (ray-box eye way (doubles x0 (- y0 +double_1) z0) (doubles x1 (mass-top m) z1)))
						(< a far) (or (not best) (< a (first best)))
						(setq best (list a (list b (find id ids) id)))))
				ms))
		(setq s (+ s +aim_step)))
	best)

(defun aim-at (eye way)
	; (aim-at eye way) -> :nil | (along whole)
	;how far along a way from the eye the first object of the world it
	;meets is, and if a building whole, (b n id), (. wreck :aim), or one
	;not an object of the world, far off, (far-aim), or the ground itself
	;if that is nearer, found again where it was last thought to be, as it
	;rises and falls, (city-height)
	(defq hit (. wreck :aim eye way +aim_far) down (neg (second way)))
	(if (defq far (far-aim eye way (if hit (first hit) +aim_far))) (setq hit far))
	(when (> down +double_0)
		(defq along (/ (- (second eye) (city-height plan (first eye) (third eye))) down))
		(times 3 (setq along (/ (- (second eye) (city-height plan (+ (first eye) (* (first way) along))
			(+ (third eye) (* (third way) along)))) down)))
		(and (< along +aim_far) (or (not hit) (< along (first hit))) (setq hit (list along :nil))))
	hit)

(defun fire (&optional missile)
	;a bolt, or a missile, from the next gun, at what is under the pointer,
	;or the view's middle if it is off the picture, as far as a shot
	;reaches; none while the walk is held, its clock stopped
	(when (and walking aim_eye)
		(bind '(across up) (ifn stick (list +double_0 +double_0)))
		(defq way (vec-norm (nums-add aim_way (nums-add (nums-scale aim_right (* across aim_wide)) (nums-scale aim_up (* up +spread_y)))))
			hit (aim-at aim_eye way)
			to (nums-add aim_eye (nums-scale way (if hit (first hit) +aim_far)))
			from (nums-sub (nums-add aim_eye (nums-scale aim_right (* (n2d gun) +gun_out))) (nums-scale aim_up +gun_down)))
		(setq gun (neg gun))
		(bind '(vel took) (if missile (arc-to from to +missile_speed +missile_fall +missile_far) (arc-to from to +bolt_speed)))
		(push bolts (list from vel (/ (n2d (- (pii-time) began)) +second) (n2d gun) to from vel took (if hit (second hit)) missile))
		(cond
			(missile (if (num? launch_sound) (audio-play-rpc launch_sound (* gun -60) +double_1)))
			(beam_sounds (audio-play-rpc (elem-get beam_sounds (random (length beam_sounds))) (* gun -60) (const (n2d 0.6)))))))

(defun dust-seen? (at big spread)
	; (dust-seen? at big spread) -> :t | :nil
	;may a puff at a place, of what was so big, be seen: in the walker's
	;view across, spread its either side at a distance of 1, or near it
	(defq dx (- (first at) wx) dz (- (third at) wz) sx (sin body) cz (neg (cos body)) ahead (+ (* dx sx) (* dz cz))
		edge (+ big +dust_edge))
	(and (> ahead (neg edge))
		(<= (abs (- (* dx cz) (* dz sx))) (+ (* (abs ahead) spread) edge))))

(defun dust-puffs (puffs seconds dt)
	; (dust-puffs ((at size vel leafy box) ...) seconds dt)
	;parts blasted out of being, this frame's: each a puff of dust where it
	;was, the more the bigger it was, as many as the CPU's rung says,
	;(effects-set), but no more than +dust_most, fewer past +dust_near off,
	;the specks then bigger, so many as big as it covering it, from all
	;over where it was, so what went is hidden by it, going on as it went,
	;thrown out each its own way, green if leafy. Each speck is seen
	;through, so all of them are drawn: dust_cover is how many times over
	;those in the air fill the view, and the nearer that is to +dust_full
	;the fewer of a puff's are made, no bigger, none at last, the dust
	;there already hiding what goes; but a whole, a storey or a roof gone
	;at once, always all its own, +dust_whole, all through its box, (dims
	;turn), so big that they cover it. None for what is out of the view,
	;(dust-seen?), nor does it count in dust_cover. All given their draw at
	;once
	(defq greys (list) greens (list) view_wide (* (view-spread +spread_y (first size) (second size)) +dust_wider))
	(setq dust_cover (* dust_cover (max +double_0 (- +double_1 (/ dt +dust_life)))))
	(each (lambda ((at size vel leafy box))
			(defq dx (- (first at) wx) dz (- (third at) wz) far (max +dust_close (sqrt (+ (* dx dx) (* dz dz))))
				n (if box (max +dust_least (min +dust_whole (n2i (* size +dust_wholes)))) (min +dust_most (max dust_least (n2i (* size dust_specks (min +double_1 (/ +dust_near far)))))))
				speck (max +dust_size (if box (sqrt (/ (* size (second (sort (map (const identity) (first box)) (const -)))) (n2d n))) (/ size (sqrt (n2d n)))))
				spread (* size +double_1/2)
				;a speck's share of the view, a square twice it across
				fill (min +double_1 (/ (* +dust_fill speck speck) (* far far)))
				n (if box n (n2i (+ (* (n2d n) (max +double_0 (- +double_1 (/ dust_cover +dust_full)))) (rnd-unit))))
				pieces (if leafy greens greys)
				n (if (dust-seen? at size view_wide) n 0))
			(setq dust_cover (+ dust_cover (* (n2d n) fill)))
			(times n
				(push pieces (particle-piece (nums-add at (if box
						(quat-vec3-rot (second box) (nums-mul (first box) (doubles (rnd-between +double_-1/2 +double_1/2)
							(rnd-between +double_-1/2 +double_1/2) (rnd-between +double_-1/2 +double_1/2))))
						(nums-scale (rnd-way) (* spread (rnd-unit)))))
					(nums-add (nums-scale vel +double_1/4) (nums-scale (rnd-way) (* +dust_throw (rnd-unit))))
					(rnd-way) +double_0 (* speck (+ +double_1/2 (rnd-unit))) seconds))))
		puffs)
	(. dust :add 0 seconds greys)
	(. leaf_dust :add 0 seconds greens))

(defun rubble-grain (long rise die loud pan)
	;a grain of the rubble's recording as long as long, from a place in it
	;at random, running round from its end to its start, cut to loop,
	;(. rubble :play)
	(. rubble :play (* (rnd-unit) (. rubble :seconds)) long rise die loud pan))

(defun heard-at (to &optional half)
	; (heard-at to [half]) -> (heard pan)
	;how loud a sound at a place is heard, the further off the quieter,
	;half as loud so far off, +blast_heard if not said, and from which side
	;of the walker
	(setd half +blast_heard)
	(defq dx (- (first to) wx) dz (- (third to) wz) far (sqrt (+ (* dx dx) (* dz dz))))
	(list (/ half (+ half far))
		(if (> far +double_1) (/ (+ (* dx (cos body)) (* dz (sin body))) far) +double_0)))

(defun hit-heard (sound to half)
	;a hit's recording played from where it is, (heard-at)
	(bind '(loud pan) (heard-at to half))
	(audio-play-rpc sound (n2i (* pan +hit_pan)) loud))

(defun building-crash ()
	;the buildings crashing: what crashed since the last grain, meeting
	;what it fell on or into, (. wreck :crashed), heard from where, a
	;section of the collapse from a place at random played through, never
	;over one playing, the next begun as it dies away, so long as anything crashes
	;on, as loud as +crash_loud less up to +crash_softer, the quieter the
	;further off, +crash_louder that of +crash_many crashes or more, fewer
	;the quieter, so a tower coming down is loud and the last few of it die
	;away, to +crash_loudest at most
	(when (and (>= seconds crash_heard) (defq fell (. wreck :crashed)))
		(bind '(n at) fell)
		(bind '(heard pan) (heard-at at))
		(defq share (min +double_1 (/ (n2d n) +crash_many))
			long (+ +crash_short (* share (+ +crash_long (* +crash_longer (rnd-unit)))))
			die (min +crash_die (* long +double_1/2)))
		(setq crash_heard (+ seconds (- long die)))
		(rubble-grain long +crash_rise die
			(min +crash_loudest (* heard +crash_louder share (- +crash_loud (* +crash_softer (rnd-unit)))))
			pan)))

(defun fires-light (to reaches)
	;what a blast leaves burning: a missile's, some of the rubble it threw,
	;spread through it, and sparks thrown out of it, toward the walker, off
	;the wall it hit and not into it, each a fire where it lands; a
	;bolt's, one piece now and then
	(defq now (/ (n2d (- (pii-time) began)) +second) lit (lambda (at key low high &optional vel)
			(. fires :add at (rnd-between low high) (rnd-between +fire_long +fire_longer) now key vel)))
	(cond
		(reaches
			(each (lambda ((at key)) (lit at key +fire_big +fire_bigger)) (. wreck :kindle to reaches +fires_missile))
			(defq toward (doubles (- wx (first to)) +double_0 (- wz (third to))))
			(times +sparks_missile
				(defq way (rnd-way))
				(if (< (nums-dot way toward) +double_0) (setq way (nums-scale way +double_-1)))
				(lit to :nil +fire_big +fire_bigger (doubles (* (first way) +spark_fast) (* (abs (second way)) +spark_up) (* (third way) +spark_fast)))))
		((= (random +fires_bolt) 0)
			(each (lambda ((at key)) (lit at key +fire_small +fire_smaller)) (. wreck :kindle to +double_5 1)))))

(defun fires-burn (seconds dt)
	;the fires moved on, each where what it is on is, caught as that comes
	;to rest, one with nothing under it out, falling to the rubble next
	;below or the ground to catch there, so none is seen in the air but as
	;a spark, its embers behind it
	(. fires :step seconds dt (lambda (key) (. wreck :burning key))
		(lambda (at)
			(cond
				((nempty? (defq on (. wreck :kindle at +fire_on 1))) (first on))
				((<= (second at) (defq ground (city-height plan (first at) (third at))))
					(list (doubles (first at) ground (third at)) :ground)))))
	(if (nempty? (defq pieces (. fires :embers))) (. embers :add 0 seconds pieces))
	(if (nempty? (setq pieces (. fires :smoke seconds dt +smoke_rate))) (. smoke :add 0 seconds pieces)))

(defun blast-at (to &optional quiet reaches)
	;a blast where a bolt came, or the walker crashed, what it broke heard,
	;grains of the rubble's recording from the blast's side, the quieter
	;the further off; none if quiet; a missile's reaches further
	(defq broke (. wreck :blast to reaches))
	(if quiet (. fires :douse to +fire_stamped) (fires-light to reaches))
	;the ground under it marked, burnt, strewn and dug, if it is near
	(unless quiet
		(defq high (- (second to) (city-height plan (first to) (third to))))
		(if (< high +scorch_high)
			(. damage :blast (first to) (third to) (- +double_1 (/ (max +double_0 high) +scorch_high)) reaches)))
	(when (and (not quiet) (> broke 0))
		(bind '(heard pan) (heard-at to))
		(defq long (min +broke_most (+ +broke_long (* +broke_longer (n2d broke)))))
		(rubble-grain long +crash_rise (* long +blast_die)
			(* heard (min +double_1 (+ +broke_loud (* +broke_louder (n2d broke))))) pan)))

(defun tile-again (t)
	; (tile-again t)
	;tile t's buildings as seen far off asked for again, without those
	;broken: once at a time, what is broken while it is made asked for as
	;it comes, (tile-came), not a job for each
	(cond
		((. tiles_out :find t) (. tiles_out :insert t :again))
		(:t (. tiles_out :insert t :out)
			(jobs-open)
			(. jobs :add (list (tile-ask t)))
			(jobs-order))))

(defun tile-came (t)
	; (tile-came t)
	;tile t's buildings come, asked for again if more were broken since
	(defq again (eql (. tiles_out :find t) :again))
	(. tiles_out :erase t)
	(if again (tile-again t)))

(defun tree-job (k)
	; (tree-job k) -> (id ms)
	;the building of a tree job, its number and masses
	(defq b (/ (- k +tree_job) +tree_block) id (elem-get (parts-ids plan b) (% (- k +tree_job) +tree_block)))
	(list id (filter (# (= (elem-get %0 7) id)) (city-masses plan (% b +blocks) (/ b +blocks)))))

(defun tree-come (k data)
	;a building's sub-objects come from the farm: the building as one
	;object let go of, they in its place, its far tile made again without
	;it, and each shot that waited for them blasted
	(defq shots (filter (# (= (first %0) k)) tree_shots))
	(when (nempty? shots)
		(setq tree_shots (filter (# (/= (first %0) k)) tree_shots))
		(bind '(id ms) (tree-job k))
		(unless (. wreck :live? id)
			(defq t (- k +tree_job) b (/ t +tree_block) n (% t +tree_block) bi (% b +blocks) bj (/ b +blocks))
			(. wreck :unwhole id b n)
			(. wreck :make-tree plan ms (leaf-tree data))
			(push broken (list id b n))
			(when (defq got (elem-get nears b))
				(when (some (# (= (first %0) n)) (second got))
					(object-forget b n)
					(elem-set got 1 (filter (# (/= (first %0) n)) (second got)))))
			(tile-again (+ (/ bi +tile_blocks) (* (/ bj +tile_blocks) +tiles))))
		(each (# (blast-at (second %0) (third %0) (elem-get %0 3))) shots)))

(defun hit-at (to best &optional quiet reaches)
	;a blast at a place, by a bolt or the walker crashing, quiet if the
	;crash's, its rubble heard as the crash's own; a building hit still one
	;object broken first into its sub-objects, asked of the farm, the blast
	;once they come, (tree-come)
	(cond
		((and best (not (. wreck :live? (third best))))
			(bind '(b n &ignore) best)
			(defq k (+ +tree_job (* b +tree_block) n))
			(unless (some (# (= (first %0) k)) tree_shots)
				(jobs-open)
				(. jobs :add (list (setf-> (str-alloc +city_job_size) (+city_job_seed seed) (+city_job_num k))))
				(jobs-order))
			(push tree_shots (list k to quiet reaches)))
		((blast-at to quiet reaches))))

(defun missile-hit (to best seconds)
	;a missile come to where it was aimed, or met something: its fire flung
	;out, lighting all round, its smoke, heard, and its blast, (hit-at)
	(if (num? boom_sound) (hit-heard boom_sound to +missile_heard))
	(push flashes (list to seconds +burst_life +burst_bright +missile_colour))
	(defq pieces (list))
	(times +flare_specks
		(defq way (rnd-way))
		(push pieces (particle-piece (nums-add to (nums-scale way (* +flare_out (rnd-unit)))) (nums-scale way (* +flare_fast (rnd-unit)))
			way +double_0 (* +flare_size (+ +double_1/2 (rnd-unit))) seconds)))
	(. flare :add 0 seconds pieces)
	(dust-puffs (list (list to +smoke_big (const (doubles +double_0 +double_4 +double_0)) :nil
		(list (const (doubles +smoke_big +smoke_big +smoke_big)) (quat-unity)))) seconds +double_0)
	(hit-at to best :nil +missile_reach))

(defun bolt-hit (to best seconds)
	;a bolt come to where it was aimed, heard, a flash, and a blast there,
	;(hit-at)
	(if shot_sounds (hit-heard (elem-get shot_sounds (random (length shot_sounds))) to +bolt_heard))
	(push flashes (list to seconds +flash_life +flash_bright +bolt_colour))
	(hit-at to best))

(defun walk-crash (seconds)
	;a tree ahead of the walker pushed over, (. wreck :fell); what stands
	;ahead of it pushed through, slowly, broken where it
	;is met, a building still one object as a bolt breaks it, its rubble heard;
	;rubble passed through, (. wreck :crash)
	(unless (= speed +double_0)
		(defq ahead (if (< speed +double_0) (neg +crash_ahead) +crash_ahead) gx (sin legs) gz (neg (cos legs))
			at (doubles (+ wx (* gx ahead)) (+ (city-height plan wx wz) +crash_high) (+ wz (* gz ahead))))
		;a tree walked into felled, pushed over the way the walker goes
		(defq back (if (< speed +double_0) +double_-1 +double_1))
		(. wreck :fell at +crash_reach (doubles (* gx back) +double_0 (* gz back)))
		(when (defq met (. wreck :crash at +crash_reach))
			(setq speed (max (neg +crash_speed) (min +crash_speed speed)))
			;the thud of its first meeting a building whole; what it breaks
			;heard as it falls and crashes, (building-crash)
			(and (num? thud_sound) (list? met) (> (- seconds crash_met) +thud_after) (audio-play-rpc thud_sound 0 +thud_loud))
			(setq crash_met seconds)
			(when (> (- seconds crash_at) +crash_every)
				(setq crash_at seconds)
				(defq out (if (< speed +double_0) (neg +crash_reach) +crash_reach))
				(hit-at (doubles (+ (first at) (* gx out)) (second at) (+ (third at) (* gz out))) (if (list? met) met) :t)))))

(defun foot-crush ()
	;the foot just come down crushing the rubble under it, (. wreck :crush),
	;heard from its side, the louder the more it crushed
	(defq side (if (odd? step_said) (neg +foot_apart) +foot_apart)
		fx (+ wx (* (cos legs) side)) fz (+ wz (* (sin legs) side))
		at (doubles fx (+ (city-height plan fx fz) +foot_high) fz) n (. wreck :crush at +foot_crush))
	;and any fire there stamped out
	(. fires :douse at +fire_stamped)
	(and crush_sounds (> n 0)
		(audio-play-rpc (elem-get crush_sounds (random (length crush_sounds)))
			(if (odd? step_said) (neg +step_pan) +step_pan) (min +crush_most (+ +crush_loud (* +crush_more (n2d n)))))))

(defun guns-fire (seconds)
	;the next bolt if the button is held, or was clicked, or space held, and
	;it is +fire_every since the last
	(when (and (or firing fire_asked (find +sc_space held)) (>= (- seconds fired_at) +fire_every))
		(setq fired_at seconds fire_asked :nil)
		(fire)))

(defun bolts-fly (seconds dt)
	;the bolts and missiles flown on, straight or on an arc, never steered:
	;each lands where it was aimed, unless it meets something on the way, a
	;live building's part, one falling too, looked for from where it was a
	;frame before; a missile's trail left behind its tail, (arc-trail)
	(defq puffs (list))
	(setq bolts (filter (lambda (bolt)
			(bind '(was & born & to from vel0 took best missile) bolt)
			(defq pull (if missile +missile_fall) t (min took (- seconds born)) at (arc-at from vel0 pull t) gone (vec-dist at was)
				way (if (> gone +double_0) (nums-scale (nums-sub at was) (/ +double_1 gone))) met (if way (. wreck :aim was way gone)))
			(elem-set bolt 0 at) (elem-set bolt 1 (arc-vel vel0 pull t))
			(cond
				((or met (>= t took))
					(if met (setq to (nums-add was (nums-scale way (first met))) best (second met)))
					(if missile (missile-hit to best seconds) (bolt-hit to best seconds))
					:nil)
				(missile (setq puffs (cat puffs (arc-trail from vel0 pull t dt seconds +missile_long +trail_apart +trail_specks +trail_size))))
				(:t)))
		bolts)
		flashes (filter (# (< (- seconds (second %0)) (third %0))) flashes))
	(if (nempty? puffs) (. trail :add 0 seconds puffs)))

(defun bolts-draws (view eye pixel seconds)
	; (bolts-draws view eye pixel seconds) -> draws
	;the bolts and missiles in flight, each spinning its gun's way, a bolt
	;no longer than it has come
	(map (lambda ((at vel born turn & from & & & missile))
			(defq way (vec-norm vel) angle (* turn (- seconds born)))
			(if missile
				(bolt-draw +mesh_missile view eye at way +missile_wide +missile_long +missile_colour +bolt_reversed_files
					(* angle +missile_spin) +double_-1)
				(bolt-draw +mesh_bolt view eye at way (max +bolt_wide (* (vec-dist at eye) pixel +bolt_pixels))
					(max +double_1/10 (min +bolt_long (vec-dist at from))) +bolt_colour +bolt_reversed_files (* angle +bolt_spin))))
		bolts))

(defun bolts-lights (eye seconds)
	; (bolts-lights eye seconds) -> ((name val) ...)
	;the light of the four nearest of them, a missile's its motor's, and of
	;the four nearest flashes, dying away, lib/gpu/lights.inc, and of the
	;nearest fires with what is left of the eight
	(defq near (lambda (lights) (lights-near lights (min 4 (length lights)))))
	(lights-vals (lights-near (cat
		(defq quick (cat (near (map (lambda ((at vel & & & & & & & missile))
				(if missile
					(light-of eye (nums-sub at (nums-scale (vec-norm vel) +missile_long)) +missile_bright +missile_colour)
					(light-of eye at +bolt_bright +bolt_colour))) bolts))
			(near (map (lambda ((at born life bright colour))
				(light-of eye at (* bright (- +double_1 (/ (- seconds born) life))) colour)) flashes))))
		(lights-near (. fires :lights seconds eye +fire_bright +fire_far) (- 8 (length quick)))) 8)))

(defun smooth-fit (now)
	; (smooth-fit now) -> num
	;how many sub-frames this frame is, the ladder's, (Details), but as
	;things fall and the last frame ran long as many less at once as would
	;have kept it to +smooth_slow, a fall over long before the ladder has
	;moved; and one more at a time as there is room for it, or all is still
	(defq n (min sub_frames smooth_most) gpu (max 1 (get :took render)) falling (nempty? (get :moving wreck)) since (- now smooth_at))
	(cond
		((and falling (> n 1) (> since +smooth_wait) (> (+ frame_took gpu) +smooth_slow))
			(setq smooth_at now smooth_most (max 1 (min (dec n) (/ (* n (- +smooth_slow frame_took)) gpu)))))
		((and (< smooth_most +sub_frames_most) (> since +smooth_back)
				(or (not falling) (< (+ frame_took (/ (* gpu (inc n)) n)) +smooth_slow)))
			(setq smooth_at now smooth_most (inc smooth_most))))
	(min sub_frames smooth_most))

(defun draw-frame ()
	;the city as the walker sees it, and the sky
	(defq now (pii-time) dt (min +double_1/10 (/ (n2d (- now frame_last)) +second)))
	;held, nothing moves and the clock waits
	(unless walking (setq began (+ began (- now frame_last)) dt +double_0))
	(setq frame_last now)
	(defq seconds (/ (n2d (- now began)) +second))
	(if walking (walk-crash seconds))
	(walk dt seconds)
	(if (= fell_at seconds) (foot-crush))
	(day-now seconds)
	;the near buildings' leaves
	(leaf-update)
	;the bolts in flight, first, as one that hits makes a building live,
	;then what is shot down moved on and its instances made, so a building
	;broken is drawn of its sub-objects the frame it is let go
	(guns-fire seconds)
	(bolts-fly seconds dt)
	(.-> wreck (:step dt seconds) (:batches))
	(fires-burn seconds dt)
	(building-crash)
	;the trees felled, their stumps left
	(trees-felled)
	;the small rubble far off let go of, a few of it a frame, nearer out of
	;the walker's view
	(. wreck :tidy wx wz (doubles (sin body) (neg (cos body))) (view-spread +spread_y (first size) (second size)))
	;what is blasted to dust puffed, its grit left on the ground if it was
	;near it, and the grit of the rubble swept
	(defq puffs (. wreck :dusted))
	(dust-puffs puffs seconds dt)
	(each (lambda ((at size & leafy &ignore))
			(and (not leafy) (< (- (second at) (city-height plan (first at) (third at))) +grit_high)
				(. damage :grit (first at) (third at) size)))
		puffs)
	(each (lambda ((x z size)) (. damage :grit x z size)) (. wreck :swept))
	;the rubble's crunching written ahead of what is heard
	(. rubble :feed)
	;the eye in the cockpit, dipping and swaying as the steps go, jolted as
	;each foot comes down
	(defq step (- pace_at (floor pace_at)) foot (- +double_1 (abs (- (* step +double_2) +double_1)))
		cp (cos pitch) jolt (* +jolt (max +double_0 (- +double_1 (/ (- seconds fell_at) +jolt_for))))
		side (* +sway (sin (* pace_at +double_pi)))
		eye (doubles (+ wx (* (cos legs) side)) (- (+ (city-height plan wx wz) +eye_high) (* +dip (- +double_1 foot) (min +double_1 (/ (abs speed) +double_2))))
			(+ wz (* (sin legs) side)))
		lp (- pitch jolt) clp (cos lp)
		forward (doubles (* (sin body) clp) (sin lp) (neg (* (cos body) clp)))
		right (vec-norm (doubles (neg (third forward)) +double_0 (first forward)))
		up (vec-cross-3d right forward)
		spread_x (view-spread +spread_y (first size) (second size))
		look (view-look right up forward)
		lens (view-lens spread_x +spread_y +near +far :reversed)
		view (view-matrix lens look eye)
		sides (view-sides forward right up spread_x +spread_y)
		pixel (/ (* +double_2 +spread_y) (n2d (second size)))
		vvals (list (list 'lens view) (list 'eye eye))
		;the hole the near objects are drawn in, where the far buildings are not
		hole (near-hole)
		;the light's maps, drawn again first if they are to be, and their
		;views, pictures and how they are read
		passes (sun-passes eye forward hole)
		lenses (ifn sun_drawn (list (mat4x4-unity) (mat4x4-unity) (mat4x4-unity)))
		spics (if sun_drawn '("p sun" "p near" "p close") (list sun_blank sun_blank sun_blank))
		svals (list (list 'sun_lens (first lenses)) (list 'near_lens (second lenses)) (list 'close_lens (third lenses))
			(list 'sun_push (/ (* +sun_push +sun_size) (n2d +sun_texels)))
			(list 'near_push (/ (* +sun_push +near_size) (n2d +near_texels)))
			(list 'close_push (/ (* +sun_push +close_size) (n2d +close_texels))))
		vvals (cat vvals svals)
		bvals (cat (list (list 'lens view) (list 'eye eye) (list 'hole hole)) svals)
		wvals (cat (list (list 'lens view) (list 'eye eye)) svals)
		pvals (cat (list (list 'sun sun) (list 'daylight daylight) (list 'above above) (list 'haze haze)
			(list 'eye eye) (list 'pixel pixel) (list 'night night)
			(list 'sun_on (if sun_drawn +double_1 +double_0))
			(list 'sun_texels (n2d +sun_texels)) (list 'sun_bias (/ (* +bias_texels +sun_size) (* (n2d +sun_texels) +sun_deep)))
			(list 'near_texels (n2d +near_texels)) (list 'near_bias (/ (* +bias_texels +near_size) (* (n2d +near_texels) +near_deep)))
			(list 'close_texels (n2d +close_texels)) (list 'close_bias (/ (* +bias_texels +close_size) (* (n2d +close_texels) +close_deep)))
			;the ground's waves, and the street lamps, on as the light goes
			(list 'waves waves) (list 'lamps_on (max +double_0 (min +double_1 (* (- night +lamps_from) +lamps_rise)))))
			;and what is fired and goes off
			(bolts-lights eye seconds))
		draws (list))
	;the pictures of the ground and the buildings: the light's maps and
	;the city's, for the lamps and what the glass sees
	(defq pics (cat spics (list city_pic lamp_pic)))
	;the tiles come, those in view, and the badlands, the ground with the
	;battle's marks on it
	(defq gvals (cat pvals (list (list 'damage_half +city_half)))
		gpics (cat pics (list (. damage :picture seconds))))
	(each (lambda (got)
			(when got
				(bind '(lo hi) (city-tile-box (!)))
				(if (view-box? sides eye lo hi) (push draws (list (+ city_ids (!)) vvals gvals gpics)))))
		had)
	(if bad_had (push draws (list (+ city_ids (* +tiles +tiles)) vvals gvals gpics)))
	;the buildings of the tiles in view
	(each (lambda (got)
			(when got
				(bind '(lo hi) (city-buildings-box (!)))
				(if (view-box? sides eye lo hi) (push draws (list got bvals pvals pics *built_files*)))))
		built)
	;the buildings of the blocks round as objects, their leaves
	(setq draws (cat draws (leaf-draws wvals pvals pics leaf_files sides eye)
		(tree-draws wvals pvals pics leaf_files sides eye)))
	;what is shot down, its lights out, and where a shot goes
	(setq draws (cat draws (. wreck :draws wvals (cat pvals '((lights 0))) pics leaf_files box_files))
		aim_eye eye aim_way forward aim_right right aim_up up aim_wide spread_x)
	(setq draws (cat draws (bolts-draws view eye pixel seconds)))
	;what is seen through, the dust, over what is behind it, so after the
	;sky: it hides nothing, and a sky drawn after it would cover it
	(defq spot_vals (list (list 'lens view) (list 'eye eye) (list 'right right) (list 'up up) (list 'pixel pixel) (list 'pixels +dust_pixels))
		dvals (cat spot_vals (list (list 'gravity +dust_fall)))
		dpvals (list (list 'sun sun) (list 'daylight daylight) (list 'above above)))
	(defq seen (cat (. dust :draws seconds dvals (cat dpvals (list (list 'dust +dust_grey))) '() dust_files)
		(. leaf_dust :draws seconds dvals (cat dpvals (list (list 'dust +dust_green))) '() dust_files)
		;the fires' smoke, taken by the wind
		(. smoke :draws seconds (cat spot_vals (list (list 'gravity +smoke_wind))) (cat dpvals (list (list 'dust +smoke_grey))) '() dust_files)
		;the fires burning, the missiles' fire and trails, over it
		(. embers :draws seconds dvals (list (list 'hot +ember_colour) (list 'most +double_1)) '() +trail_reversed_files)
		(. fires :draws seconds view eye +fire_reversed_files)
		(. flare :draws seconds dvals (list (list 'hot +missile_colour) (list 'most +flare_hide)) '() +trail_reversed_files)
		(. trail :draws seconds dvals (list (list 'hot +trail_colour) (list 'most +trail_hide)) '() +trail_reversed_files)))
	(def render :clear (argb haze))
	(sub-frames-frame render (cat draws
		;the moon, the eye's way to it the same however far the eye goes, as
		;anything in the sky, turning slowly on its leaning axis; then the
		;sky, at the back, after all that hides them; then what is seen
		;through
		(list (list +mesh_moon (list (list 'model (mat4x4-mul (mat4x4-translate
						(+ (first eye) (* (first moon_way) +moon_far)) (+ (second eye) (* (second moon_way) +moon_far))
						(+ (third eye) (* (third moon_way) +moon_far)))
					(mat4x4-mul (const (mat4x4-scale +moon_size +moon_size +moon_size))
						(defq spin (mat4x4-mul (const (mat4x4-rotz +moon_lean)) (mat4x4-roty (* seconds +moon_turn)))))))
				(list 'spin spin) (list 'lens view))
			(list (list 'sun sun_at) (list 'haze haze) (list 'above above) (list 'rise (second moon_way))
				(list 'bright (+ +sky_bright (* +double_3 night))))
			(list moon_map) moon_files)
		(list +mesh_sky '()
			(list (list 'forward forward) (list 'right right) (list 'up up)
				(list 'spread (doubles spread_x +spread_y)) (list 'sun sun_at) (list 'haze haze) (list 'above above)
				(list 'moon moon_way) (list 'night night) (list 'time seconds) (list 'starry +double_1))
			'() sky_files))
		seen)
		passes (smooth-fit now) frames +mesh_sky)
	(++ frames))

(defun set-size (wanted)
	;the window the size of the frame wanted, now; the canvas of it is made
	;when the next frame is given
	(bind '(w h) wanted)
	;no bigger than the screen has room for with the window's title and
	;toolbars, its shape kept, (view-room); its border and shadow may be
	;off the screen
	(defq edge (+ (abs (get :border *window*)) (get :shadow *window*)))
	(def *backdrop* :min_width w :min_height h :want_width w :want_height h)
	(bind '(& wh) (. *window* :want_size))
	(bind '(w h) (view-room w h 0 (- wh h edge edge)))
	(def *backdrop* :min_width w :min_height h :want_width w :want_height h)
	(bind '(x y) (. *window* :get_pos))
	(bind '(& wh) (. *window* :want_size))
	(bind '(x y ww wh) (view-fit x y (+ w edge edge) wh edge))
	(. *window* :change_dirty x y ww wh)
	(. (ifn shown *canvas*) :change 0 0 w h)
	(. *window* :layout)
	(setq want (if (and (= w (first wanted)) (= h (second wanted))) wanted (list w h))))

(defun set-zoom (at)
	; (set-zoom at)
	;the view the size of +sizes at, a size up or down, none past the ends
	(setq zoom (max 0 (min (dec (length +sizes)) at)))
	(set-size (elem-get +sizes zoom)))

(defun new-canvas ()
	;a canvas of the size wanted, if that is not the size there is, not on
	;show till a frame of it is whole
	(unless (eql want size)
		(unless shown (setq shown *canvas*))
		(setq *canvas* (make-canvas want) size want)
		(. render :canvas *canvas*)))

(defun show-canvas ()
	;a frame of the new canvas is whole: it goes on show, the old let go of
	(.-> shown :sub :free)
	(. *backdrop* :add_child *canvas*)
	(bind '(w h) size)
	(. *canvas* :change 0 0 w h)
	(. *window* :layout)
	(setq shown :nil))

(defun walk-show ()
	;the walk's button a filled circle while it walks, to hold it, a circle
	;while it is held
	(defq button (first (. *walk* :children)))
	(. button :set_text (num-to-utf8 (if walking +sym_run_hold +sym_run_go)))
	(def button :tip_text (if walking "hold the walk" "walk on"))
	(.-> *window* :layout :dirty_all))

(defun music-show ()
	;the play button a pause while the music is on
	(defq play (second (. *music* :children)) on (. music :title))
	(. play :set_text (num-to-utf8 (if on +sym_media_pause +sym_media_play)))
	(def play :tip_text (if on "pause" "play")))

(defun config-default ()
	(scatter (Emap) :version +config_version :name name :mode :auto :music :t
		:gpu_rung +sub_frames_rungs :cpu_rung (dec (length cpu_rungs)) :place :nil :walking :t :day 60000))

(defun config-load ()
	;the defaults with what was kept laid over them,
	;docs/ai_digest/app_configuration.md
	(setq *config* (config-kept +config_file +config_version (config-default))))

(defun place-now ()
	; (place-now) -> (x z legs body pitch i j)
	;where the walker is, the ways its legs and body face and how far up it
	;looks, in thousandths, and the junction the autopilot walks to
	(cat (map (# (n2i (* %0 +thousand))) (list wx wz legs body pitch)) auto_to))

(defun config-save ()
	;the place, so the same name goes on from there, and the time of day,
	;in thousandths, so a view halted and quit comes back as it was
	(scatter *config* :name name :mode mode :zoom zoom :music music_on
		:gpu_rung (. (. ladder :gpu) :rung) :cpu_rung (. (. ladder :cpu) :rung) :walking walking :day (n2i (* day_at +thousand))
		:place (defq place (place-now)))
	(setq kept (str place) kept_at (pii-time))
	(config-keep +config_file *config*))

(defun place-keep ()
	;the config kept every +keep_every the place has changed, so where the
	;walker stands and the view are kept as it goes, not only as it quits
	(when (> (- (pii-time) kept_at) +keep_every)
		(if (eql (str (place-now)) kept) (setq kept_at (pii-time)) (config-save))))

(defun next-frame ()
	;the next frame, if the last is whole
	(unless (. render :busy)
		(defq start (pii-time))
		(if shown (show-canvas))
		(new-canvas)
		(draw-frame)
		(setq given start frame_took (- (pii-time) start))
		(place-keep)))

(defun pace ()
	(if (eql (get :kind render) :gpu) +pace_gpu +pace))

(defun main ()
	;one of it on this system, ./app.lisp: what is sent to it is not read
	(defq service (mail-declare (mail-mbox) "@Armour" "Armour 1.0"))
	(setq select (task-mboxes +select_size)
		render (Render-tris *canvas* +ground_vertex +ground_lit)
		step_sounds (map (const audio-add-rpc) +step_files)
		step_sounds (if (every (const num?) step_sounds) step_sounds)
		beam_sounds (map (const audio-add-rpc) +beam_files)
		beam_sounds (if (every (const num?) beam_sounds) beam_sounds)
		shot_sounds (map (const audio-add-rpc) +shot_files)
		shot_sounds (if (every (const num?) shot_sounds) shot_sounds)
		rubble (Grains +rubble_file +rubble_rate +rubble_peak)
		thud_sound (audio-add-rpc +thud_file)
		launch_sound (audio-add-rpc +launch_file) boom_sound (audio-add-rpc +boom_file)
		crush_sounds (map (const audio-add-rpc) +crush_files)
		crush_sounds (if (every (const num?) crush_sounds) crush_sounds))
	(def render :clear +argb_black)
	(. render :mesh +mesh_sky (sky-verts) (first sky_files))
	(. render :mesh +mesh_moon (globe-verts 48 24) (first moon_files))
	;the moon's map, its pixels in shared memory if the host has it, so the
	;nodes that draw a strip each all read the one copy of it
	(setq moon_map (. (shader-strip-picture (canvas-load "lib/gpu/data/moon.cpm" (+ +load_flag_noswap +load_flag_nodes))) :swap +swap_write))
	(. render :mesh +mesh_dust (particle-speck-mesh) +particle_reversed_vertex)
	(. render :mesh +mesh_fire (particle-speck-mesh) (first +fire_reversed_files))
	(. render :mesh +mesh_bolt (bolt-verts +bolt_sides) (first +bolt_reversed_files))
	(. render :mesh +mesh_missile (missile-verts) (first +bolt_reversed_files))
	(setq smoke (Particles (list +mesh_dust) +smoke_life) embers (Particles (list +mesh_dust) +ember_life) trail (Particles (list +mesh_dust) +trail_life) flare (Particles (list +mesh_dust) +flare_life))
	(setq dust (Particles (list +mesh_dust) +dust_life) leaf_dust (Particles (list +mesh_dust) +dust_life))
	(setq sun_blank (shader-strip-picture (.-> (Canvas 1 1 1) (:fill +argb_black) (:swap +swap_write))))
	(config-load)
	;the ladders, the CPU's of the effects, the GPU's of the sub-frames,
	;from where they were left
	(setq ladder (Details (dec (length cpu_rungs)) +sub_frames_rungs (. *config* :find :cpu_rung) (. *config* :find :gpu_rung)
			+rate_least +rate_most)
		sub_frames (sub-frames-rung (. (. ladder :gpu) :rung)) day_start (/ (n2d (. *config* :find :day)) +thousand)
		mode (if (find (. *config* :find :mode) modes) (. *config* :find :mode) :auto))
	(effects-set)
	(. *mode* :set_selected (find mode modes))
	(city-set (. *config* :find :name))
	(place-start)
	;where it was left, if that is in the city, as it may not be of a
	;bigger one before
	(when (and (defq place (. *config* :find :place))
			(< (/ (n2d (max (abs (first place)) (abs (second place)))) +thousand) +city_half)
			(<= (max (elem-get place 5) (elem-get place 6)) +blocks))
		(bind '(x z l b p i j) place)
		(setq wx (/ (n2d x) +thousand) wz (/ (n2d z) +thousand)
			legs (/ (n2d l) +thousand) body (/ (n2d b) +thousand) pitch (/ (n2d p) +thousand)
			auto_from :nil auto_to (list i j)))
	(jobs-order)
	(setq walking (. *config* :find :walking))
	(walk-show)
	;the size it was left at, fitted to the room the screen has, the
	;smallest too, (view-room)
	(set-zoom (ifn (. *config* :find :zoom) 0))
	;the user's Jukebox favourites behind it, if it had them on
	(setq music (Music select +select_music) music_on (. *config* :find :music))
	(if music_on (. music :start))
	(music-show)
	(.-> *canvas* (:fill +argb_black) (:swap +swap_write))
	(def *window* :tip_mbox (elem-get select +select_tip))
	(. *window* :open)
	(setq due (+ (pii-time) +timer_rate) frame_last (pii-time))
	(mail-timeout (elem-get select +select_timer) +timer_rate 0)
	(while id
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx)
				;a frame that was out is whole: the next at once if it took a
				;tick or more
				(and (not (. render :busy)) (>= (- (pii-time) given) (max +timer_rate (* frame_took (pace))))
					(next-frame)))
			((. music :mail idx msg))
			((= idx +select_task)
				(if jobs (. jobs :launched msg)))
			((= idx +select_reply)
				;a tile made, its mesh given to the render and drawn from the next
				;frame; the rest put in order again. Those of a city before come to
				;a mailbox let go of, (:reply_to), and are not seen
				(when (and jobs (defq out (. jobs :answered msg)))
					(setq jobs_at (pii-time))
					(defq k (getf msg +city_reply_num) data (slice msg +city_reply_data -1) mesh :nil)
					(if (< k +tree_job) (setq mesh (push (floats) data)))
					(cond
						((>= k +object_job) (object-come k data))
						((>= k +tree_job) (tree-come k data))
						((= k +bad_job)
							(. render :mesh (+ city_ids (* +tiles +tiles)) mesh +ground_vertex)
							(setq bad_had :t))
						((>= k +build_job)
							(defq t (- k +build_job) old (elem-get built t)
								id (if old (++ built_next) (+ city_ids +mesh_built t)))
							(if old (. render :unmesh old))
							(. render :mesh id mesh +building_vertex)
							(elem-set built t id)
							(tile-came t))
						(:t (. render :mesh (+ city_ids k) mesh +ground_vertex)
							(elem-set had k :t)))
					(jobs-order)))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_main)
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close)
						(setq id :nil))
					((= id +event_max) (set-zoom (inc zoom)))
					((= id +event_min) (set-zoom (dec zoom)))
					;the GUI resized, the size it is set to fitted again, (view-room)
					((= id +event_layout) (set-zoom zoom))
					((= id +event_name)
						;a name, the city of it from its start
						(defq typed (get :clear_text *name*))
						(when (nempty? (rnd-name-key typed))
							(city-set typed)
							(place-start)
							(jobs-order)))
					((= id +event_walk)
						;held or let go, and the place kept at once
						(setq walking (not walking))
						(walk-show)
						(config-save))
					((= id +event_mode)
						(setq mode (elem-get modes (. *mode* :get_selected)))
						;the autopilot takes over at the junction nearest
						(unless (eql mode :manual)
							(setq auto_from :nil auto_to (list
								(max 1 (min (dec +blocks) (n2i (floor (+ (/ (+ wx +city_half) +block) +double_1/2)))))
								(max 1 (min (dec +blocks) (n2i (floor (+ (/ (+ wz +city_half) +block) +double_1/2)))))))))
					((= id +event_day)
						(setq day_dragged (pii-time)
							day_start (- (/ (* (n2d (get :value *day*)) +day_total) +day_steps)
								(/ (n2d (- (pii-time) began)) (* +second +day_slow)))))
					;the keys held, for the walk, and passed on, to the name
					((= (defq type (getf msg +ev_msg_type)) +ev_type_key_down)
						(defq key (getf msg +ev_msg_key_scode))
						;space held fires on, (guns-fire), and M a missile a press, for
						;a mouse that can not press both its buttons at once
						(unless (find key held)
							(push held key)
							(if (= key +sc_m) (fire :t)))
						(. *window* :event msg))
					((= type +ev_type_key_up)
						(defq key (getf msg +ev_msg_key_scode))
						(if (defq at (find key held)) (setq held (erase held at (inc at))))
						(. *window* :event msg))
					((= id +event_prev) (. music :move -1))
					((= id +event_next) (. music :move 1))
					((= id +event_music)
						(setq music_on (not (. music :title)))
						(if music_on (. music :start) (. music :stop))
						(music-show))
					;the pointer over the picture is where the body turns to, and
					;off it, none
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id))
							(= (getf msg +ev_msg_type) +ev_type_mouse))
						(bind '(w h) size)
						(setq stick (list (- (/ (n2d (* 2 (getf msg +ev_msg_mouse_rx))) (n2d w)) +double_1)
							(- +double_1 (/ (n2d (* 2 (getf msg +ev_msg_mouse_ry))) (n2d h)))))
						;the left button fires at the pointer as long as it is held,
						;the right a missile a click, the left held or not: a press,
						;its clicks counted, names its button, a move says by bits
						;what is held, its count 0, and one let go says 0
						(bind '(buttons clicks) (getf-> msg +ev_msg_mouse_buttons +ev_msg_mouse_count))
						(cond
							((or (= clicks 0) (= buttons 0)) (setq firing (bits? buttons +left_button)))
							((= buttons +left_button) (setq firing :t fire_asked :t))
							((= buttons +right_button) (fire :t)))
						(. *window* :event msg))
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id))
							(= (getf msg +ev_msg_type) +ev_type_exit))
						(setq stick :nil firing :nil)
						(. *window* :event msg))
					((. *window* :event msg))))
			(:t ;the timer, a frame a tick, if the last frame is not still out
				(defq start (pii-time))
				(next-frame)
				(defq took (- (pii-time) start))
				(. ladder :frame (* took (pace)) (get :took render))
				(setq due (max (+ due (max +timer_rate (* took (pace)))) (pii-time)))
				(mail-timeout (elem-get select +select_timer) (max 1 (- due (pii-time))) 0)
				(. render :tick)
				(when (>= (- (defq now (pii-time)) since) 1000000)
					(defq rate (/ (* frames 1000000) (- now since)) made (+ (reduce (# (if %1 (inc %0) %0)) had 0) (reduce (# (if %1 (inc %0) %0)) built 0))
						clock (n2i (day-clock day_at)))
					;fewer sub-frames for a fall are not the ladder's to count on
					(and (< smooth_most +sub_frames_most) (>= rate +rate_least) (. ladder :hold))
					(case (. ladder :fit rate)
						(:gpu (setq sub_frames (sub-frames-rung (. (. ladder :gpu) :rung))))
						(:cpu (effects-set)))
					(near-update)
					(jobs-idle)
					(. *status* :set_text (cat (str rate) " frames a second, "
							(pad (str (/ clock 60)) 2 "0") ":" (pad (str (% clock 60)) 2 "0") ", "
							(str (n2i (abs speed))) " m/s, " (. render :how) ", effects " (str (. (. ladder :cpu) :rung))
							(if (< made (const (* 2 +tiles +tiles))) (cat ", " (str made) " of " (str (const (* 2 +tiles +tiles))) " made") "")
							(sub-frames-status render (min sub_frames smooth_most))
							(if (defq song (. music :title)) (cat ", " song) "")))
					(setq frames 0 since now)
					(if jobs (. jobs :refresh 30000000))))))
	(config-save)
	(if step_sounds (each (const audio-remove-rpc) step_sounds))
	(if shot_sounds (each (const audio-remove-rpc) shot_sounds))
	(. rubble :close)
	(if crush_sounds (each (const audio-remove-rpc) crush_sounds))
	(each (# (if (num? %0) (audio-remove-rpc %0))) (list thud_sound launch_sound boom_sound))
	(if beam_sounds (each (const audio-remove-rpc) beam_sounds))
	(. music :stop)
	(if jobs (. jobs :close))
	(. render :close)
	(setq service :nil)
	(. *window* :close))
