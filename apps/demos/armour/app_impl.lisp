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
(import "lib/gpu/charge.inc")
(import "lib/gpu/fires.inc")
(import "lib/gpu/sparks.inc")
(import "lib/gpu/lights.inc")
(import "lib/math/random.inc")
(import "apps/media/jukebox/music.inc")
(import "service/audio/app.inc")
(import "lib/consts/numbers.inc")
(import "lib/consts/scodes.inc")
(import "./buildings.inc")
(import "./jobs.inc")
(import "./city_wreck.inc")
(import "./damage.inc")
(import "./trees.inc")
(import "./units.inc")
(import "./pilot.inc")
(import "./guns.inc")
(import "./gunner.inc")

;A walking machine in a city made from the name typed, its seed, city.inc:
;its blocks and roads a tile at a time by a farm of children, the nearest
;first, and the badlands round it, under the sky of a day that goes round,
;lib/gpu/day.inc, drawn by a (Render-tris), lib/gpu/render_farm.inc. You
;are in its cockpit: its legs walk where the arrow keys say, or the
;autopilot's, and its body turns from the hip to face where the pointer
;is, slowly, as a heavy machine does. docs/apps/armour.md

(enums +event +event_size
	(enum name walk mode prev music next day))

;a bolt or a missile in flight, lib/gpu/bolts.inc: where it is, how
;fast, when it was launched, turn 1 or -1 the way it spins, its gun's,
;where it is sent and from where, how fast then and how long it takes,
;(arc-to), what it was aimed at, missile :t if one, a machine's, its
;unit and its gun, its trail, and fuse :t if it goes off where it was
;sent, as one at a machine does, else only on what it meets, (bolts-fly)
(enums +bolt 0
	(enum at vel born turn to from vel0 took best missile foe trail fuse))
;a shot of the walker's in the air, (shot-out): the building it was
;sent at, where it lands, how far it reaches and when it lands; one that
;landed on a building before its sub-objects came, (hit-at): their job,
;where, quiet if a crash's, and how far it reaches; and those that came,
;(tree-come): their job and what came, then the tree read of it
(enums +shot 0
	(enum id to reaches until))
(enums +landed 0
	(enum k to quiet reaches))
(enums +come 0
	(enum k got))
;a block near, of nears: how many of its buildings are still to come,
;and those come, each its number in the block, its box, lo hi, and its id
(enums +near_block 0
	(enum left objects))
(enums +near_object 0
	(enum n lo hi id))
;a tile of the trees: its draws, its box, lo hi, its bufs, of each of
;its shapes, and is it changed, its meshes to be made again; a buf: its
;shape's key, its instances and their mesh
(enums +tree_tile 0
	(enum draws lo hi bufs changed))
(enums +tree_buf 0
	(enum key insts mesh))
;where the walker was left, (place-now), in thousandths: where it is,
;the ways its legs and body face, how far up it looks, and the junction
;it walks to
(enums +where 0
	(enum x z legs body pitch i j))

;the timer is last, what is first in the list is what is read first, and
;a frame can take longer than a tick
(enums +select 0
	(enum main tip task reply way_task way_reply music music_song music_tick timer))

;the frame's sizes, the min and max buttons
(defq +sizes ''((854 480) (1366 768) (1706 960)) +small ''(854 480)
	;a share of the CPU's rungs, cpu_rungs
	+rung_third (n2d 0.35))

(defq +timer_rate (/ 1000000 60)
	;how many times what this task took over a frame till the next, so it
	;has a quarter of its node at most, all it needs when the GPU draws the
	;frames, the GUI's and the GPU's child's turns the ones it gives way for
	+pace 4 +pace_gpu 1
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
	+step_files ''("media/sounds/mechs/step_1.wav" "media/sounds/mechs/step_2.wav") +step_lead (n2d 0.44) +step_loud (n2d 0.8) +step_pan (n2d 0.157)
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
	;light, the near and close ones' middles so far of their size ahead;
	;none with the light this low, or by the nodes
	sun_files (list (cat *app_root* "building_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	+sun_texels 4096 +sun_size (n2d 2000) +sun_deep (n2d 3000)
	+near_texels 4096 +near_size (n2d 400) +near_deep (n2d 1200) +near_ahead (n2d 0.3)
	+close_texels 4096 +close_size (n2d 120) +close_deep (n2d 600) +close_ahead (n2d 0.25)
	+sun_low (n2d 0.08)
	;how many of a map's pixels deep a face may be under its own, so it is
	;not in its own shade
	+bias_texels +double_1/4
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
	sun_drawn :nil sun_way :nil sun_blank :nil sun_turn 0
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
	tree_shots (list) trees_asked (list) trees_come (list) shots_out (list) broken (list) tiles_out (Fmap 11)
	;the mechs and tanks, units.inc, their shaders, as seen and in the
	;light's maps, the first number of their meshes, and who there is, each
	;a kind, its design and how many, squads of the scouts; one comes out of
	;sight, no nearer the walker than +unit_nearest, about +unit_by off, and
	;rather ahead than behind
	units :nil unit_files (list (cat *app_root* "mech_vertex.shader") (cat *app_root* "mech_lit.shader"))
	unit_sun_files (list (cat *app_root* "mech_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	+unit_meshes 30000000 +unit_crowd ''((:mech 0 3) (:mech 1 2) (:mech 2 1) (:tank 3 14)) +unit_clear (n2d 200) +unit_nearest (n2d 125) +unit_by (n2d 200) +unit_behind (n2d 90)
	;how bright a mech's beam is as it looks about, and held on the walker,
	;and how far it reaches, by its design; and how much of all that, and
	;of the walker's own light, there is by day, all of it by night, or
	;they drown the sun and the shade
	+beacon_day +double_1/10 +beacon_bright (n2d 2.5) +beacon_held (n2d 1.5) *beacon_reach* (map (const n2d) '(10 15 20))
	;the walker's own light, which reaches furthest and is always one of
	;those drawn, how bright, white, how fast it turns, and where it is
	;from the eye
	+own_reach (n2d 60) +own_bright (n2d 1.5) +own_colour (doubles +double_1 +double_1 +double_1) +own_spin (n2d 7.5) +own_lamp (doubles +double_0 +double_2 +double_0)
	;a mech's beam as it looks about, amber, and with the walker seen the
	;colour of its paint, (unit-hue)
	+scan_colour (doubles +double_1 +double_1/2 (n2d 0.08))
	;how near a brawler's foot it fells a tree; how near a machine is
	;always posed, and how far off at all; how far off a foot coming down
	;is half as loud, by its design, how loud, and how much of what is
	;round it it crushes
	+unit_fells +double_4 +unit_near (n2d 130) +unit_far (n2d 900) *unit_carry* (map (const n2d) '(22 45 90)) +unit_steps (n2d 0.2) +unit_crush (n2d 1.6)
	;their pilots; how high on the walker they see it, and how near it what
	;a look meets may be; how far off a bolt's hit, a missile's and the
	;walker's own crashing give it away; the farm their ways are found by
	pilots :nil way_jobs :nil +seen_high +double_7 +seen_near +double_7 +bolt_told (n2d 150) +missile_told (n2d 350) +crash_told (n2d 250)
	;the sparks of one hit, lib/gpu/sparks.inc, what pulls them down and
	;the least pixels one is across, and the meshes of them; how many
	;shards and sparks a bolt throws, sparks alone, a missile, shards
	;alone, so each is told from the other, a piece of one blown up, and
	;one blown up, and how big each design goes up; what a missile takes
	;off one it hits, in bolts; how far off a hit on metal is heard, and
	;one blown up; and the showers of the machines' own metal, (tone
	;particles), one a paint
	unit_shards (list)
	sparks :nil +sparks_files `'(,+particle_reversed_vertex "lib/gpu/shaders/spark_lit.shader") +mesh_shard 7 +mesh_streak 8 +spark_fall (doubles +double_0 (n2d -14) +double_0) +spark_pixels +double_2
	+sparks_small +double_1/2 +sparks_bolt ''(0 12) +sparks_hit ''(16 0) +bit_shards 10 +sparks_burst ''(60 80) glass_most 10 +glass_tone (doubles (n2d 0.55) (n2d 0.66) (n2d 0.72)) +glass_area (n2d 0.6) +glass_scale +double_1/5 *unit_boom* (map (const n2d) '(0.6 0.9 1.4 1.2)) +missile_power (n2d 33) +clang_heard (n2d 110) +burst_heard (n2d 300)
	clang_sounds :nil burst_sounds :nil +clang_files ''("media/sounds/explosions/small_1.wav" "media/sounds/explosions/small_2.wav" "media/sounds/explosions/small_3.wav"
		"media/sounds/explosions/small_4.wav" "media/sounds/explosions/small_5.wav")
	+burst_files ''("media/sounds/explosions/big_1.wav" "media/sounds/explosions/big_2.wav" "media/sounds/explosions/big_3.wav")
	;one hurt past this is on fire as well, how big, by its design, and
	;how long that lasts if it does
	+hurt_burns (n2d 0.65) *unit_flame* (map (const n2d) '(1.4 2.0 3.0 2.4)) +unit_burns (n2d 600)
	;one hurt past this smokes, puffs a second at most, so big; those blown
	;up to come again, (at kind design squad), and how long after; how many
	;have been
	+hurt_smokes (n2d 0.4) +hurt_rate (n2d 9) +hurt_puff (n2d 1.1) units_again (list) +unit_again (n2d 20) units_down 0
	;a tank's tracks, how loud at most, how far off half as loud, and how
	;often that is said
	track_sound :nil +track_file "media/sounds/engines/tank_tracks.wav" +track_loud (n2d 0.9) +track_heard (n2d 60) +track_every (n2d 0.08) +track_least (n2d 0.02)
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
	;the junctions the autopilot came by last, as many as it keeps; what a
	;way is worth to it: less for each block its end is from the nearest
	;machine, more for each building standing there, at most so many, less
	;if it was there lately, and a little of chance
	auto_been (list) +been_most 10 +way_machine (n2d 1.0) +way_building (n2d 0.15) +way_buildings 8 +way_been (n2d 1.5) +way_chance +double_1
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
	smooth_most +sub_frames_most smooth_at 0 +smooth_slow 15000 +smooth_wait 80000 +smooth_back 500000
	sub_frames 1 ladder :nil +rate_least 28 +rate_most 50
	;the CPU's rungs, the effects only, never the battle, each (dust shards
	;near tidy): the share of the dust's specks, the most shards a pane
	;bursts into, how near debris at rest out of view is let go of, a
	;share of the furthest, and how many at most a frame; rung 0 all of them, the last
	;the least, a slow machine's, to be tuned
	cpu_rungs (list (list +double_1 10 +double_1 4) (list (const (n2d 0.65)) 6 (const (n2d 0.75)) 4)
		(list +rung_third 3 +double_1/2 8) (list +double_1/5 1 +rung_third 8))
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
	;the bolts and missiles in flight, each a +bolt; a bolt's mesh, its
	;sides, how fast, long and wide one is, how many pixels at least, how
	;fast it spins, radians a second, its colour and light; which gun fires
	;next and where the guns are, right and down from the eye; a missile's
	;the same, faster beyond how far, and how fast it falls, so its arc is
	;seen; and how far its blast reaches, what it breaks half of, wreck.inc
	;the left button held fires on, a bolt so often at most, one clicked
	;quicker than a frame still one; when the last went
	;a missile's trail, specks so far apart behind it, so big, as wide for
	;its missile's width as Trench's, and lasting so long, the most a frame; and its fire as it goes off, specks flung out,
	;how many, how far out they begin, how fast, big and long lasting, the
	;colours, and its smoke, so big
	;the flashes lighting what is round, (at born life bright)
	;the dust a part blasted out of being leaves, lib/gpu/particles.inc,
	;specks, the one draw: its mesh, shaders, how long a speck lasts, how
	;many a metre of the part, at least, how fast they are thrown out at
	;most, how big, how little gravity pulls them and the least pixels one
	;is across
	dust :nil +mesh_dust 2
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
	;how much of what is behind a speck of dust it hides at its middle when
	;new, and how far in from its edge it fades, puff_lit.shader
	+dust_thick (n2d 0.6) +dust_soft (n2d 0.4)
	;a canopy's specks are clumps of leaves, not dust: thrown less hard,
	;up only half as hard as out, and falling
	+leaf_fall (doubles +double_0 (n2d -3) +double_0) +leaf_throw (n2d 1.75)
	bolts (list) +mesh_bolt 4 +bolt_sides 4 +bolt_speed (n2d 400) +bolt_long +double_8 +bolt_wide (n2d 0.4) +bolt_pixels (n2d 2.5)
	+bolt_spin (n2d 25) +bolt_colour (doubles (n2d 0.3) (n2d 0.6) +double_1) +bolt_bright (n2d 2.5)
	gun 1 +gun_out (n2d 2.5) +gun_down +double_2 +left_button 1 +right_button 3
	firing :nil fire_asked :nil
	;the autopilot's gunner, full auto's; how high the buildings it brings
	;down are aimed at, the tangent at most, how far round of ahead it looks
	;for one, and how many ways it tries
	gunner (Gunner) +raze_up (n2d 0.2) +raze_round (n2d 0.75) +raze_tries 6 +land_ahead (n2d 200) +ready_time 2000
	;the charges of its bolts and its missiles, lib/gpu/charge.inc: a shot
	;takes half what one does in Trench, a 33rd of the bolts' and nearly a
	;sixth of the missiles', how soon the next may go, how long after the
	;last it begins to come back and how fast; their gauges' mesh, and how
	;far in front of the eye they are, all else further
	bolt_charge (Charge (const (n2d 0.03)) (const (n2d 0.14)) +double_1/4 (const (n2d 0.35)))
	missile_charge (Charge (const (n2d 0.17)) +double_1/4 +double_1/2 (const (n2d 0.08))) +mesh_bar 9 +bar_at (n2d 1.2)
	+mesh_missile 5 +mesh_glow 10 +mesh_exhaust 11 +missile_speed (n2d 110) +missile_far (n2d 200) +missile_fall (doubles +double_0 (n2d -40) +double_0) +missile_long +double_4 +missile_wide +double_1 +missile_spin +double_9
	+missile_colour (doubles +double_1 (n2d 0.55) (n2d 0.15)) +missile_bright +double_5 +missile_reach (n2d 18)
	;what the machines fire: their bolts red, their missiles green, how
	;bright, and how loud theirs is heard how far off; their missiles'
	;exhaust is as the walker's
	;their bolts are longer and slower than the walker's, to be seen as
	;they come, as wide as their barrels, guns.inc, and never thinner
	;than so many pixels
	+foe_speed (n2d 180) +foe_long (n2d 16) +foe_pixels +double_2
	;how far off their misses are seen to spark
	+foe_seen (n2d 250)
	+foe_colour (doubles +double_1 (n2d 0.14) (n2d 0.08)) +foe_missile (doubles (n2d 0.2) +double_1 (n2d 0.25)) +foe_heard (n2d 130) +foe_loud (n2d 0.6)
	;what their bolts sound like, one of these at random, never the
	;walker's own: the two Trench's turrets have had, its zap and a lower laser
	foe_sounds :nil +foe_files ''("media/sounds/weapons/zap.wav" "media/sounds/weapons/laser_low.wav")
	;the walker's armour, in bolts of its own, how long unhit it begins to
	;mend and how fast; how wide it is hit; how a hit jolts the view, and
	;how loud it is; how
	;often it has fallen, and how near a machine it is not stood again
	+armour_full (n2d 150) armour +armour_full +armour_rest +double_6 +armour_mend +double_4 +walker_out (n2d 1.7) +walker_over (n2d 1.2)
	struck_at +double_-10 struck_by +double_0 +struck_jolt (n2d 0.006) +struck_for (n2d 0.25) +struck_loud +double_1/2 falls 0 +fall_clear (n2d 250)
	;does it fall with its armour gone, or only stand there with none till
	;it mends
	walker_mortal :nil
	trail :nil flare :nil +trail_life (n2d 0.35) +trail_apart (n2d 0.45) +trail_size (n2d 0.375) +trail_specks 24 +trail_hide +double_1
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
	;the buildings crashing, sections of the one collapse, (rubble-play),
	;each from a place in it at random, one played through and the next
	;begun as it dies away so long as what falls crashes onto what it
	;meets, (building-crash): its file, how many seconds it is and how much
	;as loud it is played; a section +crash_short long, and as much more as
	;+crash_long and up to +crash_longer more of the share of +crash_many
	;that crashed, so the sound dies as what falls lands, risen over
	;+crash_rise and dying away over +crash_die, or half the section if
	;shorter, as loud as +crash_loud less up to +crash_softer; the thud of
	;the walker first meeting a building whole, not yet broken, once it has
	;met nothing for +thud_after seconds, as loud as +thud_loud, all of it;
	;and the crunch of the rubble a foot comes down on, one of +crush_files
	;at random, as loud as +crush_loud and +crush_more for each thing
	;crushed, to +crush_most, from the foot's side, +step_pan
	rubble :nil +rubble_file "media/sounds/impacts/collapse.wav" +rubble_long (n2d 4.6) +rubble_loud (n2d 0.495)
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
	;to a side, of 1, either is panned at most, and the guns, each its own
	;side
	+bolt_heard (n2d 120) +missile_heard (n2d 250) +hit_pan (n2d 0.78) +gun_pan (n2d -0.235)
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
								(defq n (* count +inst_size))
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
					(push members (list b (elem-get got +near_block_objects)))))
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
	(enum-bind +tree_tile tile bufs)
	(elem-set tile +tree_tile_draws (map (lambda (buf)
			(enum-bind +tree_buf buf key insts mesh)
			(if mesh (. render :unmesh mesh))
			(defq id leaf_next)
			(setq leaf_next (inc leaf_next))
			(. render :mesh id insts (first leaf_files))
			(elem-set buf +tree_buf_mesh id)
			(list (leaf-mesh key) id))
		bufs))
	(elem-set tile +tree_tile_changed :nil))

(defun trees-set ()
	;the city's trees, the last's let go of, each tile's shapes' instances
	;one mesh each, each tree planted in the wreck, standing till felled
	(each (lambda (tile) (enum-bind +tree_tile tile bufs) (each (# (. render :unmesh (elem-get %0 +tree_buf_mesh))) bufs)) tree_tiles)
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
					(. wreck :plant n parts)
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
					(defq insts (elem-get (some (# (if (eql (elem-get %0 +tree_buf_key) key) %0)) (elem-get tile +tree_tile_bufs)) +tree_buf_insts)
						o (* at +inst_size))
					(cond
						((= (!) 0) (elem-set insts (+ o +inst_sy) +stump_size))
						(:t (elem-set insts (+ o +inst_sx) +float_0) (elem-set insts (+ o +inst_sy) +float_0) (elem-set insts (+ o +inst_sz) +float_0))))
				parts)
			(elem-set tile +tree_tile_changed :t))
		(. wreck :felled))
	(each (lambda (tile) (if (elem-get tile +tree_tile_changed) (tree-meshes tile))) tree_tiles)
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
	;come, they are those drawn; those of blocks far off let go, once all
	;asked for of one have come, or it would be asked for again and have two
	;of each
	(bind '(bi0 bj0 bi1 bj1) (defq want (near-want +object_near)))
	(bind '(ai0 aj0 ai1 aj1) (near-want +object_ahead))
	(defq asks (list) all :t)
	(each! (lambda (got)
			(defq b (!) bi (% b +blocks) bj (/ b +blocks))
			(and (<= ai0 bi ai1) (<= aj0 bj aj1)
				(cond
					((and got (= (elem-get got +near_block_left) 0)))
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
			(when (and got (= (elem-get got +near_block_left) 0) (or (< bi (- bi0 +object_keep)) (> bi (+ bi1 +object_keep)) (< bj (- bj0 +object_keep)) (> bj (+ bj1 +object_keep))))
				(each (lambda (object) (enum-bind +near_object object n id) (object-forget b n) (. wreck :unwhole id))
					(elem-get got +near_block_objects))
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
		(elem-set got +near_block_left (dec (elem-get got +near_block_left)))
		(unless (broken? b n)
			(defq id (elem-get (parts-ids plan b) n) lo :nil hi :nil)
			(each (lambda ((x0 z0 x1 z1 & y1 &ignore))
					(setq lo (if lo (doubles (min (first lo) x0) (neg +wave_high) (min (third lo) z0)) (doubles x0 (neg +wave_high) z0))
						hi (if hi (doubles (max (first hi) x1) (max (second hi) y1) (max (third hi) z1)) (doubles x1 y1 z1))))
				(filter (# (= (elem-get %0 +box_id) id)) (city-masses plan (% b +blocks) (/ b +blocks))))
			(bind '(keys counts insts sheets) (tree-load (string-stream data)))
			(leaf-sheets sheets)
			(. object_leaves :insert (object-key b n) (list keys counts insts))
			(. wreck :whole id b n (filter (# (= (elem-get %0 +box_id) id)) (city-masses plan (% b +blocks) (/ b +blocks))))
			(push (elem-get got +near_block_objects) (list n lo hi id)))
		(if (= (elem-get got +near_block_left) 0) (near-update))))

(defun tile-ask (t)
	; (tile-ask t) -> str
	;the job of tile t's buildings as seen far off, but those broken
	(defq gone (map (const first) (filter (lambda ((& b &))
			(and (= (/ (% b +blocks) +tile_blocks) (% t +tiles)) (= (/ (/ b +blocks) +tile_blocks) (/ t +tiles))))
		broken)))
	(cat (setf-> (str-alloc +city_job_size) (+city_job_seed seed) (+city_job_num (+ +build_job t)))
		(if (nempty? gone) (doubles-str (apply (const doubles) gone)) "")))

(defun block-masses (b)
	; (block-masses b) -> (masses ids)
	;block b's masses and its buildings' numbers, (parts-ids), kept
	(unless (defq got (. block_masses :find b))
		(. block_masses :insert b (setq got (list (city-masses plan (% b +blocks) (/ b +blocks)) (parts-ids plan b)))))
	got)

(defun way-worth (i j)
	; (way-worth i j) -> double
	;what walking to a junction is worth to the autopilot: how near the
	;nearest machine is to it, how many buildings stand round it, and
	;whether it was there lately
	(defq x (line-at i) z (line-at j) near :nil stand 0)
	(if units (. units :each (lambda (u)
		(defq dx (- (get :x u) x) dz (- (get :z u) z) far (sqrt (+ (* dx dx) (* dz dz))))
		(if (or (not near) (< far near)) (setq near far)))))
	(each (lambda ((bi bj))
			(each (# (unless (. wreck :live? %0) (++ stand))) (second (block-masses (+ bi (* bj +blocks))))))
		(list (list i j) (list (dec i) j) (list i (dec j)) (list (dec i) (dec j))))
	(- (+ (* +way_building (n2d (min +way_buildings stand))) (* +way_chance (rnd-unit)))
		(if near (* +way_machine (/ near +block)) +double_0)
		(if (find (+ i (* j (inc +blocks))) auto_been) +way_been +double_0)))

(defun auto-next ()
	; (auto-next)
	;the junction the autopilot walks to next from the one it is at, the
	;one worth the most, (way-worth), but not back unless there is no other,
	;never onto the city's edge
	(bind '(i j) auto_to)
	(defq ways (filter (lambda ((di dj))
			(defq ni (+ i di) nj (+ j dj))
			(and (< 0 ni +blocks) (< 0 nj +blocks)
				(nand auto_from (= ni (first auto_from)) (= nj (second auto_from)))))
		'((1 0) (-1 0) (0 1) (0 -1))))
	(if (empty? ways) (setq ways (list (list (- (first auto_from) i) (- (second auto_from) j)))))
	(defq best :nil di 0 dj 0)
	(each (lambda ((wi wj))
			(defq worth (way-worth (+ i wi) (+ j wj)))
			(if (or (not best) (> worth best)) (setq best worth di wi dj wj)))
		ways)
	(push auto_been (+ i (* j (inc +blocks))))
	(if (> (length auto_been) +been_most) (setq auto_been (rest auto_been)))
	(setq auto_from auto_to auto_to (list (+ i di) (+ j dj))))

(defun start-junction ()
	; (start-junction) -> (i j)
	;the junction the walker starts at, near the middle of the seed's
	(bind '(a b) (rnd-picks (+ seed 1) 2))
	(list (+ (/ +blocks 4) (n2i (* a (const (n2d (/ +blocks 2)))))) (+ (/ +blocks 4) (n2i (* b (const (n2d (/ +blocks 2))))))))

(defun place-start (&optional at)
	; (place-start [at])
	;the walker at a junction, (i j), or one near the middle of the
	;seed's, still, facing the way it walks first
	(bind '(i j) (ifn at (start-junction)))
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
		(setq dust_specks (* +dust_specks share) dust_least (max 1 (n2i (* (const (n2d +dust_least)) share))) glass_most shards)
		(if wreck (. wreck :effects near most))))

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
		;and the shapes of its buildings' own, with their meshes, and all its
		;rubble's
		(. leaf_meshes :each (lambda (& id) (. render :unmesh id)))
		(setq object_leaves (Fmap 101) leaf_meshes (Fmap 101) *leaf_shapes* (Fmap 101)
			*leaf_corners* (Fmap 11))
		(. wreck :unmesh)
		(if bad_had (. render :unmesh (+ city_ids (* +tiles +tiles)))))
	(setq city_ids (if city_ids (+ city_ids +city_meshes) +mesh_city))
	(setq name new_name seed (rnd-name-seed name) plan (city-plan seed) block_masses (Fmap 101)
		city_pic (city-map) waves (apply (const doubles) (elem-get plan +plan_waves)))
	;the wreck of this plan, so made after it
	(setq wreck (City-wreck plan render box_files wreck_ids (first leaf_files) (const leaf-mesh)) wreck_ids (+ wreck_ids +wreck_meshes))
	;its rubble kept in view as far as the buildings round are drawn in
	;full, the middle of the blocks +object_near either way, a block and
	;a half
	(. wreck :sweep (const (* (+ (n2d +object_near) +double_1/2) +block)))
	(setq damage (Damage))
	(. fires :clear)
	(effects-set)
	(trees-set)
	(setq
		had (map! (const (lambda () :nil)) '() 0 (* +tiles +tiles)) built (cat had) bad_had :nil
		nears (map! (const (lambda () :nil)) '() 0 (* +blocks +blocks)) near_shown :nil
		tree_shots (list) trees_asked (list) trees_come (list) shots_out (list) broken (list) tiles_out (Fmap 11))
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
				(sfx-play (elem-get step_sounds (logand (inc next) 1)) :pan (if (odd? next) (neg +step_pan) +step_pan) :volume +step_loud)))))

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
		((and (eql mode :auto) (not (. gunner :on?)))
			(setq to_yaw (angle-near (- (+ legs (* (const (n2d 0.6)) (sin (* seconds (const (n2d 0.21)))))) body))
				to_pitch (- (* (const (n2d -0.06)) (+ +double_1 (sin (* seconds (const (n2d 0.13)))))) pitch)))
		((defq stick (if (eql mode :auto) (. gunner :stick) stick))
			(defq spread_x (view-spread +spread_y (first size) (second size))
				out (# (defq a (abs %0)) (if (> a +stick_dead) (* (if (< %0 +double_0) +double_-1 +double_1) (/ (- a +stick_dead) (const (- +double_1 +stick_dead)))) +double_0)))
			(setq to_yaw (atan2 (* (out (first stick)) spread_x) +double_1) to_pitch (atan2 (* (out (second stick)) +spread_y) +double_1))))
	(defq most (* +body_turn dt))
	(setq body (angle-near (+ body (max (neg most) (min most (* to_yaw +body_follow dt)))))
		pitch (max +look_down (min +look_up (+ pitch (max (neg most) (min most (* to_pitch +body_follow dt)))))))
	;turned too far from the legs by the arrow keys, the body held and the
	;legs stepping round to follow; the autopilot's keep to its way, and the
	;body turns any way round over them
	(defq twist (angle-near (- body legs)))
	(when (and (eql mode :manual) (> (abs twist) +twist_most))
		(defq over (if (> twist +double_0) (- twist +twist_most) (+ twist +twist_most)))
		(setq body (angle-near (- body over)))
		(setq legs (angle-near (+ legs (* (if (> twist +double_0) +leg_turn (neg +leg_turn)) dt))))))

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
	;broken, in the wide one as it is far off; only those in the map,
	;(sun-box?)
	(defq vals (list (list 'sun_lens lens) (list 'hole hole))
		out (. wreck :draws (list (list 'sun_lens lens)) '() '() leaf_sun_files box_sun_files (# (sun-box? lens %0 %1)) (not near)))
	(each (lambda (got)
			(when got
				(bind '(lo hi) (city-buildings-box (!)))
				(if (sun-box? lens lo hi) (push out (list got vals '() '() sun_files)))))
		built)
	(if near (setq out (cat out (leaf-draws (list (list 'sun_lens lens)) '() '() leaf_sun_files :nil :nil lens))))
	(cat out (tree-draws (list (list 'sun_lens lens)) '() '() leaf_sun_files :nil :nil lens)
		(if near (. units :draws (list (list 'sun_lens lens)) '() '() unit_sun_files) '())))

(defun sun-passes (eye forward hole)
	; (sun-passes eye forward hole) -> passes
	;the light's three maps as passes before the frame, by the light's way
	;held, +sun_turned, each of the faces turned from the light only, so a
	;face lit is never in its own shade and the bias, +bias_texels, is as
	;little as can be, a shade starting at the foot of what throws it: the wide one of the far boxes alone, the near
	;objects' own shapes, cheap, the near and close ones of them where they
	;are and the far boxes round them. The close one is drawn every frame,
	;the near one every other and the wide one every fourth, between the
	;near ones, each read by the view it was last drawn by, so what stands
	;has its shade exactly where it is and only what moves far off has it a
	;frame or three late. None if the light is low or the frames are not
	;the GPU's, sun_drawn :nil
	(cond
		((nand (sun-on-gpu?) (> (second sun) +sun_low))
			(setq sun_drawn :nil) '())
		(:t (if (or (not sun_way) (< (nums-dot sun sun_way) +sun_turned)) (setq sun_way (cat sun)))
			(setq sun_turn (inc sun_turn))
			(defq level (vec-norm (doubles (first forward) +double_0 (third forward)))
				due_wide (or (not sun_drawn) (= (logand sun_turn 3) 1)) due_near (or (not sun_drawn) (= (logand sun_turn 1) 0))
				wide (if due_wide (sun-lens eye sun_way +sun_size +sun_deep +sun_texels) (first sun_drawn))
				near (if due_near (sun-lens (nums-add eye (nums-scale level (* +near_size +near_ahead))) sun_way +near_size +near_deep +near_texels)
					(second sun_drawn))
				close (sun-lens (nums-add eye (nums-scale level (* +close_size +close_ahead))) sun_way +close_size +close_deep +close_texels))
			(setq sun_drawn (list wide near close))
			(cat (if due_wide (list (list "sun" +sun_texels +sun_texels :front (sun-casts wide (const (doubles +double_1 +double_1 +double_0 +double_0)) :nil))) '())
				(if due_near (list (list "near" +near_texels +near_texels :front (sun-casts near hole :t))) '())
				(list (list "close" +close_texels +close_texels :front (sun-casts close hole :t)))))))

(defun far-aim (eye way far)
	; (far-aim eye way far) -> :nil | (along (b n id))
	;the first building not broken a way from the eye meets before far,
	;of the masses of the blocks it passes over, so one far off, not an
	;object of the world, is hit as one near is, by the same boxes,
	;(. wreck :whole_boxes)
	(defq best :nil seen (list) s +double_0)
	(while (and (< s far) (or (not best) (< s (+ (first best) +block))))
		(defq x (+ (first eye) (* (first way) s)) z (+ (third eye) (* (third way) s))
			bi (n2i (floor (/ (+ x +city_half) +block))) bj (n2i (floor (/ (+ z +city_half) +block))) b (+ bi (* bj +blocks)))
		(when (and (< -1 bi +blocks) (< -1 bj +blocks) (not (find b seen)))
			(push seen b)
			(bind '(ms ids) (block-masses b))
			(each (lambda (m)
					(defq id (elem-get m +box_id))
					(unless (. wreck :live? id)
						(each (lambda ((mid half turn &ignore))
								(if (defq a (wreck-turned-aim eye way mid turn half (if best (first best) far)))
									(setq best (list a (list b (find id ids) id)))))
							(. wreck :whole_boxes m))))
				ms))
		(setq s (+ s +aim_step)))
	best)

(defun aim-at (eye way &optional past far)
	; (aim-at eye way [past far]) -> :nil | (along whole)
	;how far along a way from the eye the first object of the world it
	;meets is, and if a building whole, (b n id), (. wreck :aim), or one
	;not an object of the world, far off, (far-aim), or the ground itself
	;if that is nearer, found again where it was last thought to be, as it
	;rises and falls, (city-height); past the small in the air if asked, and no further than
	;far, +aim_far if not given
	(setd far +aim_far)
	(defq hit (. wreck :aim eye way far past) down (neg (second way)) whole (far-aim eye way (if hit (first hit) far)))
	(if whole (setq hit whole))
	(when (> down +double_0)
		(defq along (/ (- (second eye) (city-height plan (first eye) (third eye))) down))
		(times 3 (setq along (/ (- (second eye) (city-height plan (+ (first eye) (* (first way) along))
			(+ (third eye) (* (third way) along)))) down)))
		(and (< along far) (or (not hit) (< along (first hit))) (setq hit (list along :nil))))
	hit)

(defun walker-seen? (from to)
	; (walker-seen? from to) -> :t | :nil
	;is there nothing between a machine's eye and the walker, but what is
	;small in the air, (aim-at)
	(defq way (nums-sub to from) far (vec-length way) hit (aim-at from (nums-scale way (/ +double_1 (max +double_1 far))) :t))
	(or (not hit) (>= (first hit) (- far +seen_near))))

(defun posts-near (x z r)
	; (posts-near x z r) -> ((x z) ...)
	;where the trunks of the trees and the lamps' posts standing about a
	;place on the ground are, (. wreck :posts)
	(. wreck :posts (doubles x (+ (city-height plan x z) +double_2) z) r))

(defun aim-way ()
	; (aim-way) -> doubles
	;the way from the eye a shot is aimed along, one long ahead: through the
	;pointer, or the view's middle if it is off the picture; in full auto
	;where its gunner has it
	(bind '(across up) (cond ((eql mode :auto) (. gunner :stick)) (stick) ((list +double_0 +double_0))))
	(nums-add aim_way (nums-add (nums-scale aim_right (* across aim_wide)) (nums-scale aim_up (* up +spread_y)))))

(defun tree-ask (k)
	;a building's sub-objects asked of the farm, if not yet, (tree-come)
	(unless (or (find k trees_asked) (some (# (= (first %0) k)) trees_come))
		(push trees_asked k)
		(jobs-open)
		(. jobs :add (list (setf-> (str-alloc +city_job_size) (+city_job_seed seed) (+city_job_num k))))
		(jobs-order)))

(defun shot-out (to best reaches until)
	; (shot-out to best reaches until)
	;a shot of the walker's sent at a building, one whole, best, or one that
	;is live, :nil, there at a time: what it will break made ready while it
	;flies, (trees-open), so it is all there as it lands
	(bind '(b n id) (ifn best '(:nil :nil :nil)))
	(and best (not (. wreck :live? id)) (tree-ask (+ +tree_job (* b +tree_block) n)))
	(push shots_out (list id to reaches until)))

(defun fire (&optional missile)
	;a bolt, or a missile, from the next gun, at what is under the pointer,
	;or the view's middle if it is off the picture, as far as a shot
	;reaches, a missile's aim past the small in the air, which will be gone
	;from there as it comes, or at a machine met before that, sent to where
	;that will be as the shot gets there, (lead-at), and so for the one the
	;autopilot's gunner is on, if its sight is a little off it; none while
	;the walk is held, its clock stopped, nor till its charge has enough
	(defq seconds (/ (n2d (- (pii-time) began)) +second) charge (if missile missile_charge bolt_charge))
	(when (and walking aim_eye (. charge :ready? seconds))
		(. charge :spend seconds)
		(defq way (vec-norm (aim-way))
			hit (aim-at aim_eye way missile) mark (. units :aim aim_eye way (if hit (first hit) +aim_far)))
		(when (and (not mark) (eql mode :auto) (defq unit (get :unit gunner)))
			(defq along (nums-dot (nums-sub (. unit :eye) aim_eye) way))
			(if (< +double_0 along (if hit (first hit) +aim_far)) (setq mark (list along unit))))
		(defq hit (if mark (list (first mark) :nil) hit)
			to (nums-add aim_eye (nums-scale way (if hit (first hit) +aim_far)))
			from (nums-sub (nums-add aim_eye (nums-scale aim_right (* (n2d gun) +gun_out))) (nums-scale aim_up +gun_down)))
		(if mark (setq to (lead-at to (. (second mark) :going) from (if missile +missile_speed +bolt_speed) (if missile +missile_far))))
		(setq gun (neg gun))
		(bind '(vel took) (if missile (arc-to from to +missile_speed +missile_fall +missile_far) (arc-to from to +bolt_speed)))
		;a bolt at a machine goes on past it, to what is behind, if it has
		;gone from there
		(when (and mark (not missile))
			(defq on (nums-scale vel (/ +double_1 +bolt_speed)))
			(setq hit (aim-at from on) took (/ (if hit (first hit) +aim_far) +bolt_speed) to (nums-add from (nums-scale vel took))))
		(push bolts (list from vel seconds (n2d gun) to from vel took (if hit (second hit)) missile :nil +double_0 (and mark missile :t)))
		(and hit (not mark) (shot-out to (second hit) (if missile +missile_reach) (+ seconds took)))
		(cond
			(missile (sfx-play launch_sound :pan (* (n2d gun) +gun_pan)))
			((sfx-play (elem-get beam_sounds (random (length beam_sounds))) :pan (* (n2d gun) +gun_pan) :volume (const (n2d 0.6)))))))

(defun dust-seen? (at big spread)
	; (dust-seen? at big spread) -> :t | :nil
	;may a puff at a place, of what was so big, be seen: in the walker's
	;view across, spread its either side at a distance of 1, or near it
	(defq dx (- (first at) wx) dz (- (third at) wz) sx (sin body) cz (neg (cos body)) ahead (+ (* dx sx) (* dz cz))
		edge (+ big +dust_edge))
	(and (> ahead (neg edge))
		(<= (abs (- (* dx cz) (* dz sx))) (+ (* (abs ahead) spread) edge))))

(defun leaf-throw ()
	; (leaf-throw) -> doubles
	;how a speck of leaves is thrown, its own way, up only half as hard
	(defq w (nums-scale (rnd-way) (* +leaf_throw (rnd-unit))))
	(if (> (second w) +double_0) (elem-set w 1 (* (second w) +double_1/2)))
	w)

(defun dust-light (sun daylight above)
	; (dust-light sun daylight above) -> doubles
	;the day's light on dust as a building has it, the sun's where it is up
	;and the sky's, the same all over a frame, puff_lit.shader's light
	(defq grey (nums-add (nums-scale (const (doubles (n2d 0.6) (n2d 0.6) (n2d 0.6))) (nums-dot above (const (doubles (n2d 0.3) (n2d 0.59) (n2d 0.11)))))
		(nums-scale above (const (n2d 0.4)))))
	(nums-add (nums-add (nums-scale daylight (* (const (n2d 1.2)) (max (second sun) +double_0))) (nums-scale grey (const (n2d 1.4))))
		(const (doubles (n2d 0.06) (n2d 0.06) (n2d 0.06)))))

(defun dust-puffs (puffs seconds dt)
	; (dust-puffs ((at size vel leafy box glass) ...) seconds dt)
	;parts blasted out of being, this frame's: each a puff of dust where it
	;was, the more the bigger it was, as many as the CPU's rung says,
	;(effects-set), but no more than +dust_most, fewer past +dust_near off,
	;the specks then bigger, so many as big as it covering it, from all
	;over where it was, so what went is hidden by it, going on as it went,
	;thrown out each its own way, green if leafy, a leafy speck thrown less
	;hard and up only half as hard, +leaf_throw, falling faster,
	;+leaf_fall. Each speck is seen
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
	(each (lambda ((at size vel leafy box &ignore))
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
					(nums-add (nums-scale vel +double_1/4) (if leafy (leaf-throw) (nums-scale (rnd-way) (* +dust_throw (rnd-unit)))))
					(rnd-way) +double_0 (* speck (+ +double_1/2 (rnd-unit))) seconds))))
		puffs)
	(. dust :add 0 seconds greys)
	(. leaf_dust :add 0 seconds greens))

(defun rubble-play (long rise die loud pan)
	;so much of the rubble's recording as long, from a place in it at random,
	;running round from its end to its start, cut to loop
	(sfx-play rubble :offset (* (rnd-unit) +rubble_long) :duration long :adsr (list rise 0 1 die)
		:volume (* loud +rubble_loud) :pan pan))

(defun heard-at (to &optional half)
	; (heard-at to [half]) -> (heard pan)
	;how loud a sound at a place is heard, the further off the quieter,
	;half as loud so far off, +blast_heard if not said, and from which side
	;of the walker
	(setd half +blast_heard)
	(defq dx (- (first to) wx) dz (- (third to) wz) far (sqrt (+ (* dx dx) (* dz dz))))
	(list (/ half (+ half far))
		(if (> far +double_1) (/ (+ (* dx (cos body)) (* dz (sin body))) far) +double_0)))

(defun hit-heard (sound to half &optional most)
	;a hit's recording played from where it is, (heard-at), at most so loud
	(bind '(loud pan) (heard-at to half))
	(sfx-play sound :pan (* pan +hit_pan) :volume (if most (* loud most) loud)))

(defun tank-heard (unit seconds)
	;a tank's tracks, the recording of them played over and over in a voice
	;of its own: loud as it rolls, quiet as it turns where it stands,
	;nothing as it waits, the further off the quieter
	(when (>= seconds (ifn (get :heard_at unit) +double_0))
		(bind '(heard pan) (heard-at (doubles (get :x unit) +double_0 (get :z unit)) +track_heard))
		;by the square of how far off it is, and nothing far off, or all
		;there are, far off, sound as one near
		(defq off (/ (- +double_1 heard) heard) loud (/ (* +track_loud (ifn (get :rolling unit) +double_0)) (+ +double_1 (* off off)))
			loud (if (< loud +track_least) +double_0 loud)
			was (ifn (get :loud unit) +double_0))
		(def unit :heard_at (+ seconds +track_every) :loud loud)
		;silent and told so, it takes none of the voices
		(if (or (> loud +double_0) (> was +double_0))
			(def unit :voice (sfx-hold (get :voice unit) track_sound :volume loud :pan (* pan +hit_pan))))))

(defun units-quiet ()
	;their tracks' voices stopped
	(if units (. units :each (lambda (unit)
		(sfx-stop (get :voice unit))
		(def unit :voice :nil :loud :nil)))))

(defun fireball (at foot big seconds)
	; (fireball at foot big seconds)
	;something gone off at a place, over its foot, a missile's at 1, so
	;many times as big: its fire flung out, lighting all round, its smoke
	(push flashes (list at seconds +burst_life (* +burst_bright big) +missile_colour))
	(defq pieces (list) wide (* +smoke_big big))
	(times (n2i (* (const (n2d +flare_specks)) big))
		(defq way (rnd-way))
		(push pieces (particle-piece (nums-add at (nums-scale way (* +flare_out big (rnd-unit)))) (nums-scale way (* +flare_fast big (rnd-unit)))
			way +double_0 (* +flare_size big (+ +double_1/2 (rnd-unit))) seconds)))
	(. flare :add 0 seconds pieces)
	(dust-puffs (list (list foot wide (const (doubles +double_0 +double_4 +double_0)) :nil
		(list (doubles wide wide wide) (quat-unity)))) seconds +double_0))

(defun shards-throw (tone at seconds shards streaks &optional scale small)
	; (shards-throw tone at seconds shards streaks [scale small])
	;a shower of sparks, (sparks-throw), its shards a machine's paint
	(defq own (some (lambda ((had of_it)) (if (eql had tone) of_it)) unit_shards))
	(unless own (push unit_shards (list tone (setq own (Particles (list +mesh_shard +mesh_streak) +sparks_life)))))
	(sparks-throw own at seconds shards streaks scale :nil small))

(defun unit-hurt (unit power seconds)
	;a machine hit by so many bolts' worth: it knows where the walker is;
	;the last of it and it blows up, as big as it is, its pieces and shards
	;of its metal flung about, fires where it stood,
	;and one of its kind comes again later, (units-again)
	(. pilots :shot units unit seconds)
	(when (. unit :hit power)
		(defq at (. unit :eye) foot (doubles (get :x unit) (+ (get :y unit) +double_2) (get :z unit)))
		(++ units_down)
		(push units_again (list (+ seconds +unit_again) (get :kind unit) (get :design unit) (get :squad unit)))
		(sfx-stop (get :voice unit))
		(. units :burst unit seconds)
		;as big as it is: its metal in shards, its fire and its smoke
		(defq big (elem-get *unit_boom* (get :design unit)) many (lambda (n) (n2i (* (n2d n) big big))))
		(shards-throw (tail-tone (. unit :tail)) at seconds (many (first +sparks_burst)) (many (second +sparks_burst)) big)
		(fireball at foot big seconds)
		(hit-heard (elem-get burst_sounds (random (length burst_sounds))) at +burst_heard)
		;its own fire falls where it was, and burns on there a while; and
		;sparks of fire thrown out, each a fire where it lands
		(if (defq fire (get :fire unit)) (elem-set fire +fire_life (+ (- seconds (elem-get fire +fire_born)) +fire_long)))
		(times (n2i (* big +double_4))
			(defq way (rnd-way))
			(. fires :add at (rnd-between +fire_big +fire_bigger) (rnd-between +fire_long +fire_longer) seconds :nil
				(doubles (* (first way) +spark_fast) (* (abs (second way)) +spark_up) (* (third way) +spark_fast))))))

(defun bits-shatter (at reach seconds)
	; (bits-shatter at reach seconds) -> count
	;the pieces of machines blown up that are within reach of a place gone
	;to shards of their metal, heard
	(defq gone (. units :shatter at reach))
	(each (lambda ((mid tone)) (shards-throw tone mid seconds +bit_shards 0 +double_1/2)) gone)
	(and (nempty? gone) (hit-heard (elem-get clang_sounds (random (length clang_sounds))) at +clang_heard))
	(length gone))

(defun unit-struck (unit to way seconds &optional foe)
	;a bolt met a machine: a shower of sparks off it, back the way the
	;bolt came, a flash, heard, and it is the less for it
	(sparks-throw sparks to seconds (first +sparks_bolt) (second +sparks_bolt) +double_1/2 (nums-scale way +double_-1) +sparks_small)
	(push flashes (list to seconds +flash_life +flash_bright +spark_colour))
	(hit-heard (elem-get clang_sounds (random (length clang_sounds))) to +clang_heard)
	;one another's do them no harm
	(unless foe (unit-hurt unit +double_1 seconds)))

(defun unit-flame (unit)
	; (unit-flame unit) -> :nil | (at rests)
	;where one on fire burns, at its top as it goes, till it blows up
	(if (> (get :life unit) +double_0) (list (nums-sub (. unit :eye) (const (doubles +double_0 +double_1/2 +double_0))) :t)))

(defun unit-burns (unit seconds)
	;one nearly done for is on fire, lit again if that was let go of for
	;others
	(and (> (n2d (get :hurt unit)) +hurt_burns) (nand (defq fire (get :fire unit)) (find fire (get :all fires)))
		(progn (. fires :add (first (unit-flame unit)) (elem-get *unit_flame* (get :design unit)) +unit_burns seconds unit)
			(def unit :fire (last (get :all fires))))))

(defun fires-stamp (at)
	;the fires about a place stamped out, but a machine's own
	(. fires :douse at +fire_stamped (const env?)))

(defun unit-smokes (unit dt seconds)
	;one hurt smokes, the more the worse it is
	(and (not (get :hidden unit)) (> (defq hurt (- (n2d (get :hurt unit)) +hurt_smokes)) +double_0) (< (rnd-unit) (* dt hurt +hurt_rate))
		(. smoke :add 0 seconds (list (particle-piece (. unit :eye)
			(doubles (rnd-between +double_-1 +double_1) (rnd-between +double_2 +double_4) (rnd-between +double_-1 +double_1))
			(rnd-way) +double_0 (* +hurt_puff (rnd-between +double_1/2 (const (n2d 1.5)))) seconds)))))

(defun unit-stood (kind design squad pick &optional at near)
	; (unit-stood kind design squad pick [at near]) -> (i j n)
	;a machine stood at a junction, the best of some tried at random, by
	;(pick), 0 to 1: near, a block or two from the walker, where it looks
	;rather than behind it, and not in its sight; else no nearer the
	;walker than it sees; a tank at one of the outer ones; or beside the
	;last of its squad
	(unless at
		(defq far (max +unit_clear (pilot-sight design)) best :nil eye (doubles wx (+ (city-height plan wx wz) +eye_high) wz))
		(times 40
			(defq i (n2i (* (pick) (const (n2d (inc +blocks))))) j (n2i (* (pick) (const (n2d (inc +blocks)))))
				dx (- (line-at i) wx) dz (- (line-at j) wz) off (sqrt (+ (* dx dx) (* dz dz))))
			(when (or (nql kind :tank) (<= (min i j (- +blocks i) (- +blocks j)) 1))
				(defq cost (if near
					(+ (if (< off +unit_nearest) (const (n2d 5000)) (abs (- off +unit_by)))
						(* +unit_behind (- +double_1 (/ (- (* dx (sin body)) (* dz (cos body))) (max off +double_1)))))
					(max +double_0 (- far off))))
				;is it in sight, asked only of one that would be the best
				(and near (or (not best) (< cost (first best)))
					(walker-seen? (doubles (line-at i) (+ (city-height plan (line-at i) (line-at j)) +double_6) (line-at j)) eye)
					(setq cost (+ cost (const (n2d 2000)))))
				(if (or (not best) (< cost (first best))) (setq best (list cost i j)))))
		(setq at (list (second best) (third best) 0)))
	(bind '(i j n) at)
	;a few meshes of each design do for all
	(defq unit (. units :add kind (+ 101 (% (length (get :all units)) 3)) (+ (line-at i) (* (n2d n) +double_9)) (line-at j) (* (pick) +double_2pi) design squad))
	(when (eql kind :tank)
		(def unit :to (list i j))
		(. pilots :next unit))
	(list i j (inc n)))

(defun walker-met (from way far)
	; (walker-met from way far) -> :nil | along
	;how far along a way the walker is met, before far
	(defq y (city-height plan wx wz))
	(ray-box from way (doubles (- wx +walker_out) y (- wz +walker_out)) (doubles (+ wx +walker_out) (+ y +eye_high +walker_over) (+ wz +walker_out)) far))

(defun walker-falls (seconds)
	;the walker's armour gone: it blows up, and stands again at a junction
	;as far from the machines as any of those tried, its armour whole
	(defq at (doubles wx (+ (city-height plan wx wz) +double_7) wz) best :nil tries 0)
	(++ falls)
	(sparks-throw sparks at seconds (first +sparks_burst) (second +sparks_burst))
	(fireball at at +double_1 seconds)
	(sfx-play (elem-get burst_sounds (random (length burst_sounds))))
	(while (and (< (++ tries) 40) (or (not best) (< (first best) +fall_clear)))
		(defq i (inc (random (dec +blocks))) j (inc (random (dec +blocks))) x (line-at i) z (line-at j) near (const (n2d 10000)))
		(. units :each (# (setq near (min near (vec-length (doubles (- (get :x %0) x) (- (get :z %0) z)))))))
		(if (or (not best) (> near (first best))) (setq best (list near i j))))
	(place-start (rest best))
	;every shot in the air flies on and lands where it would: those aimed at
	;it were aimed at where it was
	(setq armour +armour_full)
	;none knows where it is now
	(. units :each (# (def %0 :clue :nil :seen_at :nil :route '() :way_asked :nil))))

(defun walker-hurt (power at seconds)
	; (walker-hurt power at seconds)
	;the walker hit at a place, by so many of its own bolts' worth: felt,
	;heard from that side, a red flash, sparks off it, and its armour the
	;less for it
	(setq armour (max +double_0 (- armour power)) struck_by (min +double_6 (+ power (if (< (- seconds struck_at) +struck_for) (* struck_by +double_1/2) +double_0))) struck_at seconds)
	(push flashes (list at seconds +flash_life +flash_bright +foe_colour))
	(sparks-throw sparks at seconds 0 8 +double_1/2 :nil +sparks_small)
	(bind '(& pan) (heard-at at))
	(sfx-play (elem-get clang_sounds (random (length clang_sounds))) :pan (* pan +hit_pan) :volume +struck_loud))

(defun unit-fires (unit seconds)
	;a machine fires, if it is to, (gun-due), at the walker or close by it,
	;where its gun points, (gun-shot), each shot unless one of its own is in
	;the way, two side by side heard as one
	(when (defq what (gun-due unit seconds))
		(defq missile (eql what :missile) pace (if missile +missile_speed +foe_speed) design (get :design unit) heard :nil)
		(each (lambda ((from at))
				(defq way (vec-norm (nums-sub at from)))
				(unless (. units :aim from way (vec-dist from at) unit)
					(defq best :nil to at
						foe (if missile (push (list unit) (second (elem-get *gun_missiles* design)) (third (elem-get *gun_missiles* design))) (list unit (elem-get (elem-get *gun_bolts* design) 3) +double_0)))
					(bind '(vel took) (if missile (arc-to from at pace +missile_fall +missile_far) (arc-to from at pace)))
					;a bolt goes on to what is behind
					(unless missile
						(defq hit (aim-at from way) took (/ (if hit (first hit) +aim_far) pace) to (nums-add from (nums-scale vel took)) best (if hit (second hit))))
					(push bolts (list from vel seconds (if (> (rnd-unit) +double_1/2) +double_1 +double_-1) to from vel took best missile foe +double_0 missile))
					(setq heard from)))
			(gun-shot unit what))
		(cond
			((not heard))
			(missile (hit-heard launch_sound heard +foe_heard))
			((hit-heard (elem-get foe_sounds (random (length foe_sounds))) heard +foe_heard +foe_loud)))))

(defun units-step (dt seconds)
	;the machines on by a frame, each as its pilot drives it; a mech's foot
	;heard as it comes down, and what it or a tank goes over crushed; a
	;tank's tracks heard
	(defq ground (lambda (x z) (ground-stood plan x z)) at (doubles wx (+ (ground wx wz) +seen_high) wz)
		vel (doubles (* speed (sin legs)) +double_0 (neg (* speed (cos legs))))
		;the walker's eye and the way it looks, its view, that the machines'
		;bolts go across
		view_eye (doubles wx (+ (city-height plan wx wz) +eye_high) wz)
		view_way (doubles (* (sin body) (cos pitch)) (sin pitch) (neg (* (cos body) (cos pitch)))))
	(. pilots :walker units wx (+ (ground wx wz) +seen_high) wz)
	(. pilots :hunt units seconds body)
	(. units :each (lambda (unit)
		(bind '(want yaw aim tilt) (. pilots :drive units unit seconds))
		;its gun laid on where its next shot goes
		(if (defq laid (gun-aim unit at vel view_eye view_way seconds +foe_speed +missile_speed)) (setq aim (first laid) tilt (second laid)))
		(defq ux (get :x unit) uz (get :z unit) dx (- ux wx) dz (- uz wz) far (sqrt (+ (* dx dx) (* dz dz)))
			;one so near is always posed, for its shadow and its steps, and one
			;further off if it is ahead
			hidden (nor (< far +unit_near) (and (< far +unit_far) (> (- (* dx (sin body)) (* dz (cos body))) (* far +double_1/2))))
			landed (. unit :step dt want yaw aim tilt ground hidden))
		(cond
			(landed
				(bind '(side at) landed)
				(. wreck :crush (nums-add at (const (doubles +double_0 +double_1 +double_0))) +unit_crush)
				(fires-stamp at)
				;a brawler goes through trees and lamps, felling them
				(if (= (get :design unit) 2) (. wreck :fell (nums-add at (const (doubles +double_0 +double_2 +double_0))) +unit_fells
					(doubles (sin (get :yaw unit)) +double_0 (neg (cos (get :yaw unit))))))
				(hit-heard (elem-get step_sounds side) at (elem-get *unit_carry* (get :design unit)) +unit_steps))
			((eql (get :kind unit) :tank)
				(when (> (abs (- (get :gone unit) (ifn (get :crushed unit) +double_0))) +double_2)
					(def unit :crushed (get :gone unit))
					(. wreck :crush (doubles (+ ux (* +double_3 (sin (get :yaw unit)))) (+ (ground ux uz) +double_1) (- uz (* +double_3 (cos (get :yaw unit))))) +double_2))
				(if track_sound (tank-heard unit seconds))))))
	(. units :each (# (unit-smokes %0 dt seconds) (unit-burns %0 seconds)))
	(. units :each (# (unit-fires %0 seconds)))
	(if (> (- seconds struck_at) +armour_rest) (setq armour (min +armour_full (+ armour (* +armour_mend dt)))))
	(and walker_mortal (<= armour +double_0) (walker-falls seconds))
	(. units :meet dt wx wz)
	;the pieces of those blown up, dust once they have lain a while; and
	;those of their kind that come again
	(dust-puffs (map (# (list %0 +double_2 (const (doubles +double_0 +double_1 +double_0)) :nil :nil)) (. units :fall dt seconds ground)) seconds +double_0)
	(when (and (nempty? units_again) (>= seconds (first (first units_again))))
		(bind '(& kind design squad) (first units_again))
		(setq units_again (rest units_again))
		(unit-stood kind design squad rnd-unit :nil :t))
	(. units :place))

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
		(rubble-play long +crash_rise die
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
	(. fires :step seconds dt (lambda (key) (if (env? key) (unit-flame key) (. wreck :burning key)))
		(lambda (at)
			(cond
				((nempty? (defq on (. wreck :kindle at +fire_on 1))) (first on))
				((<= (second at) (defq ground (city-height plan (first at) (third at))))
					(list (doubles (first at) ground (third at)) :ground)))))
	(if (nempty? (defq pieces (. fires :embers))) (. embers :add 0 seconds pieces))
	(if (nempty? (setq pieces (. fires :smoke seconds dt +smoke_rate))) (. smoke :add 0 seconds pieces)))

(defun broke-heard (to broke)
	;what a blast broke heard, grains of the rubble's recording from the
	;blast's side, the quieter the further off
	(when (> broke 0)
		(bind '(heard pan) (heard-at to))
		(defq long (min +broke_most (+ +broke_long (* +broke_longer (n2d broke)))))
		(rubble-play long +crash_rise (* long +blast_die)
			(* heard (min +double_1 (+ +broke_loud (* +broke_louder (n2d broke))))) pan)))

(defun blast-at (to &optional quiet reaches)
	;a blast where a bolt came, or the walker crashed, what it broke heard,
	;(broke-heard), none if quiet; a missile's reaches further, and goes out
	;over a few frames, (. wreck :wave), heard as that is done
	(if reaches (. wreck :wave to reaches)
		(defq broke (. wreck :blast to)))
	(if quiet (fires-stamp to) (fires-light to reaches))
	;the ground under it marked, burnt, strewn and dug, if it is near
	(unless quiet
		(defq high (- (second to) (city-height plan (first to) (third to))))
		(if (< high +scorch_high)
			(. damage :blast (first to) (third to) (- +double_1 (/ (max +double_0 high) +scorch_high)) reaches)))
	(unless (or quiet reaches) (broke-heard to broke)))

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
	(list id (filter (# (= (elem-get %0 +box_id) id)) (city-masses plan (% b +blocks) (/ b +blocks)))))

(defun tree-come (k data)
	;a building's sub-objects come from the farm, to be opened, (trees-open)
	(when (find k trees_asked)
		(setq trees_asked (filter (# (/= %0 k)) trees_asked))
		(push trees_come (list k data))))

(defun tree-open (coming)
	; (tree-open (k got))
	;a building whose sub-objects have come opened, a step of it a frame,
	;so no frame has all of it to do: they are read; the building as one
	;object let go of, they in its place, its far tile made again without
	;it; and each shot that landed before them blasted
	(enum-bind +come coming k got)
	(bind '(id ms) (tree-job k))
	(cond
		((. wreck :live? id)
			(defq shots (filter (# (= (elem-get %0 +landed_k) k)) tree_shots))
			(setq trees_come (rest trees_come) tree_shots (filter (# (/= (elem-get %0 +landed_k) k)) tree_shots))
			(each (lambda (shot) (enum-bind +landed shot to quiet reaches) (blast-at to quiet reaches)) shots))
		((str? got) (elem-set coming +come_got (leaf-tree got)))
		(:t (defq t (- k +tree_job) b (/ t +tree_block) n (% t +tree_block) bi (% b +blocks) bj (/ b +blocks))
			(. wreck :unwhole id b n)
			(. wreck :make-tree ms got)
			(push broken (list id b n))
			(when (defq drawn (elem-get nears b))
				(when (some (# (= (elem-get %0 +near_object_n) n)) (elem-get drawn +near_block_objects))
					(object-forget b n)
					(elem-set drawn +near_block_objects (filter (# (/= (elem-get %0 +near_object_n) n)) (elem-get drawn +near_block_objects)))))
			(tile-again (+ (/ bi +tile_blocks) (* (/ bj +tile_blocks) +tiles))))))

(defun trees-open (seconds)
	;the first building whose sub-objects have come opened, (tree-open);
	;with none, what the first of the shots in the air will reach, of a
	;building there by now, made ready, +ready_time us of it a frame,
	;(. wreck :ready)
	(setq shots_out (filter (# (> (elem-get %0 +shot_until) seconds)) shots_out))
	(cond
		((defq coming (first trees_come)) (tree-open coming))
		((defq i (some (lambda (shot) (enum-bind +shot shot id) (if (or (not id) (. wreck :live? id)) (!))) shots_out))
			(enum-bind +shot (elem-get shots_out i) to reaches)
			(unless (. wreck :ready to reaches +ready_time)
				(setq shots_out (cat (slice shots_out 0 i) (slice shots_out (inc i) -1)))))))

(defun hit-at (to best &optional quiet reaches)
	;a blast at a place, by a bolt or the walker crashing, quiet if the
	;crash's, its rubble heard as the crash's own; a building hit still one
	;object broken first into its sub-objects, asked of the farm, the blast
	;once they come, (tree-come)
	(cond
		((and best (not (. wreck :live? (third best))))
			(bind '(b n &ignore) best)
			(defq k (+ +tree_job (* b +tree_block) n))
			(tree-ask k)
			(push tree_shots (list k to quiet reaches)))
		((blast-at to quiet reaches))))

(defun missile-hit (to best seconds &optional foe)
	;a missile come to where it was aimed, or met something: its fire flung
	;out, lighting all round, its smoke, heard, and its blast, (hit-at)
	(hit-heard boom_sound to +missile_heard)
	(unless foe (. pilots :heard units (first to) (third to) +missile_told seconds))
	(fireball to to +double_1 seconds)
	(defq reach (if foe (third foe) +missile_reach))
	(if foe
		;a machine's: the walker, if it reaches it, the nearer the more
		(when (< (defq far (max +double_0 (- (vec-dist to (doubles wx (max (city-height plan wx wz) (min (second to) (+ (city-height plan wx wz) +eye_high))) wz)) +walker_out))) reach)
			(walker-hurt (* (second foe) (- +double_1 (* (const (n2d 0.67)) (/ far reach)))) to seconds))
		;the machines it reaches, the nearer the more of it each takes
		(each (lambda ((share unit)) (unit-hurt unit (* share +missile_power) seconds)
				(shards-throw (tail-tone (. unit :tail)) (. unit :eye) seconds (first +sparks_hit) (second +sparks_hit) :nil +sparks_small))
			(. units :near to reach)))
	(bits-shatter to reach seconds)
	(if (or (not foe) (gun-breaks (first foe))) (hit-at to best :nil reach)))

(defun miss-seen? (to)
	; (miss-seen? to) -> :t | :nil
	;can a machine's bolt landing at a place be seen: near enough, in the
	;view, and nothing in between, the dearest asked last
	(and aim_eye (< (vec-dist to aim_eye) +foe_seen) (dust-seen? to +double_2 (view-spread +spread_y (first size) (second size)))
		(walker-seen? aim_eye to)))

(defun bolt-hit (to best seconds &optional foe)
	;a bolt come to where it was aimed, heard, a flash, and a blast there,
	;(hit-at); a machine's only sparks, back the way it came, and is but
	;heard if it can not be seen, (miss-seen?), as most are past the walker
	(hit-heard (elem-get shot_sounds (random (length shot_sounds))) to +bolt_heard)
	(unless foe (. pilots :heard units (first to) (third to) +bolt_told seconds))
	(when (or (not foe) (miss-seen? to))
		(push flashes (list to seconds +flash_life +flash_bright (if foe +foe_colour +bolt_colour)))
		(if foe
			(sparks-throw sparks to seconds (first +sparks_bolt) (second +sparks_bolt) +double_1/2
				(vec-norm (nums-sub (. (first foe) :eye) to)) +sparks_small)
			(hit-at to best))))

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
			(and (list? met) (> (- seconds crash_met) +thud_after) (sfx-play thud_sound :volume +thud_loud))
			(setq crash_met seconds)
			(when (> (- seconds crash_at) +crash_every)
				(setq crash_at seconds)
				(. pilots :heard units wx wz +crash_told seconds)
				(defq out (if (< speed +double_0) (neg +crash_reach) +crash_reach))
				(hit-at (doubles (+ (first at) (* gx out)) (second at) (+ (third at) (* gz out))) (if (list? met) met) :t)))))

(defun way-ask (num x0 z0 x1 z1)
	;the way from one place to another asked of the farm of ways, two
	;children with nothing else to do, so it is never behind a building
	(unless way_jobs
		(setq way_jobs (Jobs (cat *app_root* "way_child.lisp") (elem-get select +select_way_task)
			(elem-get select +select_way_reply) '(2 2 0) :t)))
	(. way_jobs :add (list (cat (setf-> (str-alloc +way_job_size) (+way_job_seed seed) (+way_job_num num))
		(doubles-str (doubles x0 z0 x1 z1))
		(if (nempty? broken) (doubles-str (apply (const doubles) (map (# (n2d (first %0))) broken))) "")))))

(defun way-come (msg)
	;one found, its machine's
	(when (and way_jobs (. way_jobs :answered msg))
		(defq way (push (doubles) (slice msg +way_reply_data -1)))
		(. pilots :came units (getf msg +way_reply_num) (partition way 2))))

(defun units-set ()
	;the city's machines, stood at junctions about the walker, once it is
	;where it starts, and their pilots
	(units-quiet)
	;no way asked for the last ones comes to these
	(when way_jobs
		(elem-set select +select_way_reply (mail-mbox))
		(. way_jobs :reply_to (elem-get select +select_way_reply)))
	(if units (. units :empty) (setq units (Units render +unit_meshes (first unit_files))))
	(setq pilots (Pilots (Walls plan (# (first (block-masses %0)))) (const way-ask) (const walker-seen?) (const posts-near)))
	;as many of each as +unit_crowd says, at random by the seed,
	;(unit-stood), the scouts in squads side by side
	(defq n 0 squads 0 picks (rnd-picks (+ seed 101) 2048) pick (# (elem-get picks (setq n (% (inc n) (length picks))))))
	(setq units_again (list))
	(each (lambda ((kind design many))
			(times many
				;every other one near
				(defq which (!) squad (if (= design 0) (++ squads)) at :nil)
				(times (if squad (+ 2 (n2i (* (pick) +double_2))) 1)
					(setq at (unit-stood kind design squad pick at (odd? which))))))
		+unit_crowd))

(defun foot-crush ()
	;the foot just come down crushing the rubble under it, (. wreck :crush),
	;heard from its side, the louder the more it crushed
	(defq side (if (odd? step_said) (neg +foot_apart) +foot_apart)
		fx (+ wx (* (cos legs) side)) fz (+ wz (* (sin legs) side))
		at (doubles fx (+ (city-height plan fx fz) +foot_high) fz) n (. wreck :crush at +foot_crush))
	;and any fire there stamped out
	(fires-stamp at)
	(if (> n 0)
		(sfx-play (elem-get crush_sounds (random (length crush_sounds)))
			:pan (if (odd? step_said) (neg +step_pan) +step_pan) :volume (min +crush_most (+ +crush_loud (* +crush_more (n2d n)))))))

(defun raze-pick ()
	; (raze-pick) -> :nil | at
	;a place on a building still whole for the gunner to bring down, about
	;ahead and near the ground, the first of a few ways that meets one
	(some! (lambda ()
			(defq a (+ body (* +raze_round (- (* +double_2 (rnd-unit)) +double_1))) way (vec-norm (doubles (sin a) (* +raze_up (- (rnd-unit) +double_1/5)) (neg (cos a))))
				hit (aim-at aim_eye way :t))
			(and hit (second hit) (<= +building_near (first hit) +building_far) (nums-add aim_eye (nums-scale way (first hit)))))
		'() :nil 0 +raze_tries))

(defun guns-fire (seconds dt)
	;the charges on by dt, and the next bolt if the button is held, or was
	;clicked, or space held, once there is the charge for it, or what the
	;gunner fires in full auto
	(. bolt_charge :step seconds dt)
	(. missile_charge :step seconds dt)
	(when (and (eql mode :auto) walking aim_eye)
		(bind '(bolt missile) (. gunner :step dt seconds units aim_eye aim_way aim_right aim_up aim_wide +spread_y
			(const walker-seen?) (const raze-pick) bolt_charge missile_charge))
		(if missile (fire :t))
		(and bolt (. bolt_charge :ready? seconds) (fire)))
	(when (and (or firing fire_asked (find +sc_space held)) (. bolt_charge :ready? seconds))
		(setq fire_asked :nil)
		(fire)))

(defun bolts-fly (seconds dt)
	;the bolts and missiles flown on, straight or on an arc, never steered:
	;each goes off on what it meets, as it is then, a live building's part,
	;one falling too, a machine, or a piece of one blown up, and if what it
	;was aimed at has gone by then, a wall an earlier one took, flies on to
	;what is behind or the ground, (aim-at), never off in the air there; but
	;one with a fuse, a missile at a machine or a machine's, where it was
	;sent. It is looked for from where it was a frame before; a missile's
	;trail left behind its tail, (arc-trail); a machine's the same, but
	;that it may meet the walker, and does no other machine harm; a missile,
	;its own or theirs, flies on past what is small, (. wreck :aim), and the
	;walker's through the trees and lamps, which its guns are as high as
	;and beside, the sight over them, and lands on one only if aimed at it
	(setq bolts (filter (lambda (bolt)
			(enum-bind +bolt bolt born to from vel0 took best missile foe fuse)
			(defq was (elem-get bolt +bolt_at) pull (if missile +missile_fall) age (- seconds born) t (if fuse (min took age) age) at (arc-at from vel0 pull t) gone (vec-dist at was)
				way (if (> gone +double_0) (nums-scale (nums-sub at was) (/ +double_1 gone))) met (if way (if (> t took) (aim-at was way missile gone) (. wreck :aim was way gone missile (not foe))))
				;a machine's own shot is past it, and may meet the walker
				struck (if way (. units :aim was way (if met (first met) gone) (if foe (first foe))))
				on_me (and foe way (walker-met was way (if struck (first struck) (if met (first met) gone))))
				;or a piece of one blown up, nearer
				bit (if way (. units :aim_bit was way (if struck (first struck) (if met (first met) gone)) (if missile (. wreck :aim_small)))))
			(elem-set bolt +bolt_at at) (elem-set bolt +bolt_vel (arc-vel vel0 pull t))
			(cond
				(on_me
					(setq to (nums-add was (nums-scale way on_me)))
					(if missile (missile-hit to :nil seconds foe) (walker-hurt (second foe) to seconds))
					:nil)
				(bit
					(setq to (nums-add was (nums-scale way (first bit))))
					(if missile (missile-hit to :nil seconds foe) (bits-shatter (bit-middle (second bit)) +double_1/10 seconds))
					:nil)
				(struck
					(setq to (nums-add was (nums-scale way (first struck))))
					(if missile (missile-hit to :nil seconds foe) (unit-struck (second struck) to way seconds foe))
					:nil)
				((or met (and fuse (>= t took)))
					(if met (setq to (nums-add was (nums-scale way (first met))) best (second met)))
					(if missile (missile-hit to best seconds foe) (bolt-hit to best seconds foe))
					:nil)
				;gone as far as a shot goes
				((> (vec-dist from at) +aim_far) :nil)
				(missile
					(defq puffs (list))
					(elem-set bolt +bolt_trail (arc-trail puffs from vel0 pull t dt (elem-get bolt +bolt_trail) seconds +missile_long +trail_apart +trail_specks +trail_size))
					(if (nempty? puffs) (. trail :add 0 seconds puffs))
					:t)
				(:t)))
		bolts)
		flashes (filter (# (< (- seconds (second %0)) (third %0))) flashes)))

(defun bolts-draws (view eye pixel seconds)
	; (bolts-draws view eye pixel seconds) -> (draws going coming)
	;the bolts and missiles in flight, each spinning its gun's way, a bolt
	;no longer than it has come; a bolt white hot at its head, a missile,
	;the walker's or a machine's, at its motor, the same but for its colour;
	;and the glow about each, (bolt-glow), seen through, so drawn after,
	;those going away from the eye, drawn before the trails, which are then
	;nearer, and those coming toward it, drawn after, (bolt-coming?)
	(defq draws (list) going (list) coming (list))
	(each (lambda (bolt)
			(enum-bind +bolt bolt at vel born turn from missile foe)
			(defq way (vec-norm vel) angle (* turn (- seconds born)))
			(cond
				(missile
					(defq colour (if foe +foe_missile +missile_colour))
					(push draws (bolt-draw +mesh_missile view eye at way +missile_wide +missile_long colour +bolt_reversed_files
						(* angle +missile_spin) +double_-1))
					(push (if (bolt-coming? eye at way) coming going)
						(bolt-glow +mesh_glow view eye at way +missile_wide +missile_long colour +glow_reversed_files)))
				(:t (defq wide (max (if foe (elem-get *gun_widths* (get :design (first foe))) +bolt_wide) (* (vec-dist at eye) pixel (if foe +foe_pixels +bolt_pixels)))
						long (max +double_1/10 (min (if foe +foe_long +bolt_long) (vec-dist at from))) colour (if foe +foe_colour +bolt_colour))
					(push draws (bolt-draw +mesh_bolt view eye at way wide long colour +bolt_reversed_files (* angle +bolt_spin)))
					(push (if (bolt-coming? eye at way) coming going)
						(bolt-glow +mesh_glow view eye at way wide long colour +glow_reversed_files)))))
		bolts)
	(list draws going coming))

(defun bolts-lights (eye seconds)
	; (bolts-lights eye seconds) -> ((name val) ...)
	;the light of the four nearest of them, a missile's its motor's, and of
	;the four nearest flashes, dying away, lib/gpu/lights.inc, and of the
	;nearest fires with what is left of the eight
	(defq near (lambda (lights) (lights-near lights (min 4 (length lights)))))
	(lights-vals (lights-near (cat
		(defq quick (cat (near (map (lambda (bolt)
				(enum-bind +bolt bolt at vel missile foe)
				(if missile
					(light-of eye (nums-sub at (nums-scale (vec-norm vel) +missile_long)) +missile_bright (if foe +foe_missile +missile_colour))
					(light-of eye at +bolt_bright (if foe +foe_colour +bolt_colour)))) bolts))
			(near (map (lambda ((at born life bright colour))
				(light-of eye at (* bright (- +double_1 (/ (- seconds born) life))) colour)) flashes))))
		(lights-near (. fires :lights seconds eye +fire_bright +fire_far) (- 8 (length quick)))) 8)))

(defun unit-hue (unit)
	; (unit-hue unit) -> doubles
	;the colour of a machine's paint at its brightest, its beam's once it
	;sees the walker
	(bind '(r g b &ignore) (get :paint unit))
	(defq most (n2d (max r g b)))
	(doubles (/ (n2d r) most) (/ (n2d g) most) (/ (n2d b) most)))

(defun units-beacons (eye seconds)
	; (units-beacons eye seconds) -> ((name val) ...)
	;the beacons, lib/gpu/lights.inc, on by day and night: the walker's own,
	;white, turning over its cockpit as theirs do, and the three mechs'
	;nearest
	(defq out (list) a (* seconds +own_spin) dim (+ +beacon_day (* night (const (- +double_1 +beacon_day)))))
	(. units :each (lambda (unit)
		(when (defq lamp (. unit :beacon))
			(defq held (get :was_sure unit))
			(push out (push (light-of eye (first lamp) (* dim (if held +beacon_held +beacon_bright))
					(nums-scale (vec-norm (second lamp)) (elem-get *beacon_reach* (get :design unit))))
				(if held (unit-hue unit) +scan_colour))))))
	(beacons-vals (cat (list (push (light-of eye (nums-add eye +own_lamp) (* dim +own_bright)
			(nums-scale (vec-norm (doubles (sin a) +double_-1/4 (neg (cos a)))) +own_reach)) +own_colour))
		(lights-near out 3))))

(defun smooth-fit (now)
	; (smooth-fit now) -> num
	;how many sub-frames this frame is, the ladder's, (Details), but as
	;things fall and the GPU was long over the last frame as many less at
	;once as would have kept it to +smooth_slow, a fall over long before
	;the ladder has moved; and one more at a time as there is room for it,
	;or all is still. It draws one as the CPU makes the next, so what the
	;CPU took is no part of it: fewer would not help that
	(defq n (min sub_frames smooth_most) gpu (max 1 (get :took render)) falling (nempty? (get :moving wreck)) since (- now smooth_at))
	(cond
		((and falling (> n 1) (> since +smooth_wait) (> gpu +smooth_slow))
			(setq smooth_at now smooth_most (max 1 (min (dec n) (/ (* n +smooth_slow) gpu)))))
		((and (< smooth_most +sub_frames_most) (> since +smooth_back)
				(or (not falling) (< (/ (* gpu (inc n)) n) +smooth_slow)))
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
	;the foot come down this frame, not each frame held on it
	(and walking (= fell_at seconds) (foot-crush))
	(units-step dt seconds)
	(day-now seconds)
	;the near buildings' leaves
	(leaf-update)
	;the bolts in flight, first, as one that hits makes a building live,
	;then what is shot down moved on and its instances made, so a building
	;broken is drawn of its sub-objects the frame it is let go
	(guns-fire seconds dt)
	(bolts-fly seconds dt)
	(trees-open seconds)
	;the ground a thing shot may fall on made before it is, a block a frame
	(. wreck :land (- wx +land_ahead) (- wz +land_ahead) (+ wx +land_ahead) (+ wz +land_ahead) 1)
	(.-> wreck (:step dt seconds) (:batches))
	(fires-burn seconds dt)
	(each (lambda ((to & broke)) (broke-heard to broke)) (. wreck :waved))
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
	;a window's pane burst, its glass thrown as shards, the more the
	;bigger, no more than the CPU's rung says, glass_most
	(each (lambda ((at size & & & glass))
			(if glass (shards-throw +glass_tone at seconds (min glass_most (max 2 (n2i (/ (* size size) +glass_area)))) 0
				+glass_scale)))
		puffs)
	(each (lambda ((at size & leafy &ignore))
			(and (not leafy) (< (- (second at) (city-height plan (first at) (third at))) +grit_high)
				(. damage :grit (first at) (third at) size)))
		puffs)
	(each (lambda ((x z size)) (. damage :grit x z size)) (. wreck :swept))
	;the eye in the cockpit, dipping and swaying as the steps go, jolted as
	;each foot comes down
	(defq step (- pace_at (floor pace_at)) foot (- +double_1 (abs (- (* step +double_2) +double_1)))
		cp (cos pitch) jolt (* +jolt (max +double_0 (- +double_1 (/ (- seconds fell_at) +jolt_for))))
		side (* +sway (sin (* pace_at +double_pi)))
		eye (doubles (+ wx (* (cos legs) side)) (- (+ (city-height plan wx wz) +eye_high) (* +dip (- +double_1 foot) (min +double_1 (/ (abs speed) +double_2))))
			(+ wz (* (sin legs) side)))
		lp (+ (- pitch jolt) (* +struck_jolt struck_by (max +double_0 (- +double_1 (/ (- seconds struck_at) +struck_for))))) clp (cos lp)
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
		spics (if sun_drawn '("p sun" "p close" "p near") (list sun_blank sun_blank sun_blank))
		svals (list (list 'sun_lens (first lenses)) (list 'near_lens (second lenses)) (list 'close_lens (third lenses)))
		vvals (cat vvals svals)
		bvals (cat (list (list 'lens view) (list 'eye eye) (list 'hole hole)) svals)
		wvals (cat (list (list 'lens view) (list 'eye eye)) svals)
		lamps_on (max +double_0 (min +double_1 (* (- night +lamps_from) +lamps_rise)))
		pvals (cat (list (list 'sun sun) (list 'daylight daylight) (list 'above above) (list 'haze haze)
			(list 'eye eye) (list 'pixel pixel) (list 'night night)
			(list 'sun_on (if sun_drawn +double_1 +double_0))
			(list 'sun_texels (n2d +sun_texels)) (list 'sun_bias (/ (* +bias_texels +sun_size) (* (n2d +sun_texels) +sun_deep)))
			(list 'near_texels (n2d +near_texels)) (list 'near_bias (/ (* +bias_texels +near_size) (* (n2d +near_texels) +near_deep)))
			(list 'close_texels (n2d +close_texels)) (list 'close_bias (/ (* +bias_texels +close_size) (* (n2d +close_texels) +close_deep)))
			;the ground's waves, and the street lamps, on as the light goes
			(list 'waves waves) (list 'lamps_on lamps_on))
			;and what is fired and goes off, and the mechs' beacons
			(bolts-lights eye seconds) (units-beacons eye seconds))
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
		(tree-draws wvals pvals pics leaf_files sides eye)
		(. units :draws wvals pvals pics unit_files)))
	;what is shot down, its lights out, and where a shot goes
	(setq draws (cat draws (. wreck :draws wvals (cat pvals '((lights 0))) pics leaf_files box_files
			(# (view-box? sides eye %0 %1))))
		aim_eye eye aim_way forward aim_right right aim_up up aim_wide spread_x)
	(bind '(shots glows_going glows_coming) (bolts-draws view eye pixel seconds))
	(setq draws (cat draws shots
		;the guns' gauges, the bolts' from the left, the missiles' the right
		(charge-bars (list (get :level bolt_charge) (get :level missile_charge)) +mesh_bar +bar_reversed_files
			view eye right up forward pixel spread_x +spread_y +bar_at)
		;the sight, where the next shot goes, (fire), whoever walks
		(gun-sight (aim-way) +mesh_bolt +bolt_reversed_files view eye right up forward pixel +bar_at)))
	;what is seen through, the dust, over what is behind it, so after the
	;sky: it hides nothing, and a sky drawn after it would cover it
	(defq spot_vals (list (list 'lens view) (list 'eye eye) (list 'right right) (list 'up up) (list 'pixel pixel) (list 'pixels +dust_pixels))
		dvals (cat spot_vals (list (list 'gravity +dust_fall)))
		dpvals (list (list 'light (dust-light sun daylight above)) (list 'lit +double_1)
			(list 'most +dust_thick) (list 'soft +dust_soft)))
	(defq seen (cat (. dust :draws seconds dvals (cat dpvals (list (list 'colour +dust_grey))) '() +puff_reversed_files :none)
		(. leaf_dust :draws seconds (cat spot_vals (list (list 'gravity +leaf_fall))) (cat dpvals (list (list 'colour +dust_green))) '() +puff_reversed_files :none)
		;the fires' smoke, taken by the wind
		(. smoke :draws seconds (cat spot_vals (list (list 'gravity +smoke_wind))) (cat dpvals (list (list 'colour +smoke_grey))) '() +puff_reversed_files :none)
		;the fires burning, the missiles' fire and trails, over it
		(. embers :draws seconds dvals (list (list 'colour +ember_colour)) '() +puff_reversed_files :none)
		(. fires :draws seconds view eye +fire_reversed_files)
		;the sparks, and the shards of each paint
		(apply (const cat) (map (lambda ((tone of_it))
				(. of_it :draws seconds (cat spot_vals (list (list 'gravity +spark_fall) (list 'pixels +spark_pixels) (list 'long (const (* +spark_long +sparks_small)))))
					(list (list 'sun sun) (list 'daylight daylight) (list 'above above) (list 'eye eye) (list 'tone tone) (list 'hot +spark_colour)) '() +sparks_files))
			(cat (list (list +shard_tone sparks)) unit_shards)))
		;the glow about each bolt and missile going away, softening its
		;edges, then the missiles' fire and trails, nearer, over it, then the
		;glow of those coming, nearer than their trails
		glows_going
		(. flare :draws seconds dvals (list (list 'colour +missile_colour) (list 'most +flare_hide)) '() +puff_reversed_files :none)
		(. trail :draws seconds dvals (list (list 'colour +trail_colour) (list 'most +trail_hide)) '() +puff_reversed_files :none)
		glows_coming))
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
		step_sounds (map (const sfx-load) +step_files)
		beam_sounds (map (const sfx-load) +beam_files)
		foe_sounds (map (const sfx-load) +foe_files)
		shot_sounds (map (const sfx-load) +shot_files)
		clang_sounds (map (const sfx-load) +clang_files)
		burst_sounds (map (const sfx-load) +burst_files)
		rubble (sfx-load +rubble_file)
		thud_sound (sfx-load +thud_file)
		track_sound (sfx-load +track_file) launch_sound (sfx-load +launch_file) boom_sound (sfx-load +boom_file)
		crush_sounds (map (const sfx-load) +crush_files))
	(def render :clear +argb_black)
	;the moon's map, its pixels in shared memory if the host has it, so the
	;nodes that draw a strip each all read the one copy of it
	(setq moon_map (. (shader-strip-picture (canvas-load "lib/gpu/data/moon.cpm" (+ +load_flag_noswap +load_flag_nodes))) :swap +swap_write))
	(.-> render
		(:mesh +mesh_sky (sky-verts) (first sky_files))
		(:mesh +mesh_moon (globe-verts 48 24) (first moon_files))
		(:mesh +mesh_dust (particle-puff-mesh) +particle_reversed_vertex)
		(:mesh +mesh_exhaust (particle-disc-mesh) +particle_reversed_vertex)
		(:mesh +mesh_shard (particle-shard-mesh) +particle_reversed_vertex)
		(:mesh +mesh_streak (particle-streak-mesh) +particle_reversed_vertex)
		(:mesh +mesh_fire (particle-speck-mesh) (first +fire_reversed_files))
		(:mesh +mesh_bolt (bolt-verts +bolt_sides) (first +bolt_reversed_files))
		(:mesh +mesh_missile (missile-verts) (first +bolt_reversed_files))
		(:mesh +mesh_glow (glow-verts) (first +glow_reversed_files))
		(:mesh +mesh_bar (bolt-verts) (first +bar_reversed_files)))
	(setq sparks (Particles (list +mesh_shard +mesh_streak) +sparks_life))
	(setq smoke (Particles (list +mesh_dust) +smoke_life) embers (Particles (list +mesh_dust) +ember_life) trail (Particles (list +mesh_exhaust) +trail_life) flare (Particles (list +mesh_dust) +flare_life))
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
			(< (/ (n2d (max (abs (elem-get place +where_x)) (abs (elem-get place +where_z)))) +thousand) +city_half)
			(<= (max (elem-get place +where_i) (elem-get place +where_j)) +blocks))
		(bind '(x z l b p i j) place)
		(setq wx (/ (n2d x) +thousand) wz (/ (n2d z) +thousand)
			legs (/ (n2d l) +thousand) body (/ (n2d b) +thousand) pitch (/ (n2d p) +thousand)
			auto_from :nil auto_to (list i j)))
	(units-set)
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
			((= idx +select_way_task) (if way_jobs (. way_jobs :launched msg)))
			((= idx +select_way_reply) (way-come msg))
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
							(units-set)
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
							", armour " (str (n2i (ceil (/ (* (max +double_0 armour) (const (n2d 100))) +armour_full)))) "%"
							(if (> units_down 0) (cat ", " (str units_down) " down") "")
							(if (> falls 0) (cat ", fallen " (str falls)) "")
							(if (defq song (. music :title)) (cat ", " song) "")))
					(setq frames 0 since now)
					(if jobs (. jobs :refresh 30000000))
					(if way_jobs (. way_jobs :refresh 3000000))))))
	(config-save)
	(units-quiet)
	(each (const sfx-free) (cat step_sounds shot_sounds clang_sounds burst_sounds crush_sounds beam_sounds foe_sounds
		(list rubble thud_sound launch_sound boom_sound track_sound)))
	(. music :stop)
	(if jobs (. jobs :close))
	(if way_jobs (. way_jobs :close))
	(. render :close)
	(setq service :nil)
	(. *window* :close))
