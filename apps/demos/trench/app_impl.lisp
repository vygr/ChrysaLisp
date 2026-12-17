(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/math/matrix.inc")
(import "lib/math/view.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/detail.inc")
(import "lib/gpu/sub_frames.inc")
(import "lib/gpu/particles.inc")
(import "lib/math/random.inc")
(import "lib/debug/frame_log.inc")
(import "lib/gpu/sun.inc")
(import "lib/gpu/shapes.inc")
(import "lib/gpu/space_sky.inc")
(import "apps/media/jukebox/music.inc")
(import "lib/consts/numbers.inc")
(import "lib/consts/scodes.inc")
(import "lib/audio/loop.inc")
(import "./sounds.inc")
(import "lib/mesh/member.inc")
(import "./ring.inc")
(import "./jobs.inc")

;A run down a trench round the inside of a ring battle station, drawn by a
;(Render-tris), lib/gpu/render_farm.inc. The trench is made from the name
;typed, its seed, ring.inc: its path round the ring first, then a chunk at a
;time by a farm of children, the nearest ahead first. The sky is the sky of
;deep space, Space's, lib/gpu/space_sky.inc, the sun the seed's. The craft
;is flown down the trench by its autopilot, or about the trench's section
;by the pointer, its sight, and seen from its cockpit. docs/apps/trench.md

(enums +event +event_user
	(enum name fly mode level prev music next))

;the timer is last, what is first in the list is what is read first, and
;a frame can take longer than a tick
(enums +select 0
	(enum main tip task reply music music_song music_tick timer))

;the frame's two sizes, the min and max buttons
;the sky fixed in the world, so it goes by as the run goes round the
;ring, set once so the Pillars are in the ring's plane but a little to the
;left: at the start of a lap they are ahead and up, +pillars_rise, and
;+pillars_aside to the left, and each lap they rise ahead, go over and
;set behind. The world's way that is the Pillars', and two square to it,
;and the sky's three they are, (sky-to) and (sky-from)
(defq +pillars_rise (n2d 0.35) +pillars_aside (n2d 0.2))
(defq *sky_frame* (progn
	(defq e (doubles (neg (sin +pillars_rise)) (cos +pillars_rise) +double_0)
		d (vec-norm (nums-add (nums-scale e (cos +pillars_aside)) (doubles +double_0 +double_0 (neg (sin +pillars_aside)))))
		u3 (vec-norm (nums-sub (const (doubles +double_0 +double_0 +double_1)) (nums-scale d (third d))))
		u2 (vec-cross-3d u3 d)
		c (vec-norm (vec-cross-3d pillars_at (const (doubles +double_0 +double_1 +double_0))))
		b (vec-cross-3d c pillars_at))
	(list d u2 u3 pillars_at b c)))

(defun sky-to (v)
	; (sky-to v) -> doubles
	;a way in the world as the sky has it
	(bind '(u1 u2 u3 a b c) *sky_frame*)
	(nums-add (nums-add (nums-scale a (nums-dot u1 v)) (nums-scale b (nums-dot u2 v))) (nums-scale c (nums-dot u3 v))))

(defun sky-from (v)
	; (sky-from v) -> doubles
	;a way in the sky as the world has it
	(bind '(u1 u2 u3 a b c) *sky_frame*)
	(nums-add (nums-add (nums-scale u1 (nums-dot a v)) (nums-scale u2 (nums-dot b v))) (nums-scale u3 (nums-dot c v))))

;the world's three axes in the sky, for the shaders to turn a way to it
(defq *sky_axes* (list (list 'sky_x (sky-to (const (doubles +double_1 +double_0 +double_0))))
	(list 'sky_y (sky-to (const (doubles +double_0 +double_1 +double_0))))
	(list 'sky_z (sky-to (const (doubles +double_0 +double_0 +double_1))))))

;the sizes of the view, max a size up, min a size down
;16 by 9, as tall as 4 by 3 of 640, 1024 and 1280 wide
(defq +sizes ''((854 480) (1366 768) (1706 960)) +small ''(854 480))

(defq +timer_rate (/ 1000000 60) +three_fifths (n2d 0.6)
	;how many times what this task took over a frame till the next, so it
	;has a quarter of its node at most, half when the GPU draws the frames
	+pace 4 +pace_gpu 2
	;how high the frame is at a distance of 1, and how near and far it sees;
	;where the trench fades into the dark, out to a quarter of the ring
	+spread_y +double_1/2 +near +double_1 +far (n2d 16000)
	+fade_near (n2d 3800) +fade_far (* +ring_radius (const (n2d 1.41)))
	;how fast the craft goes, how deep in the trench it flies, how far it may
	;go to a side or up or down of that, and how far from the walls; how
	;stiff the spring that takes it where it is steered
	+cruise (n2d 170) +speed_least (n2d 140) +speed_most (n2d 200)
	;how fast the throttle moves the speed, a second, held, a turn of the
	;wheel's worth, and how fast it eases back to cruise let go
	+throttle_rate (n2d 60) +wheel_step (n2d 12) +throttle_ease (n2d 0.6) +fly_drop (* +trench_deep (const (n2d 0.55))) +keep_off (n2d 4) +spring_k (n2d 4)
	;how high over the lip the craft may climb, to fly over what crosses
	+fly_high (n2d 14)
	;the autopilot's wander about all the section, across and from low in
	;the trench to over the lip, two swings each of so many metres along
	;the ring, the seed's, and how much of each
	+wander_long (n2d 2900) +wander_short (n2d 1100) +wander_long_part (n2d 0.6) +wander_short_part (n2d 0.55)
	;over the face or in the trench, by what is left to shoot ahead, (auto-over?):
	;how far ahead it looks, how much more a turret or catwalk counts than a
	;marked building, so a lap of none blown up is flown as long over as in at
	;the normal level, how sure it may be at most of either, how far it keeps to
	;its pick at least and how much more by chance, and the wander's span in
	;each, from so much of the way over the lip and from so far under it;
	;which, and how far yet till it picks again
	+half_look (n2d 800) +half_trench (n2d 2.2) +half_sure (n2d 0.85) +half_hold (n2d 400) +half_hold_more (n2d 400)
	+half_lip (n2d 0.35) +half_under (n2d 7) auto_over :nil auto_left +double_0
	;on rails, you shoot: the band flown in, 0 over the lip, 1 under it, 2
	;on the floor, each's height; the third of the picture the
	;pointer is in, and how long it has been there, the band it picks once
	;there so long, unless firing, the guns held or let go of so lately or
	;a bomb launched so lately; across, the pointer's place eased to over so long, firing or
	;not, and how far the rail leans to it; and how much where the craft
	;is counts in picking its way past what crosses, (box-between)
	aim_band :nil +band_high (doubles (* +fly_high (const (n2d -0.6))) (n2d 7) (- +trench_deep (n2d 6)))
	aim_third :nil aim_third_time +double_0 +aim_third_hold (n2d 0.6) +aim_let_go (n2d 0.5)
	+aim_bombed +double_1 aim_quiet +double_0 aim_across :nil +aim_across_ease +double_1 +aim_lean (n2d 0.6)
	+aim_stay (n2d 0.25)
	;how far ahead the far point is, the trench's middle at the craft's
	;usual depth, held where it is in the view as the craft moves about the
	;trench
	+view_far (n2d 1300)
	;how many chunks ahead are asked for and drawn, a quarter of the ring
	;and one more, and behind
	+ahead (inc (/ +ring_chunks 4)) +behind 2
	+trench_vertex (cat *app_root* "trench_vertex.shader") +trench_lit (cat *app_root* "trench_lit.shader")
	sky_files (list "lib/gpu/shaders/sky_vertex.shader" "lib/gpu/shaders/space_sky.shader")
	;the sun's map, lib/gpu/sun.inc, a pass of each frame the GPU draws, of
	;what stands in the trench and on the face for their shade: its files,
	;how many pixels across, how many chunks ahead are drawn into it and how
	;far ahead a part, and how far behind, how far across, how deep along the sun's way, and
	;how far ahead of the craft its middle is, of its size; how far out
	;from a face it is looked up, in its pixels; a picture of none for the
	;frames not the GPU's
	sun_files (list (cat *app_root* "trench_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	+sun_texels 4096 +sun_chunks 5 +sun_reach (n2d 640) +sun_behind (n2d -100) +sun_size (n2d 600) +sun_deep (n2d 1200) +sun_ahead (n2d 0.4) +sun_push (n2d 1.5)
	sun_blank :nil
	turret_files (list (cat *app_root* "part_shade_vertex.shader") (cat *app_root* "turret_lit.shader"))
	;what each frame gives the parts lit by the sun, their pictures, the
	;sky's and the sun's map, and where they are in the map
	part_maps :nil part_lens :nil part_push :nil
	;a part placed by its matrix drawn from the sun into its map
	part_sun_files (list (cat *app_root* "part_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	;the meshes, by their numbers, the chunks from +mesh_chunk on, and
	;those of this trench from chunk_ids: a number is the render's for one
	;mesh as long as it lasts, lib/gpu/render_farm.inc, so each trench's
	;chunks have numbers of their own, those of the last let go of; the
	;buildings beside a chunk each time they are made a number of their own
	;from +mesh_build on, mesh_next the next
	+mesh_sky 1 +mesh_hub 3 +mesh_turret_base 4 +mesh_turret_head 5 +mesh_shaft 10 +mesh_chunk 100
	+mesh_build 0x10000 chunk_ids :nil mesh_next +mesh_build
	;the buildings beside each chunk, ring.inc's (ring-buildings), the
	;number of the mesh of each chunk's, :nil till it comes, the hits each
	;has taken and those blown up, a list a chunk
	build_list :nil build_ids :nil build_hits :nil build_fallen :nil
	;a target falling, each (mesh foot up across high born next): sunk into
	;the face in so many seconds, shaking so far, blasts up what stands
	;each so often till it is down
	;how much longer and brighter the flash of one blown up is than a
	;bolt's, how many bursts more it makes, and how much bigger and faster
	;its debris, and how far off it is heard
	+fall_flash_life +double_6 +fall_flash_bright +double_8 +fall_bursts 10 +fall_scale +double_3 +fall_heard (n2d 2000)
	collapses (list) +collapse_time (n2d 1.2) +collapse_shake (n2d 0.35) +collapse_every (n2d 0.06)
	;the wall turrets of the trench, ring.inc's (ring-turrets), whether
	;their two meshes have come; how big, how far out from the wall its
	;middle is, its base's plate on the wall, and the head from that, the
	;range they are drawn in, behind and ahead, and they
	;track the craft in; their tones
	turrets :nil turret_had (list :nil :nil) +turret_size +double_5 +turret_mount (n2d 0.9) +turret_out (n2d 0.05)
	;how high one on the floor stands and how far either side, to fly round,
	;and how high its base, all that is left once it is blown up
	+floor_turret_high (n2d 8) +floor_turret_half (n2d 3.5) +floor_base_high +double_4
	+turret_behind (n2d -80) +turret_ahead (n2d 900) +track_near (n2d 15) +track_far (n2d 650)
	;how fast a head turns, a second, how near its aim it must be to fire,
	;and how far back up the trench one at rest looks
	+turret_turn (n2d 0.9) +turret_true (n2d 0.9975) +turret_rest_back (n2d 0.4)
	+base_tone (doubles (n2d 0.5) (n2d 0.52) (n2d 0.55)) +head_tone (doubles (n2d 0.42) (n2d 0.44) (n2d 0.47))
	+wreck_tone (doubles (n2d 0.08) (n2d 0.07) (n2d 0.07))
	;the warning beacons shot out this lap, left row's then right's; how near
	;a bolt puts one out; drawn from so far behind to so far ahead; the
	;window of each row the shaders are told of, how many and from how many
	;behind; the reflector's tone, the lamp's colour and how it flares as
	;its beam comes round to the eye; when you shoot, the cone ahead a shot is
	;bent to a target in
	beacons_dark :nil +hit_beacon (n2d 1.8) +beacon_behind (n2d 60) +beacon_ahead (n2d 420)
	+beacon_window 20 +window_behind 6 +reflector_tone (doubles (n2d 0.75) (n2d 0.74) (n2d 0.7))
	+beacon_lamp (doubles +double_1 (n2d 0.5) (n2d 0.08)) +flare_tight (n2d 12)
	+lamp_half +double_1 +reflector_half (n2d 1.7) +reflector_thick (n2d 0.25) +reflector_back (n2d 1.35)
	;when you shoot, the sight: the pointer's way from the eye and the place it
	;points at, where a bolt is fired to; how far that is at most, past the
	;ring, as far as a bolt goes; how far from the eye the sight is drawn,
	;its arms' gap, length and thickness in pixels, and its colour
	sight :nil +sight_far (n2d 4000) +sight_at +double_6
	;a hit on the craft: the edges of the view flare red, so many pixels
	;deep at the hit, fading as the shield's flash does
	+hit_edge (n2d 12) +hit_colour (doubles (n2d 0.7) (n2d 0.07) (n2d 0.03))
	;the charges of the guns and the bombs, 0 to 1: what a shot takes of
	;its charge, how long after the last it begins to come back and how
	;fast then, a second, the guns' far sooner; their bars along the top of
	;the view, the guns' in from the left, the bombs' from the right, so
	;long of its width, so thick and so far in from its edges, pixels, red
	;to a quarter, amber to a half, green over, dark where it is spent
	laser_charge +double_1 bomb_charge +double_1
	+laser_cost (n2d 0.06) +laser_pause (n2d 0.25) +laser_back (n2d 0.35)
	+bomb_cost (n2d 0.34) +bomb_pause +double_1/2 +bomb_back (n2d 0.08)
	+bar_long (n2d 0.3) +bar_thick (n2d 7) +bar_in (n2d 18)
	+bar_red (doubles +double_1 (n2d 0.1) (n2d 0.05)) +bar_amber (doubles +double_1 (n2d 0.6) (n2d 0.05))
	+bar_green (doubles (n2d 0.15) +double_1 (n2d 0.25)) +bar_spent (doubles (n2d 0.07) (n2d 0.07) (n2d 0.09))
	+sight_gap +double_10 +sight_arm (n2d 14) +sight_thick +double_2 +sight_colour (doubles (n2d 0.35) +double_1 (n2d 0.55))
	;each turret's state, alive, when it last fired, seconds, and how hot
	turret_state :nil
	;the catwalks, ring.inc's (ring-catwalks), each (along top bottom
	;standing), to be blown up, marked so in their tones, the deck amber
	;and the rails pale; how far behind and ahead they are drawn, how thick
	;a rail is drawn, and how many bursts along one blown up
	catwalks (list) +catwalk_behind (n2d 60) +catwalk_ahead (n2d 1600) +rail_seen (n2d 0.12)
	+catwalk_tone (doubles (n2d 0.85) (n2d 0.58) (n2d 0.12)) +rail_tone (doubles (n2d 0.8) (n2d 0.8) (n2d 0.76))
	+catwalk_bursts 5
	;the bolts flying, each (from way speed born kind): where it was fired
	;from, its way, how fast, when, seconds, :craft, :turret or :fighter; the flashes
	;of turrets blown up, each (at born); the shield's flash, 0 to 1; when
	;the craft last fired, and from which of its guns; the sounds, sounds.inc's
	bolts (list) flashes (list) shield +double_0 craft_fired +double_0 craft_gun 0 sounds :nil
	;the buttons held over the picture, the left firing when you shoot; a first
	;press says which by its number, 3 the right, a move with them down by
	;bits, as the window gives them
	firing :nil pressed 0 +left_button 1 +right_button 4
	;how hard the fight is, 0 easy, 1 normal, 2 hard: how much more or less
	;often the turrets fire, the fighters come and the salvoes come; and
	;the one picked, taken up when the run is next started
	level 1 level_picked 1 *level_fire* (list (const (n2d 1.6)) +double_1 +three_fifths)
	*level_waves* (list +double_2 +double_1 +three_fifths)
	*level_salvo* (list (const (n2d 1.7)) +double_1 (const (n2d 0.55)))
	+mesh_bolt 6 bolt_files (list (cat *app_root* "part_vertex.shader") (cat *app_root* "bolt_lit.shader"))
	lamp_files (list (cat *app_root* "part_vertex.shader") (cat *app_root* "beacon_lit.shader"))
	;the bolts: the craft's and a turret's speed, how long a bolt flies,
	;seconds, how long and wide each is drawn, its colour, a fighter's its
	;own, green; how often the
	;craft fires and how far out its wings' guns are; how near and far a
	;turret fires from and how often; how near a bolt must pass to hit a
	;turret's head and the craft; a flash's life and brightness, a bolt's
	;light, the shield's fade, a second, and a turret's cooling
	+craft_bolt_speed (n2d 1000) +turret_bolt_speed (n2d 420) +bolt_life (n2d 1.6)
	+craft_bolt_long (n2d 24) +turret_bolt_long (n2d 16) +craft_bolt_wide +double_1/2 +turret_bolt_wide (n2d 0.7)
	+craft_bolt_colour (doubles (n2d 0.3) (n2d 0.6) +double_1) +turret_bolt_colour (doubles +double_1 (n2d 0.25) (n2d 0.12))
	+fighter_bolt_colour (doubles (n2d 0.3) +double_1 (n2d 0.15))
	;a light of the trench that is none, (bolt-lights), a list, so no +name
	light_none (list +double_0 (doubles +double_0 +double_0 +double_0) +double_0 +turret_bolt_colour)
	+craft_fire_every (n2d 0.14) +aim_near (n2d 30) +aim_far (n2d 420)
	;the autopilot's pick of a marked building: how far ahead it aims at
	;one, and how much further off one counts than it is, the least, at the
	;lip or over it, and the more to the most, so deep or deeper; and its
	;laser saved up: once the charge is under the least it fires at
	;nothing but a salvo till it is back to the most, so it fires in bursts
	+build_aim_far (n2d 800) +build_pick_least (n2d 0.3) +build_pick_more +double_1/2 +build_pick_deep (n2d 20)
	+auto_save_least (n2d 0.15) +auto_save_most (n2d 0.6) auto_saving :nil
	;the building the autopilot last fired at, (k j), finished before any other
	auto_mark :nil
	;the craft's four guns, one at each wing tip, each how far to the right
	;of the cockpit and how far up, in the order they fire, crossing over
	+gun_out (n2d 5.5) +gun_up (n2d 3.5)
	*craft_guns* (list (doubles +gun_out +gun_up) (doubles (neg +gun_out) (neg +gun_up))
		(doubles +gun_out (neg +gun_up)) (doubles (neg +gun_out) +gun_up))
	+fire_near (n2d 70) +fire_far (n2d 520) +turret_fire_every (n2d 1.1)
	+hit_turret (n2d 4.7) +hit_craft (n2d 3.2) +flash_life (n2d 0.3) +flash_bright +double_8 +bolt_bright (n2d 2.5)
	+shield_fade +double_3 +cool_rate +double_2 +bolt_pixels +double_4
	;how far along either way of its middle a crossing stops a bolt, and an
	;impact's flash, how long and how bright
	+cross_thick +double_4 +impact_life (n2d 0.15) +impact_bright +double_3
	;a blast's debris: how many shards and sparks, how fast they fly at
	;least and how much more, how fast a shard spins, how big at least and
	;how much more, how long they last, a spark's length and width, and the
	;shards' metal
	+mesh_shard 7 +shards 22 +sparks 14 +debris_least (n2d 12) +debris_more (n2d 45) +spin_most (n2d 14)
	+shard_least (n2d 0.4) +shard_more (n2d 1.1) +debris_life (n2d 1.8) +spark_long +double_3 +spark_wide (n2d 0.18)
	+shard_tone (doubles (n2d 0.85) (n2d 0.86) (n2d 0.88)) +spark_colour (doubles +double_1 (n2d 0.62) (n2d 0.2))
	;the debris flying, lib/gpu/particles.inc, the shards and the sparks,
	;all of each the one draw, the mesh of a spark, and the shaders
	debris :nil +mesh_spark 2 debris_files (list +particle_vertex (cat *app_root* "debris_lit.shader"))
	;the port and the bombs: those flying, each (at velocity born turn to
	;from launched fall took), where it is, how fast, when it was launched,
	;which way it spins, 1 or -1, each the other way to the last, where it
	;is sent, from where, how, and how long it takes, (bomb-arc); when the
	;last was, and one asked for by the
	;right button; has the port been hit this lap, and how many ports in
	;all; how fast a bomb, how fast it falls to the ring, its length, width
	;and colour, how often one may
	;be launched, how far off it may be sent at most, short of the sight's
	;reach so one is never sent at the sky, and how far it goes at its own
	;speed, sent faster beyond, how near ahead the autopilot bombs a target
	;building, beyond its guns', when it last looked for one, how near it bursts by what it passes, and
	;how far
	;its blast reaches, how many more bursts of debris it makes and their
	;shards and sparks; from how
	;near and far ahead the port is
	;made for, and the autopilot launches; how near it must come to hit;
	;the port's glow, its colour and how fast it pulses
	bombs (list) bomb_turn_way +double_1 bomb_fired +double_0 bomb_looked +double_0 bomb_asked :nil port_done :nil ports_hit 0 +bomb_speed (n2d 300) +bomb_fall (n2d 22)
	+mesh_bomb 8 +bomb_spin (n2d 9) +bomb_body (n2d -0.3) +bomb_tail (n2d -0.85) +bomb_end (n2d 0.55)
	+bomb_long +double_5 +bomb_wide (n2d 1.2) +bomb_colour (doubles +double_1 (n2d 0.55) (n2d 0.15))
	+bomb_every +double_1/4 +bomb_far (n2d 1900) +bomb_lob_far (n2d 600) +bomb_build_near (n2d 800) +bomb_near +double_6 +bomb_reach (n2d 70) +bomb_bursts 6 +burst_shards 6 +burst_sparks 4
	+launch_near (n2d 150) +launch_far (n2d 300) +port_hit (n2d 7)
	;the turret the autopilot keeps for a bomb, its guns leaving it be, how
	;near and far ahead one it bombs is, and the bombs it keeps for the
	;port; only one of a cluster, so many live within so far of it, the bomb
	;sent at their middle
	bomb_mark :nil +bomb_auto_near (n2d 120) +bomb_auto_far (n2d 300) +bomb_kept +double_1
	+cluster_least 3 +cluster_reach (n2d 30)
	+port_colour (doubles +double_1 (n2d 0.35) (n2d 0.1)) +port_pulse +double_4
	;the port shown as it comes: from how far ahead, its beam of light up
	;from it, how high, wide and bright, and its mark on the view, so many
	;pixels out from it and its corners' arms so long
	+port_warn (n2d 2000) +beam_high (n2d 500) +beam_wide (n2d 2.5) +beam_bright (n2d 0.85) +port_mark (n2d 24) +port_tick (n2d 12)
	;the barrages from out of view: the strikes coming, each (at across
	;along due from): where, across the trench and along it, when it lands,
	;and where in the sky it came from; how high over the face that is and
	;how far to the side; when the next is fired; how long a salvo takes to
	;come down, how far ahead it falls and how much further, how spread
	;along, the places across it may fall, how long between salvoes and how
	;much more, how near a strike hurts, its bolt's length and width and
	;colour, the mark's radius and colour, how far ahead the autopilot
	;slides to the gap
	+salvo_high (n2d 1400) +salvo_side (n2d 700)
	strikes (list) next_salvo +double_10 +salvo_time +double_3 +salvo_ahead (n2d 650) +salvo_more (n2d 300)
	+salvo_spread (n2d 40) *salvo_lanes* (list (* +trench_wide (const (n2d -0.36))) (* +trench_wide (const (n2d -0.18))) +double_0
		(* +trench_wide (const (n2d 0.18))) (* +trench_wide (const (n2d 0.36))))
	+salvo_every (n2d 18) +salvo_every_more (n2d 12) +strike_near +double_8
	+strike_long (n2d 60) +strike_wide +double_3 +hit_strike (n2d 7) +strike_colour (doubles +double_1 (n2d 0.2) (n2d 0.06))
	;our orbital fire, called down on a green building painted: each call
	;(k j due bolts), each bolt (to from); how long it takes to land, how
	;many bolts, how high over the building they come from and how far to
	;the side, and their colour; called only if it will be seen landing,
	;(call-seen?), else not yet;
	;those hit, a target or green, each (k j), their bands back once so far
	;behind and not brought down; how far ahead at least the autopilot
	;paints one
	calls (list) painting (list) +paint_behind (n2d -30) +call_time (n2d 0.8) +call_bolts 4 +call_high (n2d 1000) +call_side (n2d 300)
	+call_colour (doubles +double_1 (n2d 0.85) (n2d 0.2)) +call_bright +double_5
	+call_paint_near (n2d 500)
	;the fighters: each (along across depth across_speed depth_speed phase
	;born fired kind side drop flyby pass), kind :trench down it, :face low
	;over the station's face, among its buildings, on a side, or :drop going
	;over the lip into the trench, how far ahead of the craft it does, :nil
	;never; flyby which of the three fly-bys it is heard by, and pass :nil
	;before it is heard, (voice loud pan) while it is, :t after;
	;their mesh and whether it has come; when the next wave comes, how
	;often and how much more, how far ahead they come from and how far
	;apart, how fast; down the trench how far they weave across and up and
	;down and how fast; over the face how far out from the lip and how far
	;they weave, how high, the highest they plan through the buildings, how
	;high going over the lip, how far ahead they look, in the trench and
	;over the face, how stiffly they turn, and how far ahead of
	;the craft they drop at least and how much more; how big, how near and
	;far they fire from and how often, how far straight on ahead of the
	;craft they aim at least, how many aim at it, how near a bolt must pass to hit
	;one, its metal's tone and the light of its own; the trails of their engines, specks left behind
	;them, lib/gpu/particles.inc, faint and seen through: their mesh, how
	;long one lasts, how big, the least pixels across, so a speck is seen
	;far off, how much of what is behind it one hides at most, their
	;shaders and their colour
	trail :nil +mesh_trail 40 +trail_life (n2d 0.6) +trail_size (n2d 0.9) +trail_pixels +double_3 +trail_most +double_1
	trail_files (list +particle_vertex (cat *app_root* "trail_lit.shader"))
	+trail_colour (doubles (n2d 0.55) (n2d 0.75) +double_1)
	;the bomb's motor's trail, the fighters' but half as long, its specks
	;so close they make one line however far off it is seen, and so many a
	;frame at most
	bomb_trail :nil +bomb_trail_life (* +trail_life +double_1/2) +bomb_trail_apart (* +trail_size +double_1/2) +bomb_trail_most 24
	fighters (list) +mesh_fighter 9 fighter_had :nil next_wave (const (n2d 14)) +wave_every (n2d 22) +wave_more (n2d 10)
	+fighter_from (n2d 3000) +fighter_apart (n2d 80) +fighter_speed (n2d 120) +weave_across +double_7 +weave_rate (n2d 1.3)
	+weave_depth +double_8 +weave_depth_rate (n2d 0.9) +fighter_mid (n2d 18)
	+face_out (n2d 28) +face_weave (n2d 15) +face_low (n2d -16) +face_roof (n2d -45) +fighter_over (n2d -8)
	+fighter_look (n2d 300) +face_look (n2d 600) +fighter_spring +double_7 +drop_least (n2d 600) +drop_more (n2d 500) +fighter_size +double_6
	+fighter_fire_near (n2d 80) +fighter_fire_far (n2d 900) +fighter_past (n2d 25) +fighter_true +double_1/8 +fighter_fire_every (n2d 0.8) +hit_fighter +double_6
	+fighter_tone (doubles (n2d 0.95) (n2d 0.95) (n2d 0.97)) +fighter_own (n2d 0.35)
	;how far into each fly-by it is loudest, seconds, so it is started that
	;long before its fighter passes the craft, how far its fighter moves
	;across the ears, of 255, before its voice is moved, and the fly-by the
	;next fighter has, each the next in turn, so a wave's all differ
	+flyby_loudest (doubles (n2d 1.36) (n2d 0.97) (n2d 2.26)) +flyby_pan_step 8 flyby_next 0
	;the stray rocks out of space: each (from velocity axis spin radius
	;shape born), :nil once gone; their meshes, which have come; when the
	;next strays in, how often and how much more, how long one takes to
	;cross, how far ahead of the craft it crosses the ring at least and how
	;much more, how far across, how high at least and how much more, how
	;many dive and how steeply at most, how fast at least and more, how big at least and
	;more, how far apart those of a group, its tone and light of its own
	rocks (list) +mesh_rock 30 rock_had (list :nil :nil :nil) next_rock +double_9 +rock_every +double_8
	+rock_more +double_8 +rock_life (n2d 16) +rock_ahead (n2d 150) +rock_ahead_more (n2d 350) +rock_across (n2d 60)
	+rock_high +double_10 +rock_high_more (n2d 110) +rock_divers (n2d 0.4) +rock_dive (n2d 0.35) +rock_speed (n2d 70) +rock_speed_more (n2d 110)
	+rock_least +double_10 +rock_more_r (n2d 20) +rock_apart (n2d 90)
	+rock_tone (doubles (n2d 0.55) (n2d 0.5) (n2d 0.43)) +rock_own (n2d 0.25)
	;the dust a rock sheds as it flies, grains as those it breaks into:
	;how long one lasts, how likely a rock sheds one a frame, how much of the
	;rock's speed it keeps, so it falls behind, how fast it drifts off,
	;how big, of a rock's size over 10, and the least pixels across it is,
	;half
	rock_dust :nil +dust_life (n2d 2.5) +dust_shed +double_1/2 +dust_keep (n2d 0.6) +dust_drift +double_2 +dust_size (n2d 0.55) +dust_pixels +double_1/2
	;the grains a rock breaks into, Space's, specks of rock,
	;lib/gpu/particles.inc, all the one draw: their mesh, shaders, how
	;long they last and how many of a rock; how fast they are thrown out
	;at least and how much more, a few that fast and most slower, and how
	;big, all of a rock's size over 3
	grains :nil +mesh_grain 42 grain_files (list +particle_vertex +particle_grain) +grain_life (n2d 2.5)
	+rock_grains 160 +grain_throw +double_4 +grain_throw_more +double_6 +grain_least +double_1/5
	+grain_spread (n2d 0.8) +grain_size (n2d 0.25)
	+mark_radius +double_4 +mark_colour (doubles +double_1 (n2d 0.08) (n2d 0.04)) +gap_look (n2d 450)
	+second (n2d 1000000) +channel_most (n2d 255)
	;the trench: its name and seed, its sun; which chunks of it have come;
	;the farm making them
	name "first light" seed 0 sun :nil had :nil jobs :nil
	;the spokes' shafts and the hub, which have come, and what crosses the
	;trench, ring.inc's (ring-crossings); how far behind what crosses is
	;kept out of, and how far its middle is kept from, above and under and either side,
	;past its wings' tips and fins, +gun_out and +gun_up; how far across or
	;up it can move for each metre on, to dodge, how far ahead the autopilot
	;looks, and how near along what crosses is one group
	shafts_had :nil hub_had :nil crossings :nil +cross_behind (n2d -12)
	+cross_keep +double_4 +cross_side (n2d 7) +dodge_reach (n2d 0.07)
	+plan_look (n2d 480) +group_gap (n2d 30)
	;how far past the face the ring's band reaches, for the station in its
	;own metal
	+band_more (n2d 50)
	;the sky's map, its size, and the sheets of the plates' designs, the bump
	;and the paint
	sky_map :nil sky_pixels :nil panel_bump :nil panel_paint :nil
	;the run: how far along the ring, where in the section, across and down,
	;and how fast that moves, the view, cockpit or behind, and how far the
	;camera is from the one to the other, 0 the cockpit to 1 behind; who
	;flies and shoots, the modes in the order of their buttons: :auto the
	;autopilot both, :aim it flies and the pointer shoots; and where the
	;pointer is
	along +double_0 cx +double_0 cy +fly_drop cvx +double_0 cvy +double_0
	;whether it flies, or is held where it is, its clock stopped too
	flying :t
	;how fast it goes, the keys held, and how long since the throttle was
	;touched, seconds
	speed +cruise held (list) touched +double_0
	;the engine, a loop of a recording played at the pitch of the speed,
	;lib/audio/loop.inc, louder and echoing down in the trench: its file,
	;rate, peak, how loud in the cockpit, how much echo, and how its pitch
	;goes with speed
	engine :nil +engine_file "media/sounds/engines/thrust.wav" +engine_rate 22050 +engine_peak (n2d 14000)
	+engine_loud (n2d 0.35) +engine_echo (n2d 0.35)
	;the surge as the speed changes: how loud more at most, and how fast it
	;follows and fades
	surge +double_0 +surge_most +double_1/2 +surge_follow +double_6
	mode :auto modes '(:auto :aim) stick :nil
	select :nil id :t render :nil frames 0 since (pii-time) began (pii-time) frame_last (pii-time)
	given 0 frame_took 0 due 0
	want +small size +small shown :nil zoom 0
	sub_frames 1 ladder :nil detail 0 +rate_least 28 +rate_most 50
	;the GPU's ladder below the sub-frames' rungs, how many rungs of its
	;own, detail 1 down, and from which the parts are no longer shaded by
	;the sun's map, though they still cast their shadows
	+detail_rungs 1 +parts_plain 1
	music :nil music_on :t
	*config* :nil +config_version 100 +config_file (cat (get :home *env*) "trench.tre"))

(defun make-canvas (size)
	; (make-canvas size) -> canvas
	;only ever shown, every frame of it the render's, so it has no pixmap,
	;+canvas_flag_free; opaque, black till the first
	(bind '(w h) size)
	(.-> (Canvas w h 1 +canvas_flag_free)
		(:set_flags +view_flag_opaque +view_flag_opaque)))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Trench" (+sym_close +sym_max +sym_min) +event_close)
	;the trench by its name, any name; the flight, held and let go; who
	;flies; the music, the song last, cut off where the row ends; the bars
	;of tools each the other toolbar colour from the last, the first the
	;other from the row's
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-textfield *name* (:paper +argb_white :font :font_body :hint_text "any name..." :clear_text "" :min_width 110)) :connect +event_name)
		(ui-tool-bar *fly* (:paper :paper_toolbar2)
			(ui-buttons (+sym_run_hold) +event_fly))
		(. (ui-radio-bar *mode* (+sym_full_auto +sym_semi_auto)) :connect +event_mode)
		(. (ui-radio-bar *level* (+sym_level_easy +sym_level_normal +sym_level_hard) (:paper :paper_toolbar2)) :connect +event_level)
		(ui-grid *music* (:grid_height 1 :paper :paper_toolbar :font :font_symbol)
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_prev))
		(ui-label *status* (:text "..." :font :font_body)))
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first +small) :min_height (second +small))
		(ui-element *canvas* (make-canvas +small))))

(ui-tool-tips *mode* '("autopilot" "it flies, you shoot"))
(ui-tool-tips *level* '("easy" "normal" "hard"))
(ui-tool-tips *music* '("prev" "play" "next"))

(defun streak-side (to way)
	; (streak-side to way) -> doubles
	;the unit side of a streak along way seen from the eye, square to both
	;the line to it and its way; any side square to way where the two are one
	;line, a bolt of your own seen from the cockpit
	(vec-unit (vec-cross-3d to way)
		(vec-unit (vec-cross-3d way (const (doubles +double_1 +double_0 +double_0)))
			(const (doubles +double_0 +double_1 +double_0)))))

(defun chunk-ahead (k)
	; (chunk-ahead k) -> num
	;how many chunks chunk k is ahead of the craft, round the ring
	(defq here (n2i (/ along +chunk_long)))
	(% (+ (- k here) +ring_chunks +behind) +ring_chunks))

(defun jobs-order ()
	;the chunks not yet made, the nearest ahead first
	(. jobs :order (# (if (>= (defq k (getf %0 +chunk_num)) +shaft_job) -1 (chunk-ahead k)))))

(defun turrets-set ()
	;the trench's turrets at the level, all standing, none kept for a bomb;
	;those on the floor among what crosses, so they are flown round, and
	;a catwalk blown up not
	(setq turrets (ring-turrets seed level) bomb_mark :nil
		turret_state (map (lambda (&ignore) (list :t +double_0 +double_0 :nil :nil)) turrets)
		crossings (filter (lambda ((a t &ignore))
				(notany (lambda ((at top & standing)) (and (not standing) (= a at) (= t top))) catwalks))
			(ring-crossings seed)))
	(each (lambda ((at side depth across))
			(if (= side +double_0)
				(push crossings (list at (- depth +floor_turret_high) depth
					(- across +floor_turret_half) (+ across +floor_turret_half)))))
		turrets)
	(setq crossings (sort crossings (lambda (a b) (if (< (first a) (first b)) -1 1)))))

(defun trench-set (new_name)
	;the trench of a name: its seed and sun, the chunks it has none
	;of yet, numbers of their own, the last's let go of, and a farm to
	;make them, the nearest ahead first
	(when chunk_ids
		(each (lambda (got) (if got (. render :unmesh (+ chunk_ids (!))))) had)
		(each (lambda (id) (if id (. render :unmesh id))) build_ids)
		(each (lambda (c) (. render :unmesh (first c))) collapses))
	(setq chunk_ids (if chunk_ids (+ chunk_ids +ring_chunks) +mesh_chunk))
	(setq name new_name seed (rnd-name-seed name) sun (ring-sun seed)
		had (map! (const (lambda () :nil)) '() 0 +ring_chunks)
		build_ids (map! (const (lambda () :nil)) '() 0 +ring_chunks)
		build_list (map! (lambda () (ring-buildings seed (!))) '() 0 +ring_chunks)
		build_hits (map (lambda (b) (map (const (lambda (&ignore) 0)) b)) build_list)
		build_fallen (map! (const list) '() 0 +ring_chunks) collapses (list)
		strikes (list) calls (list) painting (list) fighters (list) rocks (list) bolts (list) flashes (list) ports_hit 0
		shafts_had (map! (const (lambda () :nil)) '() 0 +spokes) hub_had :nil
		beacons_dark (beacons-lit) catwalks (map (lambda ((at top bottom)) (list at top bottom :t)) (ring-catwalks seed)))
	(turrets-set)
	(. *name* :set_text name)
	;the farm, made the first time; after it the same farm, its jobs
	;dropped and its answers sent to a new mailbox, (:reply_to), so nothing
	;it was making for the last trench comes in as this one's, and its
	;children started again, as Drive's
	(cond
		(jobs
			(elem-set select +select_reply (mail-mbox))
			(. (. jobs :reply_to (elem-get select +select_reply)) :restart))
		((setq jobs (Jobs (cat *app_root* "child.lisp") (elem-get select +select_task)
			(elem-get select +select_reply) '(8 2) :t))))
	(. jobs :add (map! (lambda ()
			(setf-> (str-alloc +chunk_size) (+chunk_seed seed) (+chunk_num (!))))
		'() 0 +ring_chunks))
	;the spokes' shafts and the hub
	(. jobs :add (cat (map! (lambda () (setf-> (str-alloc +chunk_size) (+chunk_seed seed) (+chunk_num (+ +shaft_job (!)))))
			'() 0 +spokes)
		(list (setf-> (str-alloc +chunk_size) (+chunk_seed seed) (+chunk_num +hub_job)))))
	;the turret's two parts, the fighter and the rocks, those not yet come,
	;first: a new trench's restart drops any being made
	(defq parts (list))
	(each (lambda (k had) (unless had (push parts k)))
		(list +turret_job (inc +turret_job) +fighter_job +rock_job (+ +rock_job 1) (+ +rock_job 2))
		(cat turret_had (list fighter_had) rock_had))
	(if (nempty? parts)
		(. jobs :add (map (# (setf-> (str-alloc +chunk_size) (+chunk_seed 0) (+chunk_num %0))) parts)))
	(jobs-order))

(defun wander (at n)
	; (wander at n) -> -1 to 1
	;the autopilot's wander at so far along the ring, n the way of it, two
	;swings of the seed's phases, the long and the short, eased out at the
	;ends so it rests a while at the walls, the floor and over the lip
	(defq w (+ (* +wander_long_part (sin (+ (/ (* at +double_2pi) +wander_long) (* +double_2pi (rnd-hash-unit (rnd-hash seed n 71))))))
			(* +wander_short_part (sin (+ (/ (* at +double_2pi) +wander_short) (* +double_2pi (rnd-hash-unit (rnd-hash seed n 72))))))))
	(max +double_-1 (min +double_1 w)))

(defun targets-ahead ()
	; (targets-ahead) -> (face trench)
	;what is left to shoot ahead, out to +half_look, each the nearer the
	;more: on the face the marked buildings standing, a green one not
	;called; in the trench the live turrets and standing catwalks,
	;+half_trench each as much
	(defq face +double_0 trench +double_0 c (n2i (floor (/ along +chunk_long)))
		near (lambda (at)
			(defq ahead (- at along))
			(if (< ahead (neg (* +ring_round +double_1/2))) (setq ahead (+ ahead +ring_round)))
			(if (< +aim_near ahead +half_look) (- +double_1 (/ ahead +half_look)) +double_0)))
	(each! (lambda ()
			(defq k (% (+ c (!)) +ring_chunks) fallen (elem-get build_fallen k))
			(each (lambda ((at & & & & target green))
					(and (or target (and green (not (called? k (!))))) (not (find (!) fallen))
						(setq face (+ face (near at)))))
				(elem-get build_list k)))
		'() 0 (+ 2 (n2i (/ +half_look +chunk_long))))
	(each (lambda ((at &ignore) st)
			(if (first st) (setq trench (+ trench (near at)))))
		turrets turret_state)
	(each (lambda ((at & & standing))
			(if standing (setq trench (+ trench (near at)))))
		catwalks)
	(list face (* trench +half_trench)))

(defun auto-over? (dt)
	; (auto-over? dt) -> :t | :nil
	;is the autopilot over the face, not in the trench: picked again each
	;time it has flown as far as it keeps to it, over the more likely the
	;more is left to shoot there than in the trench, (targets-ahead), half
	;and half if nothing is, never quite sure, so it goes where things
	;stand, the more so as the rest are blown up
	(when (<= (setq auto_left (- auto_left (* speed dt))) +double_0)
		(bind '(face trench) (targets-ahead))
		(defq all (+ face trench) p (if (> all +double_0) (/ face all) +double_1/2))
		(setq auto_over (< (rnd-unit) (max (- +double_1 +half_sure) (min +half_sure p)))
			auto_left (+ +half_hold (* +half_hold_more (rnd-unit)))))
	auto_over)

(defun spring (x v want dt &optional k)
	; (spring x v want dt [k]) -> (x v)
	;x and how fast it moves, sprung to want, damped just enough, so stiff,
	;the craft's by default
	(setd k +spring_k)
	(defq a (- (* k k (- want x)) (* +double_2 k v)) v (+ v (* a dt)))
	(list (+ x (* v dt)) v))

(defun salvo-gap ()
	; (salvo-gap) -> :nil | (across near)
	;the lane across the trench the nearest salvo coming leaves clear, and
	;how near it is, 0 far to 1 here
	(defq best :nil)
	(each (lambda ((at lane al &ignore))
			(defq ahead (- al along))
			(and (> ahead +double_0) (< ahead +gap_look) (or (not best) (< ahead (second best)))
				(setq best (list al ahead))))
		strikes)
	(when best
		(defq al (first best) taken (map (const second) (filter (lambda (s) (< (abs (- (third s) al)) +salvo_spread)) strikes))
			lanes (filter (lambda (lane) (notany (# (< (abs (- %0 lane)) +double_1)) taken)) *salvo_lanes*))
		(if (nempty? lanes) (list (first lanes) (- +double_1 (/ (second best) +gap_look))))))

(defun free-of (free c)
	; (free-of free c) -> ((left right top bottom) ...)
	;the boxes of the section free less what crosses, c, kept clear of by
	;so much above and under and so much either side: each box it meets cut to the parts above, under and either
	;side of it
	(bind '(& top bottom from to) c)
	(defq a (- top +cross_keep) b (+ bottom +cross_keep) l (- from +cross_side) r (+ to +cross_side))
	(reduce (lambda (out box)
			(bind '(x0 x1 y0 y1) box)
			(cond
				((or (>= a y1) (<= b y0) (>= l x1) (<= r x0)) (push out box))
				(:t (if (> a y0) (push out (list x0 x1 y0 a)))
					(if (< b y1) (push out (list x0 x1 b y1)))
					(defq m0 (max y0 a) m1 (min y1 b))
					(if (> l x0) (push out (list x0 l m0 m1)))
					(if (< r x1) (push out (list r x1 m0 m1)))
					out)))
		free (list)))

(defun free-room? (box)
	; (free-room? box) -> :t | :nil
	;is a free box room enough for the craft, a little more than it is
	(bind '(x0 x1 y0 y1) box)
	(and (> (- x1 x0) +double_2) (> (- y1 y0) +double_2)))

(defun box-nearest (boxes x y)
	; (box-nearest boxes x y) -> box
	;the box nearest x y, of some
	(defq best :nil far +double_0)
	(each (lambda (box)
			(defq d (box-far box x y))
			(when (or (not best) (< d far)) (setq best box far d)))
		boxes)
	best)

(defun box-between (boxes x y cx cy stay)
	; (box-between boxes x y cx cy stay) -> box
	;the box as near x y and the craft at cx cy as can be, of some, how far
	;from the craft counted stay as much: so a plan holds while the craft
	;is where it was, not turned over by where it would wander to, but
	;given up for a way you clearly want
	(defq best :nil far +double_0)
	(each (lambda (box)
			(defq d (+ (box-far box x y) (* stay (box-far box cx cy))))
			(when (or (not best) (< d far)) (setq best box far d)))
		boxes)
	best)

(defun crossing-groups (ahead_of full)
	; (crossing-groups ahead_of full) -> ((ahead free) ...)
	;what crosses ahead, ((ahead crossing) ...) nearest first, in groups of
	;those close together along, each how far ahead its nearest is and the
	;boxes of the section, full, free of all of it: one that leaves no way
	;past all of a group starts a group of its own, so none is passed by
	(defq out (list) g :nil prev :nil)
	(each (lambda ((ahead c))
			(defq less (and prev (< (- ahead prev) +group_gap) (free-of (second g) c)))
			(if (and less (some (const free-room?) less))
				(elem-set g 1 less)
				(push out (setq g (list ahead (free-of (list full) c)))))
			(setq prev ahead))
		ahead_of)
	out)

(defun box-in (box x y)
	; (box-in box x y) -> (x y)
	;the place in a free box nearest x y, kept a metre in from its sides
	(bind '(x0 x1 y0 y1) box)
	(list (max (+ x0 +double_1) (min (- x1 +double_1) x)) (max (+ y0 +double_1) (min (- y1 +double_1) y))))

(defun box-far (box x y)
	; (box-far box x y) -> metres
	;how far x y is from a free box, 0 in it
	(bind '(bx by) (box-in box x y))
	(vec-length (doubles (- bx x) (- by y))))

(defun ring-ahead (d)
	; (ring-ahead d) -> metres
	;a way along the ring, from -half of it round to half
	(cond
		((> d (const (* +ring_round +double_1/2))) (- d +ring_round))
		((< d (const (* +ring_round +double_-1/2))) (+ d +ring_round))
		(d)))

(defun plan-way (ahead_of full tx ty cx cy stay)
	; (plan-way ahead_of full tx ty cx cy stay) -> (x y)
	;where to make for in a section, full, from cx cy wanting tx ty, past
	;what crosses ahead, ((ahead crossing) ...), in groups, those close
	;together along one, (crossing-groups); from the furthest back to the
	;nearest, where it would be moved into the free box of each nearest it,
	;so it lines up for what is further while it clears what is nearer, each
	;box as near that and where it is now as can be, (box-between), where
	;it is counted stay as much; for the nearest only a box it can get to
	;before it meets it, else the one nearest where it is
	(defq groups (crossing-groups (sort ahead_of (lambda (a b) (if (< (first a) (first b)) -1 1))) full))
	(reach (lambda (g)
			(bind '(ahead room) g)
			(defq boxes (filter (const free-room?) room) pick :nil)
			(when (nempty? boxes)
				(when (eql g (first groups))
					(defq can (filter (lambda (b) (<= (box-far b cx cy) (max +double_2 (* +dodge_reach (max +double_0 ahead))))) boxes))
					(setq pick (if (nempty? can) (box-nearest can tx ty) (box-nearest boxes cx cy))))
				(bind '(x y) (box-in (ifn pick (box-between boxes tx ty cx cy stay)) tx ty))
				(setq tx x ty y)))
		groups)
	(list tx ty))

(defun fly (dt)
	;the craft along the ring at cruise, and about the section: the
	;autopilot wandering all of it, (wander), the pointer where it points, kept off the
	;walls and the floor, and no higher than so far over the lip
	;the throttle: held up or down, or a turn of the wheel, moves the speed
	;within its range; let go, back to cruise
	(cond
		((or (find +sc_up held) (find +sc_w held))
			(setq speed (+ speed (* +throttle_rate dt)) touched +double_0))
		((or (find +sc_down held) (find +sc_s held))
			(setq speed (- speed (* +throttle_rate dt)) touched +double_0))
		((> (setq touched (+ touched dt)) +double_1/2)
			(setq speed (+ speed (* (- +cruise speed) (min +double_1 (* dt +throttle_ease)))))))
	(defq was speed)
	(setq speed (max +speed_least (min +speed_most speed))
		along (+ along (* speed dt))
		;the engine surges as the speed changes, quickening or slowing
		surge (+ surge (* (min +double_1 (* dt +surge_follow))
			(- (min +double_1 (/ (abs (- speed was)) (max (* dt +throttle_rate) +double_1/10))) surge))))
	;a lap done, the port there again, and the beacons lit
	(when (>= along +ring_round) (setq along (- along +ring_round) port_done :nil beacons_dark (beacons-lit)))
	(defq half (- (* +trench_wide +double_1/2) +keep_off) want_x +double_0 want_y +fly_drop
		;the whole of the section, across and deep, and what crosses the
		;trench a little behind to as far as the autopilot looks
		full (list (neg half) half (neg +fly_high) (- +trench_deep +keep_off))
		ahead_of (list))
	;over the face or in the trench by what is left to shoot ahead, and the
	;wander up and down in that
	(defq wx (* half (wander along 0)) t (* (+ (wander along 2) +double_1) +double_1/2)
		wy (if (auto-over? dt) (neg (* +fly_high (+ +half_lip (* (- +double_1 +half_lip) t))))
			(+ +half_under (* (- +trench_deep +keep_off +half_under) t))))
	;on rails, you shoot: the band yours, the place across the wander's
	;leaning to where the pointer has been across lately, firing or not;
	;not firing, the part of the picture the pointer stays in picks the
	;band, the top half over the lip, the quarter below under it, the
	;bottom quarter on the floor, the top the larger so a far shot lined
	;up on the curve keeps it over
	(when (eql mode :aim)
		(setq aim_quiet (if (or firing (find +sc_space held)) (max aim_quiet +aim_let_go) (max +double_0 (- aim_quiet dt))))
		(defq free (<= aim_quiet +double_0))
		(unless aim_band (setq aim_band (cond ((< cy +double_0) 0) ((< cy (const (* +trench_deep +double_1/2))) 1) (2))))
		(ifn aim_across (setq aim_across cx))
		(setq aim_across (+ aim_across (* (min +double_1 (/ dt +aim_across_ease))
				(- (if stick (* (first stick) half) wx) aim_across)))
			wx (+ wx (* +aim_lean (- aim_across wx))))
		(when stick
			(defq sy (second stick) third (cond ((> sy +double_0) 0) ((> sy (neg +double_1/2)) 1) (2)))
			(cond
				((not free) (setq aim_third :nil))
				((nql third aim_third) (setq aim_third third aim_third_time +double_0))
				((>= (setq aim_third_time (+ aim_third_time dt)) +aim_third_hold) (setq aim_band third))))
		(setq wy (elem-get +band_high aim_band)))
	(setq want_x wx want_y wy)
	(each (lambda (c)
			(bind '(at &ignore) c)
			(defq ahead (- at along))
			(if (< ahead (- +cross_behind (* +ring_round +double_1/2))) (setq ahead (+ ahead +ring_round)))
			(if (< +cross_behind ahead +plan_look) (push ahead_of (list ahead c))))
		crossings)
	;to the lane a salvo coming leaves clear
	(when (defq gap (salvo-gap))
		(setq want_x (first gap)))
	;its way through what crosses ahead, (plan-way), where it is counted
	;less on rails, you shooting, the box the band's
	(when (nempty? ahead_of)
		(bind '(tx ty) (plan-way ahead_of full want_x want_y cx cy (if (eql mode :aim) +aim_stay +double_1)))
		(setq want_x tx want_y ty))
	(bind '(x v) (spring cx cvx want_x dt))
	(setq cx (max (neg half) (min half x)) cvx v)
	(bind '(y v) (spring cy cvy want_y dt))
	(setq cy (max (neg +fly_high) (min (- +trench_deep +keep_off) y)) cvy v)
	;the engine at the pitch of the speed, its echo off the trench's walls,
	;quieter in the cockpit
	(if engine (. engine :feed (* +engine_loud (+ +double_1 (* surge +surge_most)))
		(/ speed +cruise) +engine_echo dt)))

(defun building-falls (k j seconds eye right)
	; (building-falls k j seconds eye right)
	;target j beside chunk k blown up: a flash greater than a bomb's that
	;lights all about it a while, booms heard far off, blasts up its height and bursts
	;all through it and above, as far out as it is big, and it falls,
	;(collapses-step), sunk into the face, as its stump is left: the mesh
	;of the chunk's made again, a number of its own, the last let go of
	(push (elem-get build_fallen k) j)
	(bind '(at across wide long high &ignore) (elem-get (elem-get build_list k) j))
	(bind '(o & u x) (ring-frame at))
	(defq foot (nums-add o (nums-scale x across)) mid (nums-add foot (nums-scale u (* high +double_1/2))))
	(push flashes (list mid seconds (* +fall_flash_life +flash_life) (* +fall_flash_bright +flash_bright)))
	(each (lambda (h) (blast (nums-add foot (nums-scale u (* high h))) seconds +shards +sparks +fall_scale))
		(const (doubles +double_0 +double_1/4 +double_1/2 (n2d 0.75) +double_1)))
	(defq size (* (max wide long high) +double_1/2))
	(times +fall_bursts
		(blast (nums-add mid (nums-add (nums-scale u (* high +double_1/2 (rnd-unit)))
			(nums-scale (vec-norm (doubles (- (rnd-unit) +double_1/2) (- (rnd-unit) +double_1/2) (- (rnd-unit) +double_1/2)))
				(* size (rnd-unit))))) seconds +burst_shards +burst_sparks +fall_scale))
	;its boom the orbital strike's, and its blast, heard from where it
	;stands, far further off than others
	(sounds-play sounds "boom" mid eye right +fall_heard)
	(sounds-play sounds "big" foot eye right +fall_heard)
	(. render :mesh mesh_next (ring-building-mesh seed k j) +trench_vertex)
	(push collapses (list mesh_next foot u x high seconds seconds))
	(setq mesh_next (inc mesh_next))
	(buildings-remesh k))

(defun buildings-remesh (k)
	; (buildings-remesh k)
	;the mesh of the buildings beside chunk k made again, as they stand
	;now, a number of its own, the last let go of; none till it has come
	(when (defq old (elem-get build_ids k))
		(. render :unmesh old)
		(. render :mesh mesh_next (ring-buildings-mesh seed k (elem-get build_fallen k) (elem-get build_hits k)) +trench_vertex)
		(elem-set build_ids k mesh_next)
		(setq mesh_next (inc mesh_next))))

(defun collapses-step (vertex_in pixel_in textures sun_vals seconds eye right)
	; (collapses-step vertex_in pixel_in textures sun_vals seconds eye right) -> (draws sun_draws)
	;the targets falling: each sunk the more the longer it has fallen,
	;quicker as it goes, shaken side to side, fire bursting up what still
	;stands, a boom now and then, and once down a last blast at its foot
	;and its mesh let go of; the draws of those still falling
	(defq draws (list) sun_draws (list))
	(setq collapses (filter (lambda (c)
			(bind '(id foot u x high born next) c)
			(defq t (/ (- seconds born) +collapse_time))
			(cond
				((>= t +double_1)
					(blast foot seconds +burst_shards +burst_sparks)
					(push flashes (list foot seconds +flash_life +flash_bright))
					(sounds-play sounds "big" foot eye right)
					(. render :unmesh id) :nil)
				(:t
					(defq sunk (* high t t) shift (nums-add (nums-scale u (neg sunk))
						(nums-scale x (* +collapse_shake (sin (* seconds (const (n2d 41))))))))
					(when (>= seconds next)
						(defq p (nums-add foot (nums-scale u (* (- high sunk) (rnd-unit)))))
						(blast p seconds 4 8)
						(push flashes (list p seconds +flash_life +flash_bright))
						(if (< (rnd-unit) +double_1/4) (sounds-play sounds "mid" p eye right))
						(elem-set c 6 (+ seconds +collapse_every)))
					(defq sh (list (list 'shift shift)))
					(push draws (list id (cat vertex_in sh) pixel_in textures))
					(push sun_draws (list id (cat sun_vals sh) '() '() sun_files))
					:t)))
		collapses))
	(list draws sun_draws))

(defun building-at (p)
	; (building-at p) -> :nil | (k j)
	;the building standing at a place, of the chunk it is beside or either
	;next to it, which and of which chunk
	(bind '(along across depth) (ring-place p))
	(when (< depth +double_0)
		(defq c (n2i (floor (/ along +chunk_long))))
		(some (lambda (dk)
				(defq k (% (+ c dk +ring_chunks) +ring_chunks) fallen (elem-get build_fallen k))
				(some (lambda ((at bx wide long high &ignore))
						(and (not (find (!) fallen)) (< (abs (- along at)) (* long +double_1/2))
							(< (abs (- across bx)) (* wide +double_1/2)) (< (neg depth) high) (list k (!))))
					(elem-get build_list k)))
			'(0 -1 1))))

(defun building-hit (was_at now_at seconds eye right)
	; (building-hit was_at now_at seconds eye right) -> :t | :nil
	;a bolt from was_at to now_at into a building, checked at quarters of
	;its way: it ends there as on a wall, but on a target sparks and is
	;counted, a ring of its marks gone, enough of them blowing it up, more
	;the higher it is
	(when (defq got (some (lambda (t) (building-at (nums-add was_at (nums-scale (nums-sub now_at was_at) t))))
			(const (doubles +double_1/4 +double_1/2 (n2d 0.75) +double_1))))
		(bind '(k j) got)
		(bind '(& & & & high target green) (elem-get (elem-get build_list k) j))
		(push flashes (list was_at seconds +impact_life +impact_bright))
		;a green one painted, seen at any range, a band gone each hit till
		;none is left, its orbital fire called once it has taken enough,
		;(orbit-call), now or as soon as it would be seen landing
		(when (and green (not (called? k j)))
			(blast now_at seconds 2 4)
			(sounds-play sounds "small" now_at eye right)
			(defq hits (elem-get build_hits k) n (min +green_paint (inc (elem-get hits j))))
			(elem-set hits j n)
			(buildings-remesh k)
			(unless (some (lambda ((pk pj)) (and (= pk k) (= pj j))) painting) (push painting (list k j)))
			(if (>= n +green_paint) (orbit-call k j seconds eye right)))
		(when target
			(blast now_at seconds 2 4)
			(sounds-play sounds "small" now_at eye right)
			(defq hits (elem-get build_hits k) n (inc (elem-get hits j)))
			(elem-set hits j n)
			(cond
				((>= n (ring-target-hits high))
					(building-falls k j seconds eye right))
				(:t (buildings-remesh k)
					;its bands back once passed, (orbit-calls-step)
					(unless (some (lambda ((pk pj)) (and (= pk k) (= pj j))) painting) (push painting (list k j))))))
		:t))

(defun turret-falls (i)
	; (turret-falls i)
	;turret i blown up, its base left: one on the floor flown over low,
	;what crosses there no higher than the base
	(elem-set (elem-get turret_state i) 0 :nil)
	(bind '(at side depth across) (elem-get turrets i))
	(when (= side +double_0)
		(defq from (- across +floor_turret_half))
		(each (lambda (c)
				(and (= (first c) at) (= (elem-get c 3) from) (elem-set c 1 (- depth +floor_base_high))))
			crossings)))

(defun turrets-near (craft)
	; (turrets-near craft) -> ((i ahead mid head aim way up into frame) ...)
	;the turrets near enough to draw, each its number, how far ahead, its
	;middle and its head's, the way its head would aim, at the craft as it
	;comes, else out and a little back up the trench, and the frame of the
	;trench there
	(defq out (list))
	(each (lambda ((at side depth across))
			(defq ahead (- at along))
			(if (< ahead (- +turret_behind (* +ring_round +double_1/2))) (setq ahead (+ ahead +ring_round)))
			(when (and (> ahead +turret_behind) (< ahead +turret_ahead))
				(defq frame (ring-frame at)) (bind '(to tw tu tx) frame)
				;out of the wall, or up from the floor
				(defq into (if (= side +double_0) tu (nums-scale tx (neg side)))
					wall (nums-add to (nums-add (nums-scale tx across) (nums-scale tu (neg depth))))
					mid (nums-add wall (nums-scale into (* +turret_size +turret_mount)))
					head (nums-add mid (nums-scale into (* +turret_size +turret_out)))
					aim (if (and (> ahead +track_near) (< ahead +track_far))
						;at where the craft will be when a bolt gets there
						(vec-norm (nums-sub (nums-add craft (nums-scale tw (* speed
							(/ (vec-length (nums-sub craft head)) +turret_bolt_speed)))) head))
						(vec-norm (nums-sub into (nums-scale tw +turret_rest_back)))))
				(push out (list (!) ahead mid head aim tw tu into frame))))
		turrets)
	out)

(defun turrets-turn (near dt)
	; (turrets-turn near dt)
	;the live heads of the turrets near, (turrets-near), each turned from
	;where it points toward where it would aim, so fast at most, and its aim
	;made where it points; whether it is on its mark kept, it fires only then
	(each (lambda (t)
			(bind '(i & & & want &ignore) t)
			(defq st (elem-get turret_state i) held (ifn (elem-get st 3) want)
				c (max +double_-1 (min +double_1 (nums-dot held want)))
				turn (* +turret_turn dt) gap (acos c))
			(setq held (if (<= gap turn) want
				(vec-norm (nums-add (nums-scale held (cos turn))
					(nums-scale (vec-unit (nums-sub want (nums-scale held c)) want) (sin turn))))))
			(elem-set st 3 held)
			(elem-set st 4 (>= (nums-dot held want) +turret_true))
			(elem-set t 4 held))
		near))

(defun seg-near (p a b)
	; (seg-near p a b) -> double
	;how near place p is to the line from a to b
	(defq ab (nums-sub b a) ll (nums-dot ab ab)
		t (if (> ll +double_0) (max +double_0 (min +double_1 (/ (nums-dot (nums-sub p a) ab) ll))) +double_0))
	(vec-length (nums-sub p (nums-add a (nums-scale ab t)))))

(defun bolt-at (bolt seconds)
	; (bolt-at bolt seconds) -> doubles
	;where a bolt is now
	(bind '(from bway bspeed born &ignore) bolt)
	(nums-add from (nums-scale bway (* bspeed (- seconds born)))))

(defun blast (at seconds &optional shards sparks scale)
	; (blast at seconds [shards sparks scale])
	;debris thrown out from a place, shards and sparks, so many of each,
	;each its own way and speed, a shard its own spin and size, of numbers
	;at random, both so many times as fast and big
	(setd shards +shards sparks +sparks scale +double_1)
	(defq pieces (list))
	(times (+ shards sparks)
		(defq way (vec-norm (doubles (- (rnd-unit) +double_1/2) (- (rnd-unit) +double_1/2) (- (rnd-unit) +double_1/2)))
			fast (* scale (+ +debris_least (* +debris_more (rnd-unit))))
			axis (vec-norm (doubles (- (rnd-unit) +double_1/2) (- (rnd-unit) +double_1/2) (- (rnd-unit) +double_1/2)))
			spin (* +spin_most (rnd-unit)) size (* scale (+ +shard_least (* +shard_more (rnd-unit)))))
		(push pieces (particle-piece at (nums-scale way fast) axis spin (if (< (!) shards) size +spark_wide) seconds)))
	(. debris :add 0 seconds (slice pieces 0 shards))
	(. debris :add 1 seconds (slice pieces shards -1)))

(defun spin-axes (axis angle)
	; (spin-axes axis angle) -> (x y z)
	;the ways a thing turned by angle about axis has for its own x, y and z,
	;Rodrigues' turn of each
	(defq c (cos angle) s (sin angle) k (- +double_1 c))
	(map (lambda (e)
			(nums-add (nums-add (nums-scale e c) (nums-scale (vec-cross-3d axis e) s)) (nums-scale axis (* k (nums-dot axis e)))))
		(list (const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_1 +double_0))
			(const (doubles +double_0 +double_0 +double_1)))))

(defun debris-draws (view eye pixel seconds metal_in sun_world)
	; (debris-draws view eye pixel seconds metal_in sun_world) -> draws
	;the debris still flying, the shards one draw and the sparks another,
	;the GPU moving each piece, lib/gpu/particles.inc: a shard turned by its
	;spin, lit as metal and so glinting as it turns; a spark a hot streak
	;along its way, fading
	(. debris :draws seconds
		(list (list 'lens view) (list 'eye eye) (list 'pixel pixel) (list 'pixels +bolt_pixels) (list 'long +spark_long))
		(cat (list (list 'sun sun_world) (list 'tone +shard_tone) (list 'hot +spark_colour)) metal_in)
		(list sky_map) debris_files))

(defun crossed? (p)
	; (crossed? p) -> :t | :nil
	;is a place in what crosses the trench, a brace, a bridge, a catwalk or
	;a jut
	(bind '(along across depth) (ring-place p))
	(some (lambda ((at top bottom from to))
			(and (< (abs (- at along)) +cross_thick) (> depth top) (< depth bottom) (> across from) (< across to)))
		crossings))

(defun port-at ()
	; (port-at) -> doubles
	;the middle of the port, in the trench's floor
	(bind '(o & up &ignore) (ring-frame (ring-port)))
	(nums-add o (nums-scale up (neg (- +trench_deep +rim_high)))))

(defun trench-at (along across depth)
	; (trench-at along across depth) -> doubles
	;the place in the world so far along the ring, across and deep
	(bind '(o & up x) (ring-frame along))
	(nums-add o (nums-add (nums-scale x across) (nums-scale up (neg depth)))))

(defun catwalk-on? (cw along across depth)
	; (catwalk-on? cw along across depth) -> :t | :nil
	;is a place in a standing catwalk, its deck and rails
	(bind '(at top bottom standing) cw)
	(and standing (< (abs (- along at)) (+ (* +catwalk_wide +double_1/2) +double_1/2))
		(< (abs across) (* +trench_wide +double_1/2)) (< (- top +double_1/2) depth (+ bottom +double_1/2))))

(defun catwalk-crossed (from to)
	; (catwalk-crossed from to) -> catwalk | :nil
	;the standing catwalk a line from a place to a place meets, if any: a
	;bolt goes further in a frame than a catwalk is wide, so not only
	;where it is now
	(bind '(a0 x0 d0) (ring-place from))
	(bind '(a1 x1 d1) (ring-place to))
	(defq lo (- (min a0 a1) +catwalk_wide) hi (+ (max a0 a1) +catwalk_wide) span (- a1 a0))
	(some (lambda (cw)
			(defq at (first cw))
			(when (and (elem-get cw 3) (< lo at hi))
				(defq t (if (> (abs span) +hit_least) (max +double_0 (min +double_1 (/ (- at a0) span))) +double_0))
				(if (catwalk-on? cw at (+ x0 (* t (- x1 x0))) (+ d0 (* t (- d1 d0)))) cw)))
		catwalks))

(defun catwalk-break (cw seconds eye right)
	; (catwalk-break cw seconds eye right)
	;a catwalk blown up: bursts along it, a flash and a bang, and no longer
	;what crosses the trench
	(bind '(at top bottom &ignore) cw)
	(elem-set cw 3 :nil)
	(setq crossings (filter (lambda ((a t &ignore)) (nand (= a at) (= t top))) crossings))
	(defq hw (* +trench_wide +double_1/2) mid (trench-at at +double_0 bottom))
	(each! (lambda ()
			(blast (trench-at at (+ (neg hw) (* (/ (n2d (!)) (n2d (dec +catwalk_bursts))) +trench_wide)) bottom)
				seconds +burst_shards +burst_sparks))
		'() 0 +catwalk_bursts)
	(blast mid seconds)
	(push flashes (list mid seconds +flash_life +flash_bright))
	(sounds-play sounds "mid" mid eye right))

(defun catwalk-draws (view eye seconds metal_in sun_lens gpu)
	; (catwalk-draws view eye seconds metal_in sun_lens gpu) -> (draws sun_draws)
	;the standing catwalks near, each its deck and two rails, and those in
	;the sun's map drawn from it into it
	(defq out (list) sun_out (list) reach (second (ring-wall-span)))
	(each (lambda (cw)
			(bind '(at top bottom standing) cw)
			(defq ahead (- at along))
			(if (< ahead (- +catwalk_behind (* +ring_round +double_1/2))) (setq ahead (+ ahead +ring_round)))
			(when (and standing (> ahead (neg +catwalk_behind)) (< ahead +catwalk_ahead))
				(bind '(o way up x) (ring-frame at))
				;about the trench's middle, from past the one wall to past the
				;other, ring.inc's (ring-wall-span), its length along x so way
				;up and x are of the hand the mesh is, not turned inside out
				(defq msun (list 'sun (ring-sun-at sun (list o way up x))) deck (- bottom (* +catwalk_thick +double_1/2))
					span (nums-scale x (* reach +double_2)))
				(each (lambda ((half_x half_y mid tone))
						(defq m (box-at half_x half_y span mid))
						(push out (list +mesh_bolt (list (list 'model m) (list 'lens view) part_lens part_push)
							(cat (list msun (list 'tone tone) (list 'heat +double_0) (list 'glare +double_0)) metal_in)
							part_maps turret_files))
						(and gpu (< ahead +sun_reach)
							(push sun_out (list +mesh_bolt (list (list 'model m) (list 'sun_lens sun_lens)) '() '() part_sun_files))))
					(list (list (nums-scale way (* +catwalk_wide +double_1/2)) (nums-scale up (* +catwalk_thick +double_1/2))
							(trench-at at +double_0 deck) +catwalk_tone)
						(list (nums-scale way +rail_seen) (nums-scale up +rail_seen)
							(trench-at (- at (* +catwalk_wide +double_1/2)) +double_0 top) +rail_tone)
						(list (nums-scale way +rail_seen) (nums-scale up +rail_seen)
							(trench-at (+ at (* +catwalk_wide +double_1/2)) +double_0 top) +rail_tone)))))
		catwalks)
	(list out sun_out))

(defun bomb-burst (at seconds eye right)
	; (bomb-burst at seconds eye right)
	;a bomb goes off: a great flash and blast, Space's great boom heard, and
	;all within its reach blown up, turrets, beacons, catwalks, fighters,
	;rocks and salvoes' bolts, and the port if it is
	(push flashes (list at seconds (* +double_4 +flash_life) (* +double_4 +flash_bright)))
	(blast at seconds) (blast at seconds) (blast at seconds)
	;more bursts about it, out to half its reach, so it is seen as big as
	;it reaches
	(times +bomb_bursts
		(blast (nums-add at (nums-scale (vec-norm (doubles (- (rnd-unit) +double_1/2) (- (rnd-unit) +double_1/2)
			(- (rnd-unit) +double_1/2))) (* +bomb_reach +double_1/2 (rnd-unit)))) seconds +burst_shards +burst_sparks))
	(sounds-play sounds "boom" at eye right)
	(defq in (lambda (p) (< (vec-length (nums-sub p at)) +bomb_reach)))
	(each (lambda ((i & mid head &ignore))
			(defq st (elem-get turret_state i))
			(when (and (first st) (in head))
				(turret-falls i)
				(blast head seconds)))
		(turrets-near at))
	;the target buildings, each by the nearest of it to the bomb, the
	;ring's bend not minded over so short a way
	(bind '(b_along b_across b_depth) (ring-place at))
	(defq c (n2i (floor (/ b_along +chunk_long))))
	(each (lambda (dk)
			(defq k (% (+ c dk +ring_chunks) +ring_chunks))
			(each (lambda ((bat bx wide long high target green))
					(defq j (!) da (max +double_0 (- (abs (- b_along bat)) (* long +double_1/2)))
						dx (max +double_0 (- (abs (- b_across bx)) (* wide +double_1/2)))
						dd (max +double_0 b_depth (- (neg high) b_depth)))
					(and (or target green) (not (find j (elem-get build_fallen k))) (< (+ (* da da) (* dx dx) (* dd dd)) (const (* +bomb_reach +bomb_reach)))
						(if target (building-falls k j seconds eye right) (orbit-call k j seconds eye right))))
				(elem-get build_list k)))
		'(-1 0 1))
	(each (lambda ((row n & b))
			(defq i (+ n (* row +beacon_count)))
			(when (and (not (elem-get beacons_dark i)) (in (first b)))
				(elem-set beacons_dark i :t)
				(blast (first b) seconds)))
		(beacons-near (neg +bomb_reach) (+ (- (first (ring-place at)) along) +bomb_reach)))
	;a catwalk if its nearest along it is in reach
	(bind '(bat bx &ignore) (ring-place at))
	(defq hw (* +trench_wide +double_1/2))
	(each (lambda (cw)
			(bind '(cat_at & bottom standing) cw)
			(and standing (< (abs (- cat_at bat)) +bomb_reach)
				(in (trench-at cat_at (max (neg hw) (min hw bx)) bottom))
				(catwalk-break cw seconds eye right)))
		catwalks)
	(setq fighters (filter (lambda (f) (if (in (defq p (first (fighter-at f seconds)))) (progn (fighter-burst f p seconds eye right) :nil) :t)) fighters)
		rocks (filter (lambda (r) (if (in (defq p (rock-at r seconds))) (progn (blast p seconds) :nil) :t)) rocks)
		strikes (filter (lambda (st) (not (in (first (strike-at st seconds))))) strikes))
	(when (and (not port_done) (< (vec-length (nums-sub (port-at) at)) (+ +bomb_reach +port_hit)))
		(setq port_done :t ports_hit (inc ports_hit))
		(defq port (port-at))
		(blast port seconds) (blast port seconds) (blast port seconds)
		(push flashes (list port seconds (* +double_4 +flash_life) (* +double_4 +flash_bright)))
		(sounds-play sounds "boom" port eye right)))

(defun bomb-close? (at seconds)
	; (bomb-close? at seconds) -> :t | :nil
	;is a bomb at a place near enough a turret, a fighter, a rock or a
	;salvo's bolt to go off
	(defq near (lambda (p) (< (vec-length (nums-sub p at)) +bomb_near)))
	(or (some (lambda ((i & & head &ignore)) (and (first (elem-get turret_state i)) (near head))) (turrets-near at))
		(some (lambda (f) (near (first (fighter-at f seconds)))) fighters)
		(some (lambda (r) (near (rock-at r seconds))) rocks)
		(some (lambda (st) (near (first (strike-at st seconds)))) strikes)))

(defun bomb-arc (from to)
	; (bomb-arc from to) -> (vel fall took)
	;the arc of a bomb from a place that lands on another: as long in the
	;air as that is far at its speed, faster beyond +bomb_lob_far by the
	;root of how much further, so one sent far up the ring's curve is not
	;lobbed too high nor long, launched so it falls through the place then,
	;the pull of its fall the way out from the ring's axis midway between
	;the two, held for all its flight; the further, the higher it is lobbed
	(defq how_far (vec-length (nums-sub to from))
		took (/ how_far +bomb_speed (sqrt (max +double_1 (/ how_far +bomb_lob_far))))
		mid (nums-scale (nums-add from to) +double_1/2)
		fall (nums-scale (vec-norm (doubles (first mid) (second mid) +double_0)) +bomb_fall))
	(list (nums-scale (nums-sub (nums-sub to from) (nums-scale fall (* +double_1/2 took took))) (/ +double_1 took))
		fall took))

(defun bomb-clear? (from vel fall took &optional skip)
	; (bomb-clear? from vel fall took [skip]) -> :t | :nil
	;is a bomb's arc, (bomb-arc), clear of the walls and the buildings but
	;the one it is sent at, skip (k j), at tenths of its flight short of its
	;end, and of what crosses the trench
	;where it passes each, found from how far along the trench that is,
	;the bomb's way along near enough even over so short a flight
	(defq at_along (lambda (t) (nums-add from (nums-add (nums-scale vel t) (nums-scale fall (* +double_1/2 t t)))))
		start (first (ring-place from)) way_along (- (first (ring-place (at_along took))) start)
		half (* +ring_round +double_1/2))
	(cond ((> way_along half) (setq way_along (- way_along +ring_round)))
		((< way_along (neg half)) (setq way_along (+ way_along +ring_round))))
	(and (notany (lambda (f)
				(defq p (at_along (* f took)))
				(or (ring-solid? p)
					(and (defq b (building-at p)) (nand skip (= (first b) (first skip)) (= (second b) (second skip))))))
			(const (doubles (n2d 0.1) (n2d 0.2) (n2d 0.3) (n2d 0.4) (n2d 0.5) (n2d 0.6) (n2d 0.7) (n2d 0.8) (n2d 0.9))))
		(or (< (abs way_along) +double_1)
			(notany (lambda ((at &ignore))
					(defq ahead (- at start))
					(cond ((> ahead half) (setq ahead (- ahead +ring_round)))
						((< ahead (neg half)) (setq ahead (+ ahead +ring_round))))
					(defq f (/ ahead way_along))
					(and (> f +double_0) (< f +double_1) (crossed? (at_along (* f took)))))
				crossings))))

(defun bomb-building (from)
	; (bomb-building from) -> :nil | (to vel fall took k j)
	;the nearest standing marked building, +bomb_build_near ahead or more
	;and in a bomb's reach, seen from a place and with a clear arc to its
	;face toward it a third of the way up, (bomb-clear?), so a lob at a
	;tall one is seen all the way, and that arc, (bomb-arc); a green one
	;only not yet called and far enough off that our orbital fire, called
	;as the bomb lands, is seen landing, (call-seen?)
	(defq start (first (ring-place from)) half (* +ring_round +double_1/2) got :nil
		c (n2i (floor (/ (+ start +bomb_build_near) +chunk_long))) last_c (n2i (floor (/ (+ start +bomb_far) +chunk_long))))
	(while (and (not got) (<= c last_c))
		(defq k (% c +ring_chunks) fallen (elem-get build_fallen k))
		(each (lambda ((bat bx & long high target green))
				(defq ahead (- bat start))
				(if (< ahead (neg half)) (setq ahead (+ ahead +ring_round)))
				(when (and (not got) (or target (and green (not (called? k (!))))) (> ahead +bomb_build_near) (not (find (!) fallen)))
					(defq to (trench-at (- bat (* long +double_1/2)) bx (* high (const (n2d -0.33)))))
					(when (and (<= (vec-length (nums-sub to from)) +bomb_far) (ring-sight? from to))
						(bind '(vel fall took) (bomb-arc from to))
						(and (or target (call-seen? k (!) (+ took +call_time)))
							(bomb-clear? from vel fall took (list k (!)))
							(setq got (list to vel fall took k (!)))))))
			(elem-get build_list k))
		(setq c (inc c)))
	got)

(defun turret-cluster (i near)
	; (turret-cluster i near) -> (count middle)
	;the live turrets near, (turrets-near), within +cluster_reach of turret
	;i, it too, how many and their middle
	(defq at :nil n 0 sum (doubles +double_0 +double_0 +double_0))
	(each (lambda ((j & mid &ignore)) (if (= j i) (setq at mid))) near)
	(when at
		(each (lambda ((j & mid &ignore))
				(and (first (elem-get turret_state j)) (< (vec-length (nums-sub mid at)) +cluster_reach)
					(setq n (inc n) sum (nums-add sum mid))))
			near))
	(list n (if (> n 0) (nums-scale sum (/ +double_1 (n2d n))))))

(defun port-fight (near craft way up eye right seconds dt)
	; (port-fight near craft way up eye right seconds dt)
	;the bomb: launched from under the nose by the right button or M when
	;you shoot at where the sight is, or the building nearer on its way,
	;(sight-building), else straight ahead, one at a time and not
	;too often, and none at a place further than +bomb_far; by the
	;autopilot at the port as it comes in range, and at a turret ahead it
	;keeps for one while it has a bomb to spare for the port. It is lobbed
	;on an arc that falls to the ring and lands on the place it was sent
	;at, (bomb-arc), and goes off there, or sooner where it hits or passes
	;near something, (bomb-burst)
	(defq port (port-at) ahead (- (ring-port) along) asked bomb_asked)
	(setq bomb_asked :nil)
	(if (< ahead (neg +double_10)) (setq ahead (+ ahead +ring_round)))
	;the autopilot's: the port in range, else the turret it keeps for a bomb,
	;the nearest live one ahead its guns could take of a cluster of
	;+cluster_least or more, (turret-cluster), chosen while it has a bomb
	;to spare for the port, let go once it is gone, behind, or the bomb is
	;not to be had, and bombed at the cluster's middle as it comes in range
	;and in sight; from where the port is shown, +port_warn, none sent at
	;anything else, so none is still flying as it comes in range, and the
	;port bombed even so, while none flying is sent at it
	(defq port_soon (and (not port_done) (< ahead +port_warn))
		at_port (and port_soon (> ahead +launch_near) (< ahead +launch_far)
			(notany (lambda (b) (< (vec-length (nums-sub (elem-get b 4) port)) +double_1)) bombs)))
	(defq spare (>= bomb_charge (* +bomb_cost (+ +double_1 +bomb_kept))) mark :nil kept :nil)
	(each (lambda ((i at &ignore)) (if (eql i bomb_mark) (setq kept (list at (second (turret-cluster i near)))))) near)
	(unless (or (nempty? bombs) (and kept (first (elem-get turret_state bomb_mark)) (> (first kept) +bomb_auto_near) spare (not port_soon)))
		(setq bomb_mark :nil kept :nil))
	(and (eql mode :auto) (not bomb_mark) (empty? bombs) spare (not port_soon)
		(each (lambda ((i at &ignore))
				(and (first (elem-get turret_state i)) (> at +bomb_auto_near) (< at +aim_far)
					(or (not kept) (< at (first kept))) (>= (first (turret-cluster i near)) +cluster_least)
					(setq bomb_mark i kept (list at))))
			near))
	(and kept (empty? bombs) (< (first kept) +bomb_auto_far) (second kept) (ring-sight? craft (second kept))
		(setq mark (second kept)))
	;over the trench, the autopilot's at a target building further than its
	;guns take, (bomb-building), with none at a cluster, the port in range
	;nor flying, looked for no more often than +bomb_every
	(defq built :nil)
	(and (eql mode :auto) (not mark) (not port_soon) spare (empty? bombs)
			(> (- seconds bomb_fired) +bomb_every) (>= bomb_charge +bomb_cost)
			(> (- seconds bomb_looked) +bomb_every) (setq bomb_looked seconds)
			(< (third (ring-place craft)) +double_0)
			(setq built (bomb-building (nums-sub craft (nums-scale up +double_2))))
		(setq mark (first built)))
	;yours as many flying as the charge pays for, the autopilot one
	(and (or (nql mode :auto) (empty? bombs) at_port) (> (- seconds bomb_fired) +bomb_every) (>= bomb_charge +bomb_cost)
		(if (eql mode :auto) (or at_port mark) (or asked (find +sc_m held)))
		(progn
			(defq from (nums-sub craft (nums-scale up +double_2))
				to (cond (mark) ((and (eql mode :auto) at_port) port) ((and (nql mode :auto) sight) (sight-building eye (first sight) (second sight)))
					((nums-add from (nums-scale way (const (* (n2d 0.99) +bomb_far)))))))
			;none sent further than it reaches, nor by the autopilot at a
			;cluster on an arc that meets something on its way, (bomb-clear?)
			(bind '(vel fall took) (if built (slice built 1 4) (bomb-arc from to)))
			(when (and (<= (vec-length (nums-sub to from)) +bomb_far)
					(or (nql mode :auto) (not mark) built (bomb-clear? from vel fall took)))
				(setq bomb_turn_way (neg bomb_turn_way)
					bomb_fired seconds
					bomb_charge (- bomb_charge +bomb_cost))
				(push bombs (list from vel seconds bomb_turn_way to from vel fall took))
				(setq aim_quiet +aim_bombed)
				(sounds-play sounds "launch" craft eye right))))
	;each on its arc, (bomb-arc), never steered: it lands where it was
	;aimed, the port missed as easily as anything, unless it meets
	;something on the way; its motor's trail as the fighters' are, specks
	;left behind its tail, +bomb_trail_apart, so as many a frame as it
	;goes that far, back along its arc to where it was the frame before,
	;each born as it was there
	(defq puffs (list))
	(setq bombs (filter (lambda (b)
			(bind '(& & born & to from vel0 fall took) b)
			(defq t (- seconds born) at (nums-add from (nums-add (nums-scale vel0 t) (nums-scale fall (* +double_1/2 t t)))))
			(cond
				((>= t took) (bomb-burst to seconds eye right) :nil)
				((or (< (vec-length (nums-sub at port)) +port_hit)
						(ring-solid? at) (crossed? at) (building-at at) (bomb-close? at seconds))
					(bomb-burst at seconds eye right) :nil)
				(:t (elem-set b 0 at) (elem-set b 1 (defq vel (nums-add vel0 (nums-scale fall t))))
					(defq n (max 1 (min +bomb_trail_most (n2i (/ (* (vec-length vel) dt) +bomb_trail_apart)))) back (/ dt (n2d n)))
					(times n
						(defq b_t (- t (* back (n2d (!)))) b_vel (nums-add vel0 (nums-scale fall b_t)))
						(push puffs (particle-piece
							(nums-sub (nums-add from (nums-add (nums-scale vel0 b_t) (nums-scale fall (* +double_1/2 b_t b_t))))
								(nums-scale (vec-norm b_vel) +bomb_long))
							(const (doubles +double_0 +double_0 +double_0)) (const (doubles +double_0 +double_0 +double_1))
							+double_0 +trail_size (- seconds (* back (n2d (!))))))))))
		bombs))
	(if (nempty? puffs) (. bomb_trail :add 0 seconds puffs)))

(defun called? (k j)
	; (called? k j) -> :t | :nil
	;is our orbital fire called down on building j beside chunk k
	(some (lambda ((ck cj &ignore)) (and (= ck k) (= cj j))) calls))

(defun call-seen? (k j later)
	; (call-seen? k j later) -> :t | :nil
	;will building j beside chunk k be in view so many seconds later, from
	;where the craft will be then at the speed now: its near end ahead, and
	;the nearest of it to the side and up or down within the view's spread
	;for how far ahead that is, the view as wide as the frame's shape, so
	;whatever the speed, it is called only if it will be seen
	(bind '(at across wide long high &ignore) (elem-get (elem-get build_list k) j))
	(defq ahead (- at (* long +double_1/2) along (* speed later)))
	(if (< ahead (neg (* +ring_round +double_1/2))) (setq ahead (+ ahead +ring_round)))
	(and (> ahead +double_0)
		(< (- (abs (- across cx)) (* wide +double_1/2)) (* ahead (view-spread +spread_y (first size) (second size))))
		(< (max +double_0 cy (- (neg high) cy)) (* ahead +spread_y))))

(defun orbit-call (k j seconds eye right)
	; (orbit-call k j seconds eye right)
	;green building j beside chunk k painted, its bands gone, by a bomb as
	;by the guns: our orbital fire called down on it, +call_bolts bolts out
	;of the sky high over it, landing on it together after +call_time,
	;(orbit-calls-step); but none yet if it will not be seen landing,
	;(call-seen?), it waits painted, (orbit-calls-step)
	(unless (called? k j)
		(when (< (elem-get (defq hits (elem-get build_hits k)) j) +green_paint)
			(elem-set hits j +green_paint)
			(buildings-remesh k)
			(unless (some (lambda ((pk pj)) (and (= pk k) (= pj j))) painting) (push painting (list k j))))
		(when (call-seen? k j +call_time)
			(bind '(at across wide long high &ignore) (elem-get (elem-get build_list k) j))
			(bind '(o & u x) (ring-frame at))
			(defq foot (nums-add o (nums-scale x across)) bolts (list))
			(times +call_bolts
				(defq to (nums-add foot (nums-add (nums-scale u (* high (+ +double_1/4 (* (rnd-unit) +double_1/2))))
						(nums-scale x (* wide (- (rnd-unit) +double_1/2))))))
				(push bolts (list to (nums-add to (nums-add (nums-scale u +call_high)
					(nums-scale x (* +call_side (- (rnd-unit) +double_1/2))))))))
			(push calls (list k j (+ seconds +call_time) bolts))
			(sounds-play sounds "incoming" foot eye right))))

(defun call-head (to from due seconds)
	; (call-head to from due seconds) -> (head way)
	;a bolt of our orbital fire now, on its way from the sky to the
	;building: where its head is and the way it goes
	(defq t (- +double_1 (/ (- due seconds) +call_time)) way (nums-sub to from))
	(list (nums-add from (nums-scale way (max +double_0 (min +double_1 t)))) (vec-norm way)))

(defun orbit-calls-step (seconds eye right)
	; (orbit-calls-step seconds eye right)
	;our orbital fire that has landed: the building brought down,
	;(building-falls), and a great blast at its foot, (bomb-burst), seen or
	;not, once called; those painted, waiting till it would be seen landing,
	;(call-seen?), called then; and those hit, a target or green, passed and
	;not brought down, their bands back, all of them, so only those blown
	;up or our fire has brought down stay down
	(setq painting (filter (lambda ((k j))
			(defq ahead (- (first (defq b (elem-get (elem-get build_list k) j))) along))
			(if (< ahead (neg (* +ring_round +double_1/2))) (setq ahead (+ ahead +ring_round)))
			(cond
				((or (called? k j) (find j (elem-get build_fallen k))) :nil)
				((and (elem-get b 6) (>= (elem-get (elem-get build_hits k) j) +green_paint) (call-seen? k j +call_time))
					(orbit-call k j seconds eye right) :nil)
				((< ahead +paint_behind)
					(elem-set (elem-get build_hits k) j 0)
					(buildings-remesh k)
					:nil)
				(:t)))
		painting))
	(setq calls (filter (lambda ((k j due bolts))
			(cond
				((> seconds due)
					(unless (find j (elem-get build_fallen k))
						(building-falls k j seconds eye right)
						(bomb-burst (first (first bolts)) seconds eye right))
					:nil)
				(:t)))
		calls)))

(defun salvo (craft eye right seconds)
	; (salvo craft eye right seconds)
	;now and then a salvo is fired at the trench a way ahead from out of
	;view, high over the face to one side, its bolts coming down out of the
	;sky, each to a place marked on the floor
	;as it comes, one lane across left clear; each strike as it lands a
	;blast, near the craft a hit
	(and (> seconds next_salvo) (progn
		(defq u (lambda () (rnd-unit)) at_along (+ along +salvo_ahead (* +salvo_more (u)))
			gap (random (length *salvo_lanes*))
			from (bind '(fo & fu fa) (ring-frame (+ at_along +salvo_ahead)))
			from (nums-add fo (nums-add (nums-scale fu +salvo_high)
				(nums-scale fa (* +salvo_side (if (< (u) +double_1/2) +double_1 +double_-1))))))
		(each (lambda (lane)
				(unless (= (!) gap)
					(defq al (+ at_along (* +salvo_spread (- (u) +double_1/2))))
					(bind '(o & up across) (ring-frame al))
					(push strikes (list (nums-add o (nums-add (nums-scale across lane) (nums-scale up (neg +trench_deep))))
						lane al (+ seconds +salvo_time) from))))
			*salvo_lanes*)
		(sounds-play sounds "incoming" eye eye right)
		(setq next_salvo (+ seconds (* (elem-get *level_salvo* level) (+ +salvo_every (* +salvo_every_more (u))))))))
	(setq strikes (filter (lambda ((at lane al due from))
			(cond
				((> seconds due)
					(blast at seconds)
					(push flashes (list at seconds (* +double_2 +flash_life) (* +double_2 +flash_bright)))
					(sounds-play sounds "boom" at eye right)
					(and (< (vec-length (nums-sub at craft)) +strike_near)
						(setq shield +double_1))
					:nil)
				(:t)))
		strikes)))

(defun lead-at (target gun)
	; (lead-at target gun) -> doubles
	;where to aim from gun at a target (at ahead [velocity spare]): where it
	;is, or for one that moves where it will be as a bolt gets there, twice
	;worked out, the second from the first
	(defq at (first target) vel (third target))
	(if vel
		(defq t (/ (vec-length (nums-sub at gun)) +craft_bolt_speed)
			at (nums-add at (nums-scale vel t))
			t (/ (vec-length (nums-sub at gun)) +craft_bolt_speed)
			at (nums-add (first target) (nums-scale vel t))))
	at)

(defun strike-at (strike seconds)
	; (strike-at strike seconds) -> (head way)
	;a salvo's bolt now, on its way from the sky to its mark: where its head
	;is and the way it goes
	(bind '(at & & due from) strike)
	(defq t (- +double_1 (/ (- due seconds) +salvo_time)) to (nums-sub at from))
	(list (nums-add from (nums-scale to (max +double_0 (min +double_1 t)))) (vec-norm to)))

(defun strike-hit? (strike seconds was_at now_at)
	; (strike-hit? strike seconds was_at now_at) -> :nil | head
	;does a bolt of the craft's, from was_at to now_at, meet a salvo's bolt,
	;near its head or anywhere along its streak; where its head is if so
	(bind '(head way) (strike-at strike seconds))
	(defq step (* +strike_long +double_1/4))
	(if (some (lambda (k) (< (seg-near (nums-sub head (nums-scale way (* step (n2d k)))) was_at now_at) +hit_strike))
			'(0 1 2 3 4))
		head))

(defun fighter-at (f &optional seconds)
	; (fighter-at f [seconds]) -> (place frame across depth)
	;where a fighter is now
	(bind '(al x y &ignore) f)
	(defq frame (ring-frame al))
	(bind '(o & up ax) frame)
	(list (nums-add o (nums-add (nums-scale ax x) (nums-scale up (neg y)))) frame x y))

(defun face-ahead (al side)
	; (face-ahead al side) -> ((ahead building) ...)
	;the buildings standing on a side ahead of a fighter at al, coming down
	;the ring, from its nearer end, each as what crosses, (along top bottom
	;from to), from the roof down into the face
	(defq out (list) c (n2i (floor (/ al +chunk_long))))
	(each (lambda (dk)
			(defq k (% (+ c dk (* 2 +ring_chunks)) +ring_chunks) fallen (elem-get build_fallen k))
			(each (lambda ((at bx wide long high &ignore))
					(when (and (> (* bx side) +double_0) (not (find (!) fallen)))
						(defq near (ring-ahead (- al (+ at (* long +double_1/2)))))
						(and (< near +face_look) (> (ring-ahead (- al (- at (* long +double_1/2)))) +double_-5)
							(push out (list near (list at (neg high) +double_0 (- bx (* wide +double_1/2)) (+ bx (* wide +double_1/2))))))))
				(elem-get build_list k)))
		'(1 0 -1 -2 -3))
	out)

(defun fighter-fly (f seconds dt)
	; (fighter-fly f seconds dt)
	;a fighter on its way: down the trench weaving and past what crosses
	;it, as the craft flies, (plan-way); over the face weaving low among the
	;buildings, past them the same way, and never into one; going over the
	;lip, held over it till it is over the trench
	(bind '(al x y vx vy phase born & kind side drop &ignore) f)
	(defq t (- seconds born) half (- (* +trench_wide +double_1/2) +keep_off)
		hw (* +trench_wide +double_1/2) ahead (ring-ahead (- al along)) want_x +double_0 want_y +double_0
		full :nil ahead_of (list))
	(setq al (- al (* +fighter_speed dt)))
	(and (eql kind :face) drop (< ahead drop) (> cy +double_0) (setq kind :drop))
	(and (eql kind :drop) (< (abs x) (- hw +double_8)) (setq kind :trench))
	(case kind
		(:trench
			(setq want_x (* +weave_across (sin (+ (* t +weave_rate) phase)))
				want_y (+ +fighter_mid (* +weave_depth (sin (+ (* t +weave_depth_rate) phase phase))))
				full (list (neg half) half (neg +fly_high) (- +trench_deep +keep_off)))
			(each (lambda (c)
					(defq a (ring-ahead (- al (first c))))
					(if (< +cross_behind a +fighter_look) (push ahead_of (list a c))))
				crossings))
		(:t
			(setq want_x (if (eql kind :drop) +double_0 (* side (+ hw +face_out (* +face_weave (sin (+ (* t +double_1/2) phase))))))
				want_y (if (eql kind :drop) +fighter_over (+ +face_low (* +double_3 (sin (+ (* t (const (n2d 0.8))) phase)))))
				full (if (> side +double_0)
					(list (- +double_8 hw) (- +face_wide +double_10) +face_roof (neg +keep_off))
					(list (- +double_10 +face_wide) (- hw +double_8) +face_roof (neg +keep_off)))
				ahead_of (face-ahead al side))))
	(when (nempty? ahead_of)
		(bind '(tx ty) (plan-way ahead_of full want_x want_y x y +double_1))
		(setq want_x tx want_y ty))
	(bind '(nx nvx) (spring x vx want_x dt +fighter_spring))
	(bind '(ny nvy) (spring y vy want_y dt +fighter_spring))
	(bind '(x0 x1 y0 y1) full)
	(setq nx (max x0 (min x1 nx)) ny (max y0 (min y1 ny)))
	;never into a building: over its roof if it would be
	(when (defq in (building-at (trench-at al nx ny)))
		(setq ny (neg (+ (elem-get (elem-get (elem-get build_list (first in)) (second in)) 4) +double_1)) nvy (min nvy +double_0)))
	(elem-set f 0 al)
	(elem-set f 1 nx)
	(elem-set f 2 ny)
	(elem-set f 3 nvx)
	(elem-set f 4 nvy)
	(elem-set f 8 kind))

(defun fighter-flyby ()
	; (fighter-flyby) -> num
	;the fly-by of a fighter come, the next of them in turn
	(setq flyby_next (% (inc flyby_next) (length +flyby_loudest))))

(defun fighter-heard (f ahead eye right)
	; (fighter-heard f ahead eye right)
	;a fighter's pass heard: its fly-by started as long before it passes
	;the craft as the fly-by takes to be loudest, by how fast the two
	;close, as loud as it is near the craft as it passes; then moved to its
	;side as it goes, till it ends
	(bind '(& x y &ignore) f)
	(defq which (elem-get f 11) pass (elem-get f 12))
	(cond
		((eql pass :t))
		(pass
			(bind '(voice loud was) pass)
			(defq pan (first (sounds-heard (first (fighter-at f)) eye right)))
			(when (>= (abs (- pan was)) +flyby_pan_step)
				(if (eql (sounds-pan voice pan loud) -2) (elem-set f 12 :t) (elem-set pass 2 pan))))
		((and (> ahead +double_0) (< ahead (* (+ speed +fighter_speed) (elem-get +flyby_loudest which))))
			(defq loud (second (sounds-heard (first (fighter-at (list along x y))) eye right))
				pan (first (sounds-heard (first (fighter-at f)) eye right))
				voice (sounds-voice sounds "flyby" which pan loud))
			(elem-set f 12 (if (and voice (> voice 0)) (list voice loud pan) :t)))))

(defun fighter-burst (f at seconds eye right)
	; (fighter-burst f at seconds eye right)
	;a fighter blown up: its pieces thrown out, many and far, a great flash
	;and the big explosion, its fly-by ended with it
	(if (list? (defq pass (elem-get f 12))) (sounds-stop (first pass)))
	(blast at seconds (* 3 +shards) (* 3 +sparks) +double_2)
	(push flashes (list at seconds (* +double_3 +flash_life) (* +double_4 +flash_bright)))
	(sounds-play sounds "boom" at eye right))

(defun craft-lead (from speed_of ahead)
	; (craft-lead from speed_of ahead) -> place
	;where a bolt as fast as speed_of fired from a place meets a point
	;ahead of the craft, straight on: where that point will be when the
	;bolt gets there, round the ring at the craft's speed and drifting
	;across and up as it does, found again from how long the bolt takes to
	;that place, three times
	(defq to :nil t +double_0)
	(times 3
		(bind '(o way ring_up x) (ring-frame (+ along (* speed t))))
		(setq to (nums-add (nums-add o (nums-scale way ahead))
				(nums-add (nums-scale x (+ cx (* cvx t))) (nums-scale ring_up (neg (+ cy (* cvy t))))))
			t (/ (vec-length (nums-sub to from)) speed_of)))
	to)

(defun fighter-aim (at)
	; (fighter-aim at) -> doubles
	;the way a fighter at a place fires: at a point straight on ahead of
	;the craft as the bolt gets there, +fighter_past and up to as far
	;again, so wherever the fighter is, left, right, above or below, its
	;bolt cuts across the craft's sight in front of it, green along its
	;length; now and then, +fighter_true of them, at the craft itself
	(vec-norm (nums-sub (craft-lead at +turret_bolt_speed
		(if (< (rnd-unit) +fighter_true) +double_0 (* +fighter_past (+ +double_1 (rnd-unit))))) at)))

(defun fighters-step (craft eye right seconds dt)
	; (fighters-step craft eye right seconds dt)
	;now and then a wave of fighters comes from far ahead: a pair head on
	;down the trench, or two to four low over the face on a side among the
	;buildings, more often so while the craft is over the lip, most of the
	;time going over the lip into the trench one after the other as they
	;near if the craft is in it then, else passing beside it; each flies its
	;way, (fighter-fly), firing at the craft as it closes while it can see
	;it, past where it will be as the bolt gets there, across its sight,
	;(fighter-aim); one gone
	;behind is let go of
	(and fighter_had (> seconds next_wave) (progn
		(defq from (+ along +fighter_from))
		(cond
			((< (rnd-unit) (if (< cy +double_0) +double_1/5 +double_1/2))
				(each (lambda (gap)
						(push fighters (list (+ from gap) +double_0 +fighter_mid +double_0 +double_0
							(* +double_2pi (rnd-unit)) seconds +double_0 :trench +double_1 :nil (fighter-flyby) :nil)))
					(list +double_0 +fighter_apart)))
			(:t (defq side (if (< (rnd-unit) +double_1/2) +double_1 +double_-1)
					drop (if (< (rnd-unit) (const (n2d 0.6))) (+ +drop_least (* +drop_more (rnd-unit)))))
				;each where no building stands, else over the roofs
				(each! (lambda ()
						(defq al (+ from (* (n2d (!)) +fighter_apart)) x :nil tries 8)
						(while (and (not x) (>= (setq tries (dec tries)) 0))
							(defq try (* side (+ (* +trench_wide +double_1/2) +face_out (* +face_weave (rnd-unit)))))
							(unless (building-at (trench-at al try (+ +face_low +double_4))) (setq x try)))
						(push fighters (list al (ifn x (* side (+ (* +trench_wide +double_1/2) +face_out))) (if x +face_low +face_roof)
							+double_0 +double_0 (* +double_2pi (rnd-unit)) seconds +double_0 :face side drop (fighter-flyby) :nil)))
					'() 0 (+ 2 (n2i (floor (* +double_3 (rnd-unit))))))))
		(setq next_wave (+ seconds (* (elem-get *level_waves* level) (+ +wave_every (* +wave_more (rnd-unit))))))))
	(defq trails (list))
	(setq fighters (filter (lambda (f)
			(fighter-fly f seconds dt)
			;a speck of its engine's trail left at its tail
			(bind '(at frame &ignore) (fighter-at f))
			(push trails (particle-piece (nums-add at (nums-scale (second frame) +fighter_size)) (const (doubles +double_0 +double_0 +double_0))
				(const (doubles +double_0 +double_0 +double_1)) +double_0 +trail_size seconds))
			(defq ahead (ring-ahead (- (first f) along)))
			(fighter-heard f ahead eye right)
			(when (and (> ahead +fighter_fire_near) (< ahead +fighter_fire_far) (> (- seconds (elem-get f 7)) +fighter_fire_every))
				(defq at (first (fighter-at f)))
				(when (ring-sight? at craft)
					(elem-set f 7 seconds)
					(push bolts (list at (fighter-aim at) +turret_bolt_speed seconds :fighter))
					(sounds-play sounds "gun" at eye right)))
			(> ahead (const (n2d -200))))
		fighters))
	(if (nempty? trails) (. trail :add 0 seconds trails)))

(defun rock-at (r seconds)
	; (rock-at r seconds) -> doubles
	;where a stray rock is now, drifting straight
	(bind '(from vel &ignore) r)
	(nums-add from (nums-scale vel (- seconds (elem-get r 6)))))

(defun rock-burst (r at seconds eye right)
	; (rock-burst r at seconds eye right)
	;a rock broken up, shot or come down on the station: a spray of grains
	;of rock as big as it is, going on the way it went, thrown out each
	;its own way, a few fast and most slower, and a flash, nothing of the
	;station hurt
	(defq size (elem-get r 4) scale (/ size +double_3) vel (second r) pieces (list)
		throw (* scale (+ +grain_throw (* +grain_throw_more (rnd-unit)))) grain (* scale +grain_size))
	(times +rock_grains
		(push pieces (particle-piece at
			(nums-add vel (nums-scale (rnd-way) (* throw (+ +grain_least (* +grain_spread (rnd-unit) (rnd-unit))))))
			(rnd-way) +double_0 grain seconds)))
	(. grains :add 0 seconds pieces)
	(push flashes (list at seconds (* scale +flash_life) (* scale +flash_bright)))
	(sounds-play sounds (if (> size +double_4) "boom" "mid") at eye right))

(defun rock-down? (at size)
	; (rock-down? at size) -> :t | :nil
	;has a rock of a size at a place touched the station: the trench's
	;floor or walls, the face or a building
	(bind '(al across depth) (ring-place at))
	(defq reach (* size (const (n2d 0.7))))
	(or (> depth (- +trench_deep reach))
		(and (> depth (neg reach)) (> (abs across) (- (* +trench_wide +double_1/2) reach)))
		(building-at (trench-at al across (+ depth reach)))))

(defun rocks-step (eye right seconds)
	; (rocks-step eye right seconds)
	;now and then stray rocks, two to four together, come in out of space and
	;cross the ring straight, tumbling, over the station a way ahead of
	;where the craft will be, some high, some low over the buildings, some
	;diving at it; one that comes down on the station, the face, a building
	;or into the trench, bursts, (rock-burst); one long gone is let go of
	(and (every (const identity) rock_had) (> seconds next_rock) (progn
		(defq half_t (* +rock_life +double_1/2)
			at (+ along (* speed half_t) +rock_ahead (* +rock_ahead_more (rnd-unit)))
			frame (ring-frame at) side (if (< (rnd-unit) +double_1/2) +double_1 +double_-1)
			fast (+ +rock_speed (* +rock_speed_more (rnd-unit))) high (rnd-unit))
		(bind '(o w u x) frame)
		(defq mid (nums-add o (nums-add (nums-scale x (* +rock_across (- (* +double_2 (rnd-unit)) +double_1)))
				(nums-scale u (+ +rock_high (* +rock_high_more high high)))))
			way (vec-norm (nums-add (nums-scale x side) (nums-add (nums-scale u (if (< (rnd-unit) +rock_divers) (neg (* +rock_dive (rnd-unit))) +double_0))
				(nums-scale w (* +double_1/5 (- (rnd-unit) +double_1/2))))))
			vel (nums-scale way fast) from (nums-sub mid (nums-scale vel half_t)))
		;each of the group its own size, set apart from the first across,
		;along and up, never down, and as much higher as it is big
		(times (+ 2 (n2i (floor (* +double_3 (rnd-unit)))))
			(defq big (rnd-unit) size (+ +rock_least (* +rock_more_r big big)) apart (* +rock_apart (n2d (!)))
				off (nums-add (nums-scale x (* apart (- (rnd-unit) +double_1/2)))
					(nums-add (nums-scale w (* apart (- (rnd-unit) +double_1/2))) (nums-scale u (+ size (* apart (rnd-unit)))))))
			(push rocks (list (nums-add from off) vel (vec-norm (doubles (- (rnd-unit) +double_1/2) (- (rnd-unit) +double_1/2) (rnd-unit)))
				(rnd-unit) size (n2i (floor (* +double_3 (rnd-unit)))) seconds)))
		(setq next_rock (+ seconds +rock_every (* +rock_more (rnd-unit))))))
	(defq dust (list))
	(setq rocks (filter (lambda (r)
			(defq at (rock-at r seconds) size (elem-get r 4) keep (nums-scale (second r) +dust_keep)
				way (vec-norm (second r)) back (nums-sub at (nums-scale way size)))
			;now and then a grain of dust shed from behind it, half its width
			;back from its middle, its size, and across it no further than
			;half that
			(when (< (rnd-unit) +dust_shed)
				(defq w (rnd-way) w (nums-sub w (nums-scale way (nums-dot w way))))
				(push dust (particle-piece (nums-add back (nums-scale w (* size +double_1/2 (rnd-unit))))
					(nums-add keep (nums-scale (rnd-way) (* +dust_drift (rnd-unit))))
					(rnd-way) +double_0 (* +dust_size (/ size +double_10)) seconds)))
			(cond
				((rock-down? at (elem-get r 4))
					(rock-burst r at seconds eye right) :nil)
				((> (- seconds (elem-get r 6)) (+ +rock_life +double_4)) :nil)
				(:t)))
		rocks))
	(if (nempty? dust) (. rock_dust :add 0 seconds dust)))

(defun beacons-lit ()
	; (beacons-lit) -> list
	;every beacon of both rows lit, none shot out
	(map! (const (lambda () :nil)) '() 0 (* 2 +beacon_count)))

(defun beacon-mask ()
	; (beacon-mask) -> doubles
	;which beacons are out as the shaders are told: the first of a window of
	;each row, from a few behind the craft, and a bit for each of the window
	;of the left row, then the right
	(defq base (% (+ (n2i (/ along +beacon_apart)) (- +beacon_count +window_behind)) +beacon_count) m0 0 m1 0)
	(times +beacon_window
		(defq n (% (+ base (!)) +beacon_count))
		(if (elem-get beacons_dark n) (setq m0 (+ m0 (<< 1 (!)))))
		(if (elem-get beacons_dark (+ n +beacon_count)) (setq m1 (+ m1 (<< 1 (!))))))
	(doubles (n2d base) (n2d m0) (n2d m1)))

(defun beacons-near (from to)
	; (beacons-near from to) -> ((row n ahead beacon) ...)
	;the beacons of both rows from so far behind the craft to so far ahead
	(defq out (list))
	(each (lambda (row)
			(defq n (ring-beacon-near row (+ along from)))
			(while (<= (defq ahead (beacon-ahead (defq b (ring-beacon row n)))) to)
				(if (>= ahead from) (push out (list row n ahead b)))
				(setq n (% (inc n) +beacon_count))))
		'(0 1))
	out)

(defun beacon-ahead (b)
	; (beacon-ahead b) -> double
	;how far ahead of the craft a beacon is, round the ring
	(defq ahead (- (elem-get b 5) along))
	(cond
		((< ahead (neg (* +ring_round +double_1/2))) (+ ahead +ring_round))
		((> ahead (* +ring_round +double_1/2)) (- ahead +ring_round))
		(ahead)))

(defun beacon-hit (was_at now_at seconds eye right)
	; (beacon-hit was_at now_at seconds eye right) -> :t | :nil
	;does a bolt from was_at to now_at put out the lit beacon nearest it:
	;sparks, a pop and its light gone
	(defq al (first (ring-place (nums-scale (nums-add was_at now_at) +double_1/2))) hit :nil)
	(each (lambda (row)
			(defq n (ring-beacon-near row al) i (+ n (* row +beacon_count)) at (first (ring-beacon row n)))
			(when (and (not hit) (not (elem-get beacons_dark i)) (< (seg-near at was_at now_at) +hit_beacon))
				(elem-set beacons_dark i :t)
				(push flashes (list at seconds +flash_life +flash_bright))
				(blast at seconds)
				(sounds-play sounds "small" at eye right)
				(setq hit :t)))
		'(0 1))
	hit)

(defun box-at (x y z mid)
	; (box-at x y z mid) -> mat4x4
	;the matrix of a bolt's box, its half widths x and y and its whole
	;length z, about its middle
	(mat4x4-axes x y z (nums-add mid (nums-scale z +double_1/2))))

(defun beacon-draws (view eye seconds metal_in)
	; (beacon-draws view eye seconds metal_in) -> draws
	;the beacons near: each a bracket from the wall, its lamp, flaring as its
	;beam comes round to the eye, and the reflector behind it turning with
	;the beam; one shot out its bracket black and nothing more
	(defq out (list))
	(each (lambda ((row n ahead b))
			(bind '(at way up across side &ignore) b)
			(defq lit (not (elem-get beacons_dark (+ n (* row +beacon_count))))
				msun (list 'sun (ring-sun-at sun (slice b 0 4))) in_x (nums-scale across side))
			(push out (list +mesh_bolt (list (list 'model (box-at (nums-scale way +double_1/2) (nums-scale up (* (neg side) +double_1/2))
					(nums-scale in_x (neg (+ +beacon_in +double_1))) (nums-add at (nums-add (nums-scale in_x (* +beacon_in +double_1/2))
						(nums-scale up (neg (+ +lamp_half +double_1/2))))))) (list 'lens view) part_lens part_push)
				(cat (list msun (list 'tone (if lit +base_tone +wreck_tone)) (list 'heat +double_0) (list 'glare +double_0)) metal_in)
				part_maps turret_files))
			(when lit
				(defq beam (ring-beam b seconds)
					flare (pow (max +double_0 (nums-dot beam (vec-norm (nums-sub eye at)))) +flare_tight)
					rx (vec-norm (vec-cross-3d up beam)) ry (vec-cross-3d beam rx))
				(push out (list +mesh_bolt (list (list 'model (box-at (nums-scale way +lamp_half) (nums-scale up (* (neg side) +lamp_half))
						(nums-scale in_x (* +lamp_half +double_-2)) at)) (list 'lens view))
					(list (list 'colour +beacon_lamp) (list 'eye eye) (list 'flare flare)) '() lamp_files))
				(push out (list +mesh_bolt (list (list 'model (box-at (nums-scale rx +reflector_half) (nums-scale ry +reflector_half)
						(nums-scale beam +reflector_thick) (nums-sub at (nums-scale beam +reflector_back)))) (list 'lens view) part_lens part_push)
					(cat (list msun (list 'tone +reflector_tone) (list 'heat +double_0) (list 'glare +double_0)) metal_in)
					part_maps turret_files))))
		(beacons-near (neg +beacon_behind) +beacon_ahead))
	out)

(defun sight-pick (eye ray)
	; (sight-pick eye ray) -> doubles
	;the place a way from the eye points at: where it first meets the ring,
	;(ring-hit), or what crosses the trench, else as far as a bolt goes
	(defq best (ring-hit eye ray +sight_far) hw (* +trench_wide +double_1/2))
	;what crosses, each a flat slice through the ring's axis where it is
	(each (lambda ((at top bottom from to))
			(defq ahead (- at along))
			(if (< ahead (neg (* +ring_round +double_1/2))) (setq ahead (+ ahead +ring_round)))
			(when (< (neg +cross_thick) ahead +sight_far)
				(defq a (/ at +ring_radius) nx (neg (sin a)) ny (cos a)
					across (+ (* nx (first ray)) (* ny (second ray))))
				(when (> (abs across) +hit_least)
					(defq t (/ (neg (+ (* nx (first eye)) (* ny (second eye)))) across))
					(when (< +hit_least t best)
						(bind '(& side depth) (ring-place (nums-add eye (nums-scale ray t))))
						(and (< (abs side) hw) (< from side to) (< top depth bottom) (setq best t))))))
		crossings)
	(nums-add eye (nums-scale ray best)))

(defun sight-building (eye ray at)
	; (sight-building eye ray at) -> doubles
	;where a way from the eye first meets a standing building before at,
	;else at: each building of the chunks from the eye's to at's a box
	;square to the ring where it stands, the ring's bend not minded over so
	;short a way
	(defq best (vec-length (nums-sub at eye)) from_along (first (ring-place eye))
		to_along (- (first (ring-place at)) from_along) half (* +ring_round +double_1/2))
	(cond ((> to_along half) (setq to_along (- to_along +ring_round)))
		((< to_along (neg half)) (setq to_along (+ to_along +ring_round))))
	(defq c (dec (n2i (floor (/ (+ from_along (min to_along +double_0)) +chunk_long))))
		last_c (inc (n2i (floor (/ (+ from_along (max to_along +double_0)) +chunk_long))))
		across_way (const (doubles +double_0 +double_0 +double_1)))
	(while (<= c last_c)
		(defq k (% (+ c +ring_chunks +ring_chunks) +ring_chunks) fallen (elem-get build_fallen k))
		(each (lambda ((bat bx wide long high &ignore))
				(unless (find (!) fallen)
					(defq a (/ bat +ring_radius) out (doubles (cos a) (sin a) +double_0)
						o (nums-sub eye (nums-add (nums-scale out (- +ring_radius (* high +double_1/2)))
							(doubles +double_0 +double_0 bx)))
						lo +double_0 hi best)
					;the line's way in and out of each pair of faces of the box
					(each (lambda (e h)
							(when lo
								(defq oe (nums-dot o e) de (nums-dot ray e))
								(cond
									((< (abs de) +hit_least) (if (> (abs oe) h) (setq lo :nil)))
									((defq t1 (/ (- (neg h) oe) de) t2 (/ (- h oe) de))
										(setq lo (max lo (min t1 t2)) hi (min hi (max t1 t2)))
										(if (> lo hi) (setq lo :nil))))))
						(list (doubles (neg (sin a)) (cos a) +double_0) across_way out)
						(list (* long +double_1/2) (* wide +double_1/2) (* high +double_1/2)))
					(if lo (setq best lo))))
			(elem-get build_list k))
		(setq c (inc c)))
	(nums-add eye (nums-scale ray best)))

(defun sight-of (eye ray)
	; (sight-of eye ray) -> (ray at)
	;the sight along a way from the eye, and the place it points at
	(list ray (sight-pick eye ray)))

(defun sight-lead (gun eye way)
	; (sight-lead gun eye way) -> doubles
	;where a bolt from the gun is to go, to meet what will be under the
	;sight when it gets there: the craft flies on as it goes, the sight with
	;it, so the place it points at then is found again, twice, from where
	;the eye will be
	(defq at (second sight) took (/ (vec-length (nums-sub at gun)) +craft_bolt_speed))
	(times 2
		(setq at (sight-pick (nums-add eye (nums-scale way (* speed took))) (first sight))
			took (/ (vec-length (nums-sub at gun)) +craft_bolt_speed)))
	at)

(defun charge-step (seconds dt)
	; (charge-step seconds dt)
	;the charges come back, each a while after its last shot
	(if (> (- seconds craft_fired) +laser_pause) (setq laser_charge (min +double_1 (+ laser_charge (* +laser_back dt)))))
	(if (> (- seconds bomb_fired) +bomb_pause) (setq bomb_charge (min +double_1 (+ bomb_charge (* +bomb_back dt))))))

(defun charge-draws (view eye right up forward pixel spread_x)
	; (charge-draws view eye right up forward pixel spread_x) -> draws
	;the guns' charge and the bombs' as bars along the top of the view,
	;the guns' growing in from the left, the bombs' from the right: red to
	;a quarter, amber to a half, green over, the rest dark
	(defq d +sight_at wx (* d spread_x) wy (* d +spread_y) px (* d pixel) h (* px +bar_thick +double_1/2)
		long (* +double_2 wx +bar_long) top (- wy (* px (+ +bar_in +bar_thick)))
		ahead (nums-add eye (nums-scale forward d)) out (list))
	(each (lambda (level s)
			;the edge the bar grows in from, and the way in
			(defq edge (* s (- wx (* px +bar_in))))
			(each (lambda ((from to colour))
					(defq a (* long from) b (* long (min to level)))
					(if (eql colour +bar_spent) (setq a (* long level) b long))
					(when (> b a)
						(push out (list +mesh_bolt (list (list 'model (box-at (nums-scale up h) (nums-scale forward (neg h))
									(nums-scale right (- b a))
									(nums-add ahead (nums-add (nums-scale up top) (nums-scale right (- edge (* s (+ a (* (- b a) +double_1/2)))))))))
								(list 'lens view))
							(list (list 'colour colour) (list 'eye eye) (list 'flare +double_0)) '() lamp_files))))
				(list (list +double_0 +double_1/4 +bar_red) (list +double_1/4 +double_1/2 +bar_amber)
					(list +double_1/2 +double_1 +bar_green) (list +double_0 +double_1 +bar_spent))))
		(list laser_charge bomb_charge) (list +double_-1 +double_1))
	out)

(defun hit-draws (view eye right up forward pixel spread_x)
	; (hit-draws view eye right up forward pixel spread_x) -> draws
	;the craft hit: a red bar along each edge of the view, as deep as the
	;flash is bright
	(defq d +sight_at wx (* d spread_x) wy (* d +spread_y) h (* d pixel +hit_edge shield +double_1/2)
		ahead (nums-add eye (nums-scale forward d)) bars (list))
	(each (lambda (s)
			(push bars (list (nums-scale up h) (nums-scale forward (neg h)) (nums-scale right (* wx +double_2))
				(nums-add ahead (nums-scale up (* s (- wy h))))))
			(push bars (list (nums-scale right h) (nums-scale forward h) (nums-scale up (* wy +double_2))
				(nums-add ahead (nums-scale right (* s (- wx h)))))))
		(list +double_1 +double_-1))
	(map (lambda ((x y z mid))
			(list +mesh_bolt (list (list 'model (box-at x y z mid)) (list 'lens view))
				(list (list 'colour +hit_colour) (list 'eye eye) (list 'flare +double_0)) '() lamp_files))
		bars))

(defun sight-draws (view eye right up forward pixel)
	; (sight-draws view eye right up forward pixel) -> draws
	;the sight where the pointer is, four arms round a gap, the same size
	;in pixels wherever it is
	(defq out (list) mid (nums-add eye (nums-scale (first sight) +sight_at)) k (* +sight_at pixel)
		len (* k +sight_arm) th (* k +sight_thick +double_1/2) from (* k (+ +sight_gap +sight_arm)))
	(each (lambda ((ax side))
			(defq z (nums-scale ax (* side len)) start (nums-add mid (nums-scale ax (* side from)))
				x (if (eql ax right) (nums-scale up th) (nums-scale right th))
				y (nums-scale forward (if (eql ax right) (neg th) th)))
			(if (< side +double_0) (setq y (nums-scale y +double_-1)))
			(push out (list +mesh_bolt (list (list 'model (mat4x4-axes x y z start)) (list 'lens view))
				(list (list 'colour +sight_colour) (list 'eye eye)) '() bolt_files)))
		(list (list right +double_1) (list right +double_-1) (list up +double_1) (list up +double_-1)))
	out)

(defun fight (near craft way up eye right seconds dt)
	; (fight near craft way up eye right seconds dt)
	;the turrets near that are alive fire at the craft as it comes, each so
	;often, hotter as they do; the craft at the nearest ahead, by itself on
	;the autopilot, by you while the space or the button is held, from each
	;wing in turn; the bolts on their way: one that passes near a turret's
	;head blows it up, one that passes near the craft flashes its shield,
	;one gone far enough is let go of
	(setq shield (max +double_0 (- shield (* dt +shield_fade))))
	(each (lambda (st) (elem-set st 2 (max +double_0 (- (third st) (* dt +cool_rate))))) turret_state)
	;where the bombs are sent, and the middle of the cluster of the turret
	;the autopilot keeps one for: what is within reach of them left to them
	(defq target :nil cands (list) bombed (map (# (elem-get %0 4)) bombs))
	(and bomb_mark (defq kept_mid (second (turret-cluster bomb_mark near))) (push bombed kept_mid))
	(defq left? (lambda (p) (some (lambda (at) (< (vec-length (nums-sub p at)) +bomb_reach)) bombed)))
	(each (lambda ((i ahead mid head aim &ignore))
			(defq st (elem-get turret_state i))
			(when (first st)
				(and (> ahead +fire_near) (< ahead +fire_far) (elem-get st 4) (ring-sight? head craft)
					(> (- seconds (second st)) (* +turret_fire_every (elem-get *level_fire* level)
						(+ +double_1/2 (rnd-hash-unit (rnd-hash seed i (n2i seconds))))))
					(progn
						(elem-set st 1 seconds)
						(elem-set st 2 +double_1)
						(push bolts (list (nums-add head (nums-scale aim (* +turret_size +double_1))) aim +turret_bolt_speed seconds :turret))
						(sounds-play sounds "gun" head eye right)))
				(and (> ahead +aim_near) (< ahead +aim_far) (not (left? mid)) (ring-sight? craft head)
					(push cands (list head ahead :nil :t)))))
		near)
	(each (lambda (f)
			(defq ahead (ring-ahead (- (first f) along)) at (first (fighter-at f)))
			(and (> ahead +aim_near) (< ahead +aim_far) (ring-sight? craft at)
				(push cands (list at ahead))))
		fighters)
	;a stray rock, and how fast it drifts, to be led
	(each (lambda (r)
			(defq at (rock-at r seconds) ahead (first (ring-place at)))
			(setq ahead (- ahead along))
			(and (> ahead +aim_near) (< ahead +aim_far) (ring-sight? craft at)
				(push cands (list at ahead (second r)))))
		rocks)
	;a salvo's bolt, and how fast it comes, to be led
	(each (lambda (strike)
			(bind '(at sway) (strike-at strike seconds))
			(defq ahead (- (first (ring-place at)) along))
			(and (> ahead +aim_near) (< ahead +aim_far) (ring-sight? craft at)
				(push cands (list at ahead (nums-scale sway (/ (vec-length (nums-sub (first strike) (elem-get strike 4))) +salvo_time))))))
		strikes)
	;the standing catwalks, in the trench as the turrets are
	(each (lambda ((at top bottom standing))
			(defq ahead (- at along))
			(if (< ahead (neg +aim_far)) (setq ahead (+ ahead +ring_round)))
			(when (and standing (> ahead +aim_near) (< ahead +aim_far))
				(defq p (trench-at at +double_0 (* (+ top bottom) +double_1/2)))
				(and (not (left? p)) (ring-sight? craft p) (push cands (list p ahead :nil :t)))))
		catwalks)
	;the marked buildings standing ahead, beside the trench: each counted
	;further off than it is the deeper the craft, nearer over the lip, so
	;down in the trench it picks what is there, above it the buildings
	(defq pick (+ +build_pick_least (* +build_pick_more (max +double_0 (min +double_1 (/ cy +build_pick_deep)))))
		c (n2i (floor (/ along +chunk_long))))
	(each! (lambda ()
			(defq k (% (+ c (!)) +ring_chunks))
			(each (lambda ((at bx wide long high target green) taken)
					(defq ahead (- at along))
					(if (< ahead (neg +aim_far)) (setq ahead (+ ahead +ring_round)))
					(when (and (or target (and green (> ahead +call_paint_near) (not (called? k (!))) (call-seen? k (!) +call_time))) (> ahead +aim_near) (< ahead +build_aim_far) (not (find (!) (elem-get build_fallen k))))
						;the one it last fired at first, else nearer the fewer
						;hits it has left of all it takes
						(defq p (trench-at at bx (* high +double_-1/2)) all (if target (ring-target-hits high) +green_paint)
							left (max 0 (- all taken))
							rank (if (and auto_mark (= (first auto_mark) k) (= (second auto_mark) (!))) +double_0
								(/ (* ahead pick (n2d (inc left))) (n2d (inc all)))))
						(and (not (left? p)) (ring-sight? craft p) (push cands (list p rank :nil :t k (!))))))
				(elem-get build_list k) (elem-get build_hits k)))
		'() 0 (+ 2 (n2i (/ +build_aim_far +chunk_long))))
	;the nearest ahead of them all the autopilot's target, a building
	;counted as above, the one it last fired at first and the fewer hits
	;one has left the nearer; saving up, only a salvo's, (at ahead vel), the rest
	;(at ahead :nil :t), a building's (at ahead :nil :t k j); a building
	;with another standing before it on the way, (sight-building), passed
	;over for the next
	(cond
		((< laser_charge +auto_save_least) (setq auto_saving :t))
		((>= laser_charge +auto_save_most) (setq auto_saving :nil)))
	(defq choosing :t)
	(while choosing
		(setq target :nil)
		(each (lambda (c) (and (or (not auto_saving) (< (length c) 4))
				(or (not target) (< (second c) (second target))) (setq target c))) cands)
		(setq choosing (and target (> (length target) 4)
			(progn
				(defq to_way (vec-norm (nums-sub (first target) craft))
					in (building-at (nums-add (sight-building craft to_way (first target)) (nums-scale to_way +double_1/2))))
				(nand in (= (first in) (elem-get target 4)) (= (second in) (elem-get target 5))))))
		(if choosing (setq cands (filter (# (nql %0 target)) cands))))
	(when (and (or (and (eql mode :auto) target) (and (nql mode :auto) (or (find +sc_space held) firing)))
			(> (- seconds craft_fired) +craft_fire_every) (>= laser_charge +laser_cost))
		(defq side_way (vec-norm (vec-cross-3d way up))
			at (elem-get *craft_guns* craft_gun)
			gun (nums-add craft (nums-add (nums-scale side_way (first at)) (nums-scale up (second at))))
			aim (cond
				((and (eql mode :auto) target) (vec-norm (nums-sub (lead-at target gun) gun)))
				(sight (vec-norm (nums-sub (sight-lead gun eye way) gun)))
				(way)))
		(setq craft_fired seconds craft_gun (% (inc craft_gun) (length *craft_guns*)) laser_charge (- laser_charge +laser_cost))
		(and (eql mode :auto) target (> (length target) 4) (setq auto_mark (slice target 4 6)))
		(push bolts (list gun aim +craft_bolt_speed seconds :craft))
		(sounds-play sounds "shot" gun eye right))
	;each bolt on its way, from where it was a frame ago to where it is now;
	;one that hits a wall, the floor or what crosses the trench flashes there
	(setq bolts (filter (lambda (bolt)
			(bind '(from bway bspeed born kind) bolt)
			(defq age (- seconds born) now_at (bolt-at bolt seconds)
				was_at (nums-add from (nums-scale bway (* bspeed (max +double_0 (- age dt))))) keep (< age +bolt_life))
			(cond
				((not keep))
				;the craft's that meets a catwalk blows it up
				((and (eql kind :craft) (defq cw (catwalk-crossed was_at now_at)))
					(catwalk-break cw seconds eye right)
					(setq keep :nil))
				;one that has left the trench has hit its walls, or gone out,
				;or has met what crosses it
				((and (> age +double_1/10) (or (ring-solid? now_at) (crossed? now_at)))
					(if (eql kind :craft) (beacon-hit was_at now_at seconds eye right))
					(push flashes (list was_at seconds +impact_life +impact_bright))
					(setq keep :nil))
				((eql kind :craft)
					(if (beacon-hit was_at now_at seconds eye right) (setq keep :nil))
					(setq rocks (filter (lambda (r)
							(defq at (rock-at r seconds))
							(cond
								((and keep (< (seg-near at was_at now_at) (elem-get r 4)))
									(rock-burst r at seconds eye right)
									(setq keep :nil) :nil)
								(:t)))
						rocks))
					;a salvo's bolt shot down blows up in the air, its mark gone
					(setq strikes (filter (lambda (strike)
							(cond
								((and keep (defq head (strike-hit? strike seconds was_at now_at)))
									(push flashes (list head seconds +flash_life +flash_bright))
									(blast head seconds)
									(sounds-play sounds "small" head eye right)
									(setq keep :nil) :nil)
								(:t)))
						strikes))
					(setq fighters (filter (lambda (f)
							(defq at (first (fighter-at f seconds)))
							(cond
								((and keep (< (seg-near at was_at now_at) +hit_fighter))
									(fighter-burst f at seconds eye right)
									(setq keep :nil) :nil)
								(:t)))
						fighters))
					(each (lambda ((i & mid head &ignore))
							(defq st (elem-get turret_state i))
							(when (and keep (first st) (< (seg-near head was_at now_at) +hit_turret))
								(turret-falls i)
								(push flashes (list head seconds +flash_life +flash_bright))
								(blast head seconds)
								(sounds-play sounds "mid" head eye right)
								(setq keep :nil)))
						near)
					(and keep (building-hit was_at now_at seconds eye right) (setq keep :nil)))
				((< (seg-near craft was_at now_at) +hit_craft)
					(setq shield +double_1 keep :nil)
					(sounds-play sounds "hit" craft eye right)))
			keep)
		bolts)
		flashes (filter (# (< (- seconds (second %0)) (third %0))) flashes)))

(defun bolt-lights (eye seconds)
	; (bolt-lights eye seconds) -> ((bolt0 v) ... (bolt7 v) (hue0 c) ... (hue7 c))
	;the four bolts nearest the eye and the four flashes and bolts of our
	;orbital fire as lights, each where and how bright, 0 none, and its
	;colour, a bolt's its own, a flash's a turret's, the orbital fire's
	;yellow: those apart, so a blast or the fire far off is lit however
	;many bolts fly near
	(defq four (lambda (lights)
			;the nearest four, each (far at bright colour), none as many as short
			(setq lights (slice (sort lights (lambda (a b) (if (< (first a) (first b)) -1 1))) 0 (min 4 (length lights))))
			(while (< (length lights) 4)
				(push lights light_none))
			lights)
		lights (cat
			(four (map (lambda (bolt) (defq at (bolt-at bolt seconds))
				(list (vec-length (nums-sub at eye)) at +bolt_bright (bolt-colour bolt))) bolts))
			(four (cat (map (lambda ((at born life bright)) (list (vec-length (nums-sub at eye)) at
					(* bright (- +double_1 (/ (- seconds born) life))) +turret_bolt_colour)) flashes)
				(reduce (lambda (out (& & due bolts))
						(each (lambda ((to from)) (defq at (first (call-head to from due seconds)))
							(push out (list (vec-length (nums-sub at eye)) at +call_bright +call_colour))) bolts)
						out) calls (list))))))
	(cat (map (lambda (name (& at k &ignore)) (list name (doubles (first at) (second at) (third at) k)))
			'(bolt0 bolt1 bolt2 bolt3 bolt4 bolt5 bolt6 bolt7) lights)
		(map (lambda (name (& & & colour)) (list name colour))
			'(hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7) lights)))

(defun bolt-colour (bolt)
	; (bolt-colour bolt) -> doubles
	;a bolt's colour by its kind: the craft's blue, a fighter's green, a
	;turret's red
	(case (elem-get bolt 4) (:craft +craft_bolt_colour) (:fighter +fighter_bolt_colour) (:t +turret_bolt_colour)))

(defun bolt-draws (view eye pixel seconds)
	; (bolt-draws view eye pixel seconds) -> draws
	;each bolt a streak from its tail to its head, its colour, white hot at
	;its head, never thinner than a few pixels, so one far off is still
	;seen
	(map (lambda (bolt)
			(defq bway (second bolt) at (bolt-at bolt seconds) craft_kind (eql (elem-get bolt 4) :craft)
				long (if craft_kind +craft_bolt_long +turret_bolt_long)
				wide (max (if craft_kind +craft_bolt_wide +turret_bolt_wide) (* (vec-length (nums-sub at eye)) pixel +bolt_pixels))
				;its own x y z the world's way round, so its faces are not turned
				;inside out
				side (streak-side (nums-sub at eye) bway) up (vec-cross-3d bway side))
			(list +mesh_bolt
				(list (list 'model (mat4x4-axes (nums-scale side (* wide +double_1/2)) (nums-scale up (* wide +double_1/2))
						(nums-scale bway long) at))
					(list 'lens view))
				(list (list 'colour (bolt-colour bolt))
					(list 'eye eye) (list 'tip +double_1)) '() bolt_files))
		bolts))

(defun bolt-verts ()
	; (bolt-verts) -> floats
	;a bolt, a box a unit across and up, along from 0 to minus 1, each
	;corner where it is, 1 and its normal, lib/mesh/member.inc's
	(defq s (solid-make))
	(member-box s (const (doubles +double_0 +double_0 +double_0)) (const (doubles +double_0 +double_0 +double_-1))
		+double_2 +double_2 (const (doubles +double_0 +double_1 +double_0)) +double_0 (const (lambda (&ignore) (doubles))))
	(nums-convert (solid-verts s) (floats)))

(defun bomb-verts ()
	; (bomb-verts) -> floats
	;the bomb, six sided, a unit round, its nose's point at 0, the body
	;from +bomb_body to +bomb_tail and the tail narrowed to +bomb_end at
	;minus 1, closed; each face flat, a corner where it is, 1 and its
	;normal, three to a triangle, counter clockwise from outside
	(defq out (list) rings (list (list +double_0 +double_0) (list +bomb_body +double_1)
			(list +bomb_tail +double_1) (list +double_-1 +bomb_end))
		ring (lambda ((z r) j) (defq a (+ (/ (* +double_2pi (n2d j)) +double_6) (const (/ +double_pi (n2d 6)))))
			(doubles (* r (cos a)) (* r (sin a)) z))
		tri (lambda (a b c)
			;the normal, turned out from the axis if it is not
			(defq n (vec-unit (vec-cross-3d (nums-sub b a) (nums-sub c a)) (const (doubles +double_0 +double_0 +double_-1)))
				mid (nums-scale (nums-add a (nums-add b c)) (const (/ +double_1 +double_3))))
			(defq order (list a b c))
			(when (< (nums-dot n (doubles (first mid) (second mid) (+ (third mid) +double_1/2))) +double_0)
				(setq n (nums-scale n +double_-1) order (list a c b)))
			(each (lambda (p) (push out (first p) (second p) (third p) +double_1 (first n) (second n) (third n))) order)))
	(each (lambda (r0 r1)
			(times 6
				(defq j (!) p0 (ring r0 j) p1 (ring r0 (inc j)) q0 (ring r1 j) q1 (ring r1 (inc j)))
				(if (> (second r0) +double_0) (tri p0 q0 p1))
				(tri p1 q0 q1)))
		(slice rings 0 3) (slice rings 1 -1))
	;the tail's end
	(times 6 (tri (doubles +double_0 +double_0 +double_-1) (ring (last rings) (inc (!))) (ring (last rings) (!))))
	(nums-convert (apply (const doubles) out) (floats)))

(defun port-draws (view eye seconds)
	; (port-draws view eye seconds) -> draws
	;the bombs, each a fat orange streak white hot at its tail, its motor, and the port's heart glowing,
	;pulsing, till it is hit
	(defq out (list))
	(each (lambda ((at vel born turn_way &ignore))
		;turning about the way it flies as it goes, its own way round
		(defq mway (vec-norm vel)
			side0 (vec-unit (vec-cross-3d mway (vec-norm (doubles (neg (first at)) (neg (second at)) +double_0)))
				(const (doubles +double_0 +double_0 +double_1)))
			up0 (vec-cross-3d mway side0)
			spin (* +bomb_spin turn_way (- seconds born)) sc (cos spin) ss (sin spin)
			side (nums-add (nums-scale side0 sc) (nums-scale up0 ss)) up (nums-sub (nums-scale up0 sc) (nums-scale side0 ss)))
		(push out (list +mesh_bomb (list (list 'model (mat4x4-axes (nums-scale side +bomb_wide) (nums-scale up +bomb_wide)
				(nums-scale mway +bomb_long) at)) (list 'lens view))
			(list (list 'colour +bomb_colour) (list 'eye eye) (list 'tip +double_-1)) '() bolt_files)))
		bombs)
	;our orbital fire coming down, fat yellow streaks white hot at their
	;heads
	(each (lambda ((& & due bolts))
			(each (lambda ((to from))
					(bind '(head bway) (call-head to from due seconds))
					(defq side (streak-side (nums-sub head eye) bway) up2 (vec-cross-3d bway side))
					(push out (list +mesh_bolt (list (list 'model (mat4x4-axes (nums-scale side +strike_wide) (nums-scale up2 +strike_wide)
							(nums-scale bway +strike_long) head)) (list 'lens view))
						(list (list 'colour +call_colour) (list 'eye eye) (list 'tip +double_1)) '() bolt_files)))
				bolts))
		calls)
	;the salvoes coming down, fat red streaks white hot at their heads, and
	;their marks on the floor
	(each (lambda (strike)
			(bind '(at & al &ignore) strike)
			(bind '(head bway) (strike-at strike seconds))
			(defq side (streak-side (nums-sub head eye) bway) up2 (vec-cross-3d bway side)
				glow (+ (const (n2d 0.55)) (* (const (n2d 0.45)) (sin (* seconds +port_pulse +double_2)))))
			(bind '(o2 w2 u2 x2) (ring-frame al))
			(push out (list +mesh_bolt (list (list 'model (mat4x4-axes (nums-scale side +strike_wide) (nums-scale up2 +strike_wide)
					(nums-scale bway +strike_long) head)) (list 'lens view))
				(list (list 'colour +strike_colour) (list 'eye eye) (list 'tip +double_1)) '() bolt_files))
			(push out (list +mesh_bolt (list (list 'model (mat4x4-axes (nums-scale x2 +mark_radius) (nums-scale w2 +mark_radius)
					(nums-scale u2 +double_1/10) (nums-add at (nums-scale u2 +double_1/5)))) (list 'lens view))
				(list (list 'colour (nums-scale +mark_colour glow)) (list 'eye eye)) '() bolt_files)))
		strikes)
	(unless port_done
		(bind '(o way up across) (ring-frame (ring-port)))
		(defq glow (+ +three_fifths (* (const (n2d 0.4)) (sin (* seconds +port_pulse)))) heart (port-at))
		(push out (list +mesh_bolt (list (list 'model (mat4x4-axes (nums-scale across +port_radius) (nums-scale way +port_radius)
				(nums-scale up +double_1/5) (nums-add heart (nums-scale up +double_1/4)))) (list 'lens view))
			(list (list 'colour (nums-scale +port_colour glow)) (list 'eye eye)) '() bolt_files))
		;its beam, up out of the trench, as it comes
		(if (< (port-ahead) +port_warn)
			(push out (list +mesh_bolt (list (list 'model (mat4x4-axes (nums-scale across +beam_wide) (nums-scale way +beam_wide)
					(nums-scale up (neg +beam_high)) heart)) (list 'lens view))
				(list (list 'colour (nums-scale +port_colour (* glow +beam_bright))) (list 'eye eye)) '() bolt_files))))
	out)

(defun port-ahead ()
	; (port-ahead) -> metres
	;how far ahead the port is, round the ring
	(defq ahead (- (ring-port) along))
	(if (< ahead (neg +double_10)) (+ ahead +ring_round) ahead))

(defun port-mark-draws (view eye right up forward pixel seconds)
	; (port-mark-draws view eye right up forward pixel seconds) -> draws
	;the port's mark on the view as it comes, ahead and not yet hit: a
	;corner at each side of it, the same size in pixels however far
	(defq out (list) to (vec-norm (nums-sub (port-at) eye)))
	(when (and (not port_done) (< (port-ahead) +port_warn) (> (nums-dot to forward) +double_0))
		(defq k (* +sight_at pixel) mid (nums-add eye (nums-scale to (/ +sight_at (nums-dot to forward))))
			m (* k +port_mark) len (* k +port_tick) th (* k +sight_thick +double_1/2)
			colour (nums-scale +port_colour (+ +three_fifths (* (const (n2d 0.4)) (sin (* seconds +port_pulse))))))
		(each (lambda ((sx sy))
				(defq corner (nums-add mid (nums-add (nums-scale right (* sx m)) (nums-scale up (* sy m)))))
				(push out (list +mesh_bolt (list (list 'model (mat4x4-axes (nums-scale up th) (nums-scale forward th)
						(nums-scale right (* sx len)) corner)) (list 'lens view))
					(list (list 'colour colour) (list 'eye eye)) '() bolt_files))
				(push out (list +mesh_bolt (list (list 'model (mat4x4-axes (nums-scale right th) (nums-scale forward th)
						(nums-scale up (* sy len)) corner)) (list 'lens view))
					(list (list 'colour colour) (list 'eye eye)) '() bolt_files)))
			(list (list +double_1 +double_1) (list +double_1 +double_-1) (list +double_-1 +double_1) (list +double_-1 +double_-1))))
	out)

;the frame log, for tuning, on with +frame_log, lib/debug/frame_log.inc:
;each second its rate, detail and sub-frames, the milliseconds a frame of
;each part of it, of all of it on the CPU and of the GPU, how many draws
;and of what, to tests/scratch/trench/frames.log
(defq +frame_log :nil frame_log (if +frame_log
	(FrameLog "tests/scratch/trench/frames.log" '("fly" "view" "chunks" "fight" "parts" "render"))))

(defun frame-mark (part)
	; (frame-mark part)
	;a part of the frame ended, for the frame log
	(if frame_log (. frame_log :mark part)))

(defun frame-log (rate now)
	; (frame-log rate now)
	;a second's line of the frame log
	(defq frames (max (get :frames frame_log) 1))
	(. frame_log :line now rate (list (list "detail" detail) (list "aa" sub_frames) (list "along" (n2i along)))
		(list (list "cpu" (/ (. frame_log :got :cpu) frames 1000)) (list "gpu" (. frame_log :ms (get :took render)))
			(list "draws" (/ (. frame_log :got :draws) frames)) (list "sun" (/ (. frame_log :got :sun) frames))
			(list "chunks" (/ (. frame_log :got :chunks) frames)) (list "turrets" (/ (. frame_log :got :turrets) frames))
			(list "debris" (/ (. frame_log :got :debris) frames)) (list "bolts" (/ (. frame_log :got :bolts) frames)))))

(defun draw-frame ()
	;the trench as the craft sees it, and the sky
	(if frame_log (. frame_log :frame))
	(defq now (pii-time) dt (min +double_1/10 (/ (n2d (- now frame_last)) +second)))
	;held, nothing moves and the clock waits
	(unless flying (setq began (+ began (- now frame_last)) dt +double_0))
	(setq frame_last now)
	(fly dt)
	(frame-mark 0)
	(bind '(o way ring_up across) (ring-frame along))
	(defq craft (nums-add o (nums-add (nums-scale across cx) (nums-scale ring_up (neg cy))))
		;the far point held in the view: turned from straight on by as much as
		;the way to it from the craft is from the way to it from the usual
		;place, so it stays put on the screen
		far (ring-frame (+ along +view_far))
		far (nums-add (first far) (nums-scale (third far) (neg +fly_drop)))
		;the eye the cockpit's
		eye craft forward (vec-norm (nums-add way (nums-sub (vec-norm (nums-sub far craft))
			(vec-norm (nums-sub far (nums-add o (nums-scale ring_up (neg +fly_drop))))))))
		right (vec-norm (vec-cross-3d forward ring_up)) up (vec-cross-3d right forward)
		look (view-look right up forward)
		spread_x (view-spread +spread_y (first size) (second size))
		lens (view-lens spread_x +spread_y +near +far)
		view (view-matrix lens look eye)
		pixel (/ (* +double_2 +spread_y) (n2d (second size)))
		here (n2i (/ along +chunk_long))
		;the sun's map, if the GPU draws the frame: its middle ahead on the
		;trench's middle, half way down, the sun's way there
		gpu (. render :gpu?)
		sun_frame (ring-frame (+ along (* +sun_size +sun_ahead)))
		sun_lens (if gpu (sun-lens (nums-add (first sun_frame) (nums-scale (third sun_frame) (neg (* +trench_deep +double_1/2))))
			(ring-sun-at sun sun_frame) +sun_size +sun_deep :nil) (mat4x4-unity))
		sun_pic (if gpu "p sun" sun_blank)
		vertex_in (list (list 'lens view) (list 'eye eye) (list 'sun_lens sun_lens)
			(list 'sun_push (/ (* +sun_push +sun_size) (n2d +sun_texels))))
		pixel_in (list (list 'sun sun) (list 'sun_light sun_light) (list 'pillars_at (sky-from pillars_at))
			(list 'pillars_light pillars_light) (list 'eye eye) (list 'sky_pixels sky_pixels)
			(first *sky_axes*) (second *sky_axes*) (third *sky_axes*)
			(list 'fade (doubles +fade_near +fade_far)) (list 'pixel pixel)
			(list 'seconds (/ (n2d (- now began)) +second))
			(list 'sun_on (if gpu +double_1 +double_0)) (list 'sun_texels (n2d +sun_texels))
			(list 'sun_bias (/ +sun_size (* (n2d +sun_texels) +sun_deep))))
		;what ./trench.shader is given, the ring and the trench
		trench_in (list (list 'ring_radius +ring_radius) (list 'half_wide (* +trench_wide +double_1/2))
			(list 'band (+ +face_wide +band_more)) (list 'beacons_off (beacon-mask)))
		draws (list))
	(setq pixel_in (cat pixel_in trench_in)
		part_maps (list sky_map sun_pic) part_lens (third vertex_in) part_push (elem-get vertex_in 3))
	;when you shoot, the sight where the pointer is over the picture, its way from
	;the eye through it and the place it points at
	(setq sight (and (nql mode :auto) stick
		(sight-of eye (vec-norm (nums-add forward (nums-add (nums-scale right (* (first stick) spread_x))
			(nums-scale up (* (second stick) +spread_y))))))))
	(if sight (setq draws (cat draws (sight-draws view eye right up forward pixel))))
	(setq draws (cat draws (port-mark-draws view eye right up forward pixel (/ (n2d (- now began)) +second))))
	(and (> shield +double_0) (setq draws (cat draws (hit-draws view eye right up forward pixel spread_x))))
	(setq draws (cat draws (charge-draws view eye right up forward pixel spread_x)))
	;the chunks made, from a couple behind to a quarter of the ring ahead,
	;and those near drawn from the sun into its map
	(frame-mark 1)
	(defq sun_draws (list) sun_vals (list (list 'sun_lens sun_lens)))
	(each! (lambda ()
			(defq k (% (+ here (!) +ring_chunks) +ring_chunks))
			(when (elem-get had k)
				(push draws (list (+ chunk_ids k) vertex_in pixel_in (list sky_map sun_pic panel_bump panel_paint)))
				(and gpu (<= (!) +sun_chunks) (push sun_draws (list (+ chunk_ids k) sun_vals '() '() sun_files))))
			(when (defq id (elem-get build_ids k))
				(push draws (list id vertex_in pixel_in (list sky_map sun_pic panel_bump panel_paint)))
				(and gpu (<= (!) +sun_chunks) (push sun_draws (list id sun_vals '() '() sun_files)))))
		'() (neg +behind) +ahead)
	;the fight: the turrets near, where they are and what they aim at,
	;who fires, the bolts on their way and what they hit
	(frame-mark 2)
	(defq near_turrets (turrets-near craft) seconds (/ (n2d (- now began)) +second))
	(turrets-turn near_turrets dt)
	(fighters-step craft eye right seconds dt)
	(rocks-step eye right seconds)
	(charge-step seconds dt)
	(fight near_turrets craft way ring_up eye right seconds dt)
	(port-fight near_turrets craft way ring_up eye right seconds dt)
	(salvo craft eye right seconds)
	(orbit-calls-step seconds eye right)
	;the targets falling
	(bind '(c_draws c_sun) (collapses-step vertex_in pixel_in (list sky_map sun_pic panel_bump panel_paint) sun_vals seconds eye right))
	(setq draws (cat draws c_draws))
	(if gpu (setq sun_draws (cat sun_draws c_sun)))
	(frame-mark 3)
	;the bolts' light on the trench, the nearest four bolts and flashes,
	;put on the end of the list the ring's chunks and buildings, those
	;falling, the spokes and the hub are drawn with, those made before as
	;much as after
	(each (# (push pixel_in %0)) (bolt-lights eye seconds))
	;the wall turrets near, each its base square to the wall and its head
	;turned to the craft as it comes, else looking back up the trench; one
	;blown up its base blackened, its head gone; each's shadow cast in the
	;sun's map while it is near enough to fall in it
	(defq metal_in (cat (list (list 'sun_light sun_light) (list 'pillars_at (sky-from pillars_at))
				(list 'pillars_light pillars_light) (list 'eye eye) (list 'sky_pixels sky_pixels)
				(list 'seconds seconds) (list 'sun_on (if (and gpu (< detail +parts_plain)) +double_1 +double_0)) (list 'sun_texels (n2d +sun_texels))
				(list 'sun_bias (/ +sun_size (* (n2d +sun_texels) +sun_deep)))) *sky_axes*
			trench_in))
	;the fighters coming, each turned to its way and banked as it turns
	;across, its red eye bright, and its shadow cast in the sun's map while
	;it is near enough to fall in it
	(when fighter_had
		(each (lambda (f)
				(bind '(at frame &ignore) (fighter-at f))
				(bind '(& way up ax) frame)
				(bind '(& & & vx vy &ignore) f)
				(defq fw (vec-norm (nums-add (nums-scale way +fighter_speed) (nums-add (nums-scale ax (neg vx)) (nums-scale up vy))))
					fu (vec-norm (nums-sub up (nums-scale fw (vec-dot up fw))))
					bank (max (const (n2d -0.9)) (min (const (n2d 0.9)) (* (const (n2d 0.06)) vx)))
					bc (cos bank) bs (sin bank) side (vec-cross-3d fu fw)
					f_right (nums-add (nums-scale side bc) (nums-scale fu bs)) f_up (nums-sub (nums-scale fu bc) (nums-scale side bs)))
				(defq m (mat4x4-axes (nums-scale f_right +fighter_size) (nums-scale f_up +fighter_size) (nums-scale fw +fighter_size) at))
				(and gpu (< +sun_behind (ring-ahead (- (first f) along)) +sun_reach)
					(push sun_draws (list +mesh_fighter (list (list 'model m) (list 'sun_lens sun_lens)) '() '() part_sun_files)))
				(push draws (list +mesh_fighter (list (list 'model m) (list 'lens view) part_lens part_push)
					(cat (list (list 'sun (ring-sun-at sun frame)) (list 'tone +fighter_tone) (list 'heat +double_0) (list 'glare +double_1) (list 'own +fighter_own))
						metal_in) part_maps turret_files)))
			fighters))
	;the stray rocks, tumbling as they drift, their shadows cast while near
	(each (lambda (r)
			(defq at (rock-at r seconds) size (elem-get r 4))
			(bind '(x y z) (spin-axes (third r) (* (elem-get r 3) (- seconds (elem-get r 6)))))
			(defq m (mat4x4-axes (nums-scale x size) (nums-scale y size) (nums-scale z size) at))
			(and gpu (< +sun_behind (ring-ahead (- (first (ring-place at)) along)) +sun_reach)
				(push sun_draws (list (+ +mesh_rock (elem-get r 5)) (list (list 'model m) (list 'sun_lens sun_lens)) '() '() part_sun_files)))
			(push draws (list (+ +mesh_rock (elem-get r 5)) (list (list 'model m) (list 'lens view) part_lens part_push)
				(cat (list (list 'sun (ring-sun-at sun (list o way ring_up across))) (list 'tone +rock_tone) (list 'heat +double_0)
					(list 'glare +double_0) (list 'own +rock_own)) metal_in) part_maps turret_files)))
		rocks)
	;the beacons near, their brackets, lamps and turning reflectors
	(setq draws (cat draws (beacon-draws view eye seconds metal_in)))
	(bind '(cw_draws cw_sun) (catwalk-draws view eye seconds metal_in sun_lens gpu))
	(setq draws (cat draws cw_draws) sun_draws (cat sun_draws cw_sun))
	;the debris of blasts, shards glinting as they tumble and sparks
	(setq draws (cat draws (debris-draws view eye pixel seconds metal_in (ring-sun-at sun (list o way ring_up across)))))
	(when (every (const identity) turret_had)
		(each (lambda ((i ahead mid head aim tw tu into frame))
				(bind '(alive & heat &ignore) (elem-get turret_state i))
				(defq tsun (list 'sun (ring-sun-at sun frame))
					h_up (vec-unit (nums-sub tu (nums-scale aim (nums-dot tu aim))) tw)
					h_back (nums-scale aim +double_-1) h_x (vec-cross-3d h_up h_back))
				(defq mb (mat4x4-axes (nums-scale tw +turret_size) (nums-scale into +turret_size)
						(nums-scale (vec-cross-3d tw into) +turret_size) mid)
					mh (mat4x4-axes (nums-scale h_x +turret_size) (nums-scale h_up +turret_size) (nums-scale h_back +turret_size) head)
					cast (and gpu (< +sun_behind ahead +sun_reach)))
				(when cast
					(push sun_draws (list +mesh_turret_base (list (list 'model mb) (list 'sun_lens sun_lens)) '() '() part_sun_files))
					(if alive (push sun_draws (list +mesh_turret_head (list (list 'model mh) (list 'sun_lens sun_lens)) '() '() part_sun_files))))
				(push draws (list +mesh_turret_base
					(list (list 'model mb) (list 'lens view) part_lens part_push)
					(cat (list tsun (list 'tone (if alive +base_tone +wreck_tone)) (list 'heat +double_0) (list 'glare +double_0))
						metal_in) part_maps turret_files))
				(if alive (push draws (list +mesh_turret_head
					(list (list 'model mh) (list 'lens view) part_lens part_push)
					(cat (list tsun (list 'tone +head_tone) (list 'heat heat)
						(list 'glare (if (and (> ahead +track_near) (< ahead +track_far)) +double_1 +double_1/5))) metal_in)
					part_maps turret_files))))
			near_turrets))
	;the spokes' shafts and the hub, seen from all round the ring
	(each (lambda (made) (when made
			(push draws (list (+ +mesh_shaft (!)) vertex_in pixel_in (list sky_map sun_pic panel_bump panel_paint)))
			(if gpu (push sun_draws (list (+ +mesh_shaft (!)) sun_vals '() '() sun_files)))))
		shafts_had)
	(if hub_had (push draws (list +mesh_hub vertex_in pixel_in (list sky_map sun_pic panel_bump panel_paint))))
	(when frame_log
		(frame-mark 4)
		(. frame_log :add :draws (length draws)) (. frame_log :add :sun (length sun_draws))
		(. frame_log :add :turrets (length near_turrets)) (. frame_log :add :debris (. debris :count))
		(. frame_log :add :bolts (length bolts))
		(. frame_log :add :chunks (reduce (lambda (n d) (if (and (num? (first d)) (>= (first d) chunk_ids)) (inc n) n)) draws 0)))
	(sub-frames-frame render (cat draws
		;the sky, at the back, after all that hides it
		(list (list +mesh_sky '()
			(list (list 'forward (sky-to forward)) (list 'right (sky-to right)) (list 'up (sky-to up))
				(list 'spread (doubles spread_x +spread_y)) (list 'sun (sky-to (ring-sun-at sun (list o way ring_up across))))
				(list 'sky_pixels sky_pixels))
			(list sky_map) sky_files))
		;the grains of rocks broken up and the dust they shed, over what is
		;behind them
		(. grains :draws seconds
			(list (list 'lens view) (list 'eye eye) (list 'right right) (list 'up up) (list 'pixel pixel) (list 'pixels +bolt_pixels))
			metal_in '() grain_files)
		(. rock_dust :draws seconds
			(list (list 'lens view) (list 'eye eye) (list 'right right) (list 'up up) (list 'pixel pixel) (list 'pixels +dust_pixels))
			metal_in '() grain_files)
		;the fighters' trails, faint and seen through, so a fighter behind
		;one shows
		(. trail :draws seconds
			(list (list 'lens view) (list 'eye eye) (list 'right right) (list 'up up) (list 'pixel pixel) (list 'pixels +trail_pixels))
			(list (list 'hot +trail_colour) (list 'most +trail_most)) '() trail_files)
		(. bomb_trail :draws seconds
			(list (list 'lens view) (list 'eye eye) (list 'right right) (list 'up up) (list 'pixel pixel) (list 'pixels +trail_pixels))
			(list (list 'hot +trail_colour) (list 'most +trail_most)) '() trail_files)
		;the bolts, added to what is behind them, the bomb and the port's
		;glow
		(bolt-draws view eye pixel seconds) (port-draws view eye seconds))
		(if gpu (list (list "sun" +sun_texels +sun_texels :t sun_draws)) '()) sub_frames frames +mesh_sky)
	(frame-mark 5)
	(++ frames))

(defun set-zoom (at)
	; (set-zoom at)
	;the view the size of +sizes at, a size up or down, none past the ends
	(setq zoom (max 0 (min (dec (length +sizes)) at)))
	(set-size (elem-get +sizes zoom)))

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

(defun fly-show ()
	;the flight's button a filled circle while it flies, to hold it, a
	;circle while it is held
	(defq button (first (. *fly* :children)))
	(. button :set_text (num-to-utf8 (if flying +sym_run_hold +sym_run_go)))
	(def button :tip_text (if flying "hold the flight" "fly on"))
	(.-> *window* :layout :dirty_all))

(defun place-start ()
	;the craft back at the start of the ring, whole and flying straight
	(setq along +double_0 cx +double_0 cy +fly_drop cvx +double_0 cvy +double_0 speed +cruise aim_band :nil aim_across :nil auto_left +double_0 auto_mark :nil
		shield +double_0 port_done :nil bombs (list)))

(defun music-show ()
	;the play button a pause while the music is on
	(defq play (second (. *music* :children)) on (. music :title))
	(. play :set_text (num-to-utf8 (if on +sym_media_pause +sym_media_play)))
	(def play :tip_text (if on "pause" "play")))

(defun config-default ()
	(scatter (Emap) :version +config_version :name name :mode :auto :level 1 :large :nil :music :t
		:gpu_rung +sub_frames_rungs :place :nil :flying :t :station :nil))

(defun config-load ()
	;the defaults with what was kept laid over them,
	;docs/ai_digest/app_configuration.md
	(setq *config* (config-kept +config_file +config_version (config-default))))

(defun station-saved ()
	; (station-saved) -> (name level dead broken fallen hits ports port_done)
	;what of the station is blown up, by its name and level: the dead
	;turrets and broken catwalks, each by its number, the fallen buildings,
	;k j each, the hits on those standing, k j n each, the ports hit and
	;whether this lap's is
	(defq dead (list) broken (list) fallen (list) hits (list))
	(each (lambda (st) (unless (first st) (push dead (!)))) turret_state)
	(each (lambda (cw) (unless (elem-get cw 3) (push broken (!)))) catwalks)
	(each (lambda (f) (defq k (!)) (each (lambda (j) (push fallen k j)) f)) build_fallen)
	(each (lambda (h) (defq k (!)) (each (lambda (n) (if (> n 0) (push hits k (!) n))) h)) build_hits)
	(list name level dead broken fallen hits ports_hit port_done))

(defun station-restore (saved)
	; (station-restore saved)
	;the station as it was saved, (station-saved), if of this name and
	;level, before its chunks come, so they are made as they were left
	(bind '(was_name was_level dead broken fallen hits ports done) saved)
	(when (and (eql was_name name) (= was_level level))
		(each (lambda (i) (elem-set (elem-get catwalks i) 3 :nil)) broken)
		(turrets-set)
		(each (lambda (i) (turret-falls i)) dead)
		(defq i 0)
		(while (< i (length fallen))
			(push (elem-get build_fallen (elem-get fallen i)) (elem-get fallen (inc i)))
			(setq i (+ i 2)))
		(setq i 0)
		(while (< i (length hits))
			(elem-set (elem-get build_hits (elem-get hits i)) (elem-get hits (inc i)) (elem-get hits (+ i 2)))
			(setq i (+ i 3)))
		(setq ports_hit ports port_done done)))

(defun config-save ()
	;the place, how far along, across and down, how fast across and down,
	;and the speed, in thousandths, so the same name goes on from there,
	;and what of the station is blown up, (station-saved)
	(scatter *config* :name name :mode mode :level level :zoom zoom :music music_on
		:gpu_rung (. (. ladder :gpu) :rung) :flying flying
		:place (map (# (n2i (* %0 (const (n2d 1000))))) (list along cx cy cvx cvy speed))
		:station (station-saved))
	(config-keep +config_file *config*))

(defun next-frame ()
	;the next frame, if the last is whole
	(unless (. render :busy)
		(defq start (pii-time))
		(if shown (show-canvas))
		(new-canvas)
		(draw-frame)
		(setq given start frame_took (- (pii-time) start))
		(if frame_log (. frame_log :add :cpu frame_took))))

(defun detail-set ()
	;the sub-frames of the GPU's rung
	(defq rung (. (. ladder :gpu) :rung))
	(setq detail (sub-frames-past rung) sub_frames (sub-frames-rung rung)))

(defun pace ()
	(if (eql (get :kind render) :gpu) +pace_gpu +pace))

(defun main ()
	;one of it on this system, ./app.lisp: what is sent to it is not read
	(defq service (mail-declare (mail-mbox) "@Trench" "Trench 1.0"))
	(setq select (task-mboxes +select_size)
		render (Render-tris *canvas* +trench_vertex +trench_lit))
	(def render :clear +argb_black)
	(setq sun_blank (sun-picture 1))
	(. render :mesh +mesh_sky (sky-verts) (first sky_files))
	(. render :mesh +mesh_bolt (bolt-verts) (first bolt_files))
	(. render :mesh +mesh_bomb (bomb-verts) (first bolt_files))
	(. render :mesh +mesh_shard (particle-shard-mesh) +particle_vertex)
	(. render :mesh +mesh_spark (particle-streak-mesh) +particle_vertex)
	(setq debris (Particles (list +mesh_shard +mesh_spark) +debris_life))
	(. render :mesh +mesh_trail (particle-speck-mesh) +particle_vertex)
	(setq trail (Particles (list +mesh_trail) +trail_life) bomb_trail (Particles (list +mesh_trail) +bomb_trail_life))
	(. render :mesh +mesh_grain (particle-speck-mesh) +particle_vertex)
	(setq grains (Particles (list +mesh_grain) +grain_life) rock_dust (Particles (list +mesh_grain) +dust_life))
	(setq sky_map (. (shader-strip-picture (canvas-load "lib/gpu/data/space_sky.cpm"
			(+ +load_flag_noswap +load_flag_nodes))) :swap +swap_write)
		sky_pixels (apply (const doubles) (map (const n2d) (. sky_map :pref_size)))
		panel_bump (. (shader-strip-picture (canvas-load (cat *app_root* "data/panel_bump.cpm")
			(+ +load_flag_noswap +load_flag_nodes))) :swap +swap_write)
		panel_paint (. (shader-strip-picture (canvas-load (cat *app_root* "data/panel_paint.cpm")
			(+ +load_flag_noswap +load_flag_nodes))) :swap +swap_write))
	(config-load)
	(setq ladder (Details 0 (+ +sub_frames_rungs +detail_rungs) 0 (. *config* :find :gpu_rung) +rate_least +rate_most)
		mode (if (eql (defq kept_mode (. *config* :find :mode)) :hand) :aim kept_mode) level (ifn (. *config* :find :level) 1))
	(detail-set)
	(. *mode* :set_selected (ifn (find mode modes) 0))
	(setq level_picked level)
	(. *level* :set_selected level)
	(trench-set (. *config* :find :name))
	(when (defq place (. *config* :find :place))
		(bind '(a x y vx vy v) (map (# (/ (n2d %0) (const (n2d 1000)))) place))
		(setq along a cx x cy y cvx vx cvy vy speed v))
	(if (defq saved (. *config* :find :station)) (station-restore saved))
	(setq flying (. *config* :find :flying))
	(fly-show)
	;the size it was left at, or the large of before, fitted to the room
	;the screen has, the smallest too, (view-room)
	(set-zoom (ifn (. *config* :find :zoom) (if (. *config* :find :large) 1 0)))
	;the user's Jukebox favourites behind it, if it had them on
	(setq music (Music select +select_music) music_on (. *config* :find :music))
	(if music_on (. music :start))
	(music-show)
	;the engine, silent if there is no audio service or recording, and the
	;guns' and blasts' sounds
	(setq engine (Loop +engine_file +engine_rate +engine_peak) sounds (sounds-make))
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
				;a chunk made, of this trench, its mesh given to the render
				;and drawn from the next frame; the rest put in order again
				(when (and jobs (defq out (. jobs :answered msg)))
					(when (<= +rock_job (defq k (getf msg +chunk_reply_num)) (+ +rock_job 2))
						(. render :mesh (+ +mesh_rock (- k +rock_job)) (push (floats) (slice msg +chunk_reply_data -1)) (first turret_files))
						(elem-set rock_had (- k +rock_job) :t))
					(when (= (getf msg +chunk_reply_num) +fighter_job)
						(. render :mesh +mesh_fighter (push (floats) (slice msg +chunk_reply_data -1)) (first turret_files))
						(setq fighter_had :t))
					(when (<= +turret_job (defq k (getf msg +chunk_reply_num)) (inc +turret_job))
						(. render :mesh (+ +mesh_turret_base (- k +turret_job)) (push (floats) (slice msg +chunk_reply_data -1))
							(first turret_files))
						(elem-set turret_had (- k +turret_job) :t))
					(when (and (= (getf msg +chunk_reply_seed) seed) (>= (defq k (getf msg +chunk_reply_num)) +shaft_job)
							(< k +turret_job))
						(defq mesh (push (floats) (slice msg +chunk_reply_data -1)))
						(cond
							((= k +hub_job) (. render :mesh +mesh_hub mesh +trench_vertex) (setq hub_had :t))
							(:t (. render :mesh (+ +mesh_shaft (- k +shaft_job)) mesh +trench_vertex)
								(elem-set shafts_had (- k +shaft_job) :t))))
					(when (and (= (getf msg +chunk_reply_seed) seed) (< (getf msg +chunk_reply_num) +shaft_job))
						(defq k (getf msg +chunk_reply_num))
						(defq split (+ +chunk_reply_data (getf msg +chunk_reply_split)))
						(. render :mesh (+ chunk_ids k) (push (floats) (slice msg +chunk_reply_data split)) +trench_vertex)
						(elem-set had k :t)
						;its buildings, as they stand unless some were hit before
						;they came
						(. render :mesh mesh_next (if (or (nempty? (elem-get build_fallen k)) (some (# (> %0 0)) (elem-get build_hits k)))
							(ring-buildings-mesh seed k (elem-get build_fallen k) (elem-get build_hits k)) (push (floats) (slice msg split -1)))
							+trench_vertex)
						(elem-set build_ids k mesh_next)
						(setq mesh_next (inc mesh_next)))
					(jobs-order)
					(when (= out 0) (. jobs :close) (setq jobs :nil))))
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
						;a name from its start, all of it whole again, the same
						;name too
						(defq typed (get :clear_text *name*))
						(when (nempty? (rnd-name-key typed))
							(place-start)
							(trench-set typed)))
					((= id +event_fly)
						;held or let go, and the place kept at once; started at
						;another level picked, the station from its start at it,
						;all of it whole
						(setq flying (not flying))
						(when (and flying (/= level_picked level))
							(setq level level_picked)
							(place-start)
							(trench-set name))
						(fly-show)
						(config-save))
					((= id +event_mode)
						(setq mode (elem-get modes (. *mode* :get_selected)) aim_band :nil aim_across :nil))
					((= id +event_level)
						;taken up when the run is next started
						(setq level_picked (. *level* :get_selected)))
					;the keys held, for the throttle, and passed on, to the name
					((= (defq type (getf msg +ev_msg_type)) +ev_type_key_down)
						(defq key (getf msg +ev_msg_key_scode))
						(unless (find key held) (push held key))
						(. *window* :event msg))
					((= type +ev_type_key_up)
						(defq key (getf msg +ev_msg_key_scode))
						(if (defq at (find key held)) (setq held (erase held at (inc at))))
						(. *window* :event msg))
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id)) (= type +ev_type_wheel))
						;the wheel up faster, down slower
						(setq speed (max +speed_least (min +speed_most (+ speed (* (n2d (getf msg +ev_msg_wheel_y)) +wheel_step))))
							touched +double_0))
					((= id +event_prev) (. music :move -1))
					((= id +event_next) (. music :move 1))
					((= id +event_music)
						(setq music_on (not (. music :title)))
						(if music_on (. music :start) (. music :stop))
						(music-show))
					;the pointer over the picture is the stick, and off it, none
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id))
							(= (getf msg +ev_msg_type) +ev_type_mouse))
						(bind '(w h) size)
						(setq stick (list (- (/ (n2d (* 2 (getf msg +ev_msg_mouse_rx))) (n2d w)) +double_1)
							(- +double_1 (/ (n2d (* 2 (getf msg +ev_msg_mouse_ry))) (n2d h)))))
						;the left fires the guns, a press of the right a bomb
						(defq buttons (getf msg +ev_msg_mouse_buttons))
						(and (= pressed 0) (/= buttons 0)
							(setq buttons (case buttons (2 2) (3 +right_button) (:t +left_button))))
						(and (bits? buttons +right_button) (not (bits? pressed +right_button)) (setq bomb_asked :t))
						(setq pressed buttons firing (bits? buttons +left_button))
						(. *window* :event msg))
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id))
							(= (getf msg +ev_msg_type) +ev_type_exit))
						(setq stick :nil firing :nil pressed 0)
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
					(defq rate (/ (* frames 1000000) (- now since)) made (reduce (# (if %1 (inc %0) %0)) had 0))
					(if (. ladder :fit rate) (detail-set))
					(if frame_log (frame-log rate now))
					(. *status* :set_text (cat (str rate) " frames a second, " (str (n2i speed)) " m/s, ports hit " (str ports_hit)
							(if (and (not port_done) (< (port-ahead) +port_warn)) (cat ", PORT " (str (n2i (port-ahead))) " m") "") ", " (. render :how)
							(if (< made +ring_chunks) (cat ", " (str made) " of " (str +ring_chunks) " made") "")
							(if (> detail 0) (cat ", less " (str detail)) "")
							(sub-frames-status render sub_frames)
							(if (defq song (. music :title)) (cat ", " song) "")))
					(setq frames 0 since now)
					(if jobs (. jobs :refresh 30000000))))))
	(config-save)
	(. music :stop)
	(if engine (. engine :close))
	(sounds-close sounds)
	(if jobs (. jobs :close))
	(. render :close)
	(setq service :nil)
	(. *window* :close))
