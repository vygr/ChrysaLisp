(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/math/matrix.inc")
(import "lib/math/view.inc")
(import "lib/math/quaternion.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/app_view.inc")
(import "lib/events/escape.inc")
(import "lib/gpu/detail.inc")
(import "lib/gpu/sub_frames.inc")
(import "lib/gpu/shapes.inc")
(import "lib/gpu/space_sky.inc")
(import "lib/gpu/particles.inc")
(import "lib/gpu/sparks.inc")
(import "lib/gpu/bolts.inc")
(import "lib/gpu/lights.inc")
(import "lib/gpu/sun.inc")
(import "lib/gpu/day.inc")
(import "apps/demos/fleet/station.inc")
(import "apps/demos/fleet/section.inc")
(import "apps/demos/fleet/corvette.inc")
(import "apps/demos/fleet/hulls.inc")
(import "apps/demos/fleet/farm.inc")
(import "apps/demos/fleet/ships.inc")
(import "apps/demos/fleet/hull_wreck.inc")
(import "lib/wreck/budget.inc")
(import "apps/demos/fleet/fighters.inc")
(import "apps/demos/fleet/bomb.inc")
(import "apps/demos/fleet/shove.inc")
(import "apps/demos/fleet/shield.inc")
(import "apps/demos/fleet/mooring.inc")
(import "apps/demos/fleet/lift.inc")
(import "apps/demos/fleet/field.inc")
(import "apps/demos/fleet/world.inc")
(import "apps/demos/fleet/adrift.inc")
(import "apps/demos/fleet/names.inc")
(import "lib/gpu/charge.inc")
(import "lib/gpu/kernel.inc")
(import "lib/files/cache.inc")
(import "lib/motion/iframe.inc")
(import "lib/math/random.inc")
(import "lib/date/date.inc")
(import "apps/media/jukebox/music.inc")
(import "service/audio/app.inc")
(import "lib/consts/numbers.inc")
(import "lib/consts/scodes.inc")

;A fighter among an empire's fleet, at a station over a planet, its ships
;docked there, all of them armed: the sky of deep space, lib/gpu/space_sky.inc, and its planet,
;lib/gpu/shaders/planet.shader, under a time that turns them, drawn by a
;(Render-tris), lib/gpu/render_farm.inc, and you in the cockpit, the
;pointer the stick, flying where it says, or the autopilot flying it;
;its four guns firing bolts, and missiles, straight, Trench's and
;Armour's, lib/gpu/bolts.inc, with their charges, lib/gpu/charge.inc.

(enums +event +event_size
	(enum name fly mode prev music next day))

;the timer is last, what is first in the list is what is read first, and
;a frame can take longer than a tick
(enums +select 0
	(enum main tip music music_song music_tick timer task reply))

;a missile in flight, where it was fired from, its way as far as it goes
;in a second, when, and how far its trail is laid; and the flash of what
;has gone off, where, when, how long it lasts, how bright and its colour
(enums +missile 0
	(enum from vel born trail))
(enums +flash 0
	(enum at born life bright colour))

;a bolt for show, a battery's or a fighter's, which breaks nothing: where
;it was fired from, its way as far as it goes in a second, when, how
;wide, its colour, its side, :nil a battery's, when it is next to look
;ahead of it, and what it saw, (at when), (show-look)
(enums +show 0
	(enum from vel born wide colour side look_at met))

;the meshes by their numbers: the sky, the puffs, the bolts, the
;missiles, the shards and hot streaks of a hit's sparks, the bars, the
;glows, the discs of exhaust, the stalk, the station's parts,
;station.inc, and the batteries' houses and guns, battery.inc
(enums +mesh 1
	(enum sky dust bolt missile shard streak bar glow exhaust stalk)
	(erange part +part_size)
	(erange battery +battery_meshes)
	;a shield's generator, and one that can be shot down now, the last of a
	;host's batteries, shield.inc
	(erange shield +shield_meshes)
	;the shapes of the leaves of the ships' hulls, hull_wreck.inc
	(erange hull (length (hull-meshes)))
	;and their turrets come loose, turret.inc, next after them
	(erange turret +turret_size))

;the frame's sizes, the min and max buttons
(defq +sizes ''((854 480) (1366 768) (1706 960)) +small ''(854 480))

;how many times what this task took over a frame till the next, so it
;has a quarter of its node at most, all it needs when the GPU draws the
;frames, the GUI's and the GPU's child's turns the ones it gives way for
(defq +pace 4
	;how high the frame is at a distance of 1, and how near and far it sees
	+spread_y +double_1/2 +near +double_1 +far (n2d 20000)
	;the fighter: how fast it turns at most, by the stick, and rolls, by
	;the keys, radians a second; the share of the picture's half either
	;side of its middle in which the pointer turns it not; how long it takes
	;to come to a turn, a second; how fast it flies at most under thrust,
	;metres a second, forward and back or to the side, and how fast it
	;gets up to that, and eases off to a stop let go, metres a second
	;each second
	+turn_most (n2d 1.2) +roll_most (n2d 1.8) +stick_dead (n2d 0.08) +turn_ease (n2d 0.15)
	+speed_most (n2d 300) +speed_side (n2d 100) +speed_change (n2d 80) +speed_ease (n2d 30)
	;the autopilot: how fast it flies
	+auto_speed +double_0
	;semi-auto, you fly and it keeps you clear, (keep-clear): how far
	;apart it looks ahead at least, metres, in so many looks at most, how
	;clear of the station it keeps you, metres, and how far off straight
	;on it it feels for a way round, radians, kept so many frames while
	;still in the way
	+ahead_step (n2d 15) +ahead_samples 24 +ahead_clear (n2d 25) +ahead_feel (n2d 0.21) +clear_frames 8
	+second (n2d 1000000) +thousand (n2d 1000)
	;how often the place is kept if it has changed, in us
	+keep_every 5000000
	;the guns: four at the wing tips, each how far to the right of the
	;cockpit and how far up, in the order they fire, crossing over, as
	;Trench's craft's, and which fires next; a missile from so far under
	;the cockpit
	+gun_out (n2d 5.5) +gun_up (n2d 3.5) gun 0 +missile_down +double_2
	*guns* (list (doubles +gun_out +gun_up) (doubles (neg +gun_out) (neg +gun_up))
		(doubles +gun_out (neg +gun_up)) (doubles (neg +gun_out) +gun_up))
	;a bolt, Trench's craft's: how fast, how long it flies, how long and
	;wide, never thinner than so many pixels, its colour, and how bright it
	;lights what it passes, lib/gpu/lights.inc
	+bolt_speed (n2d 1000) +bolt_life (n2d 1.6) +bolt_long (n2d 24) +bolt_wide +double_1/2 +bolt_pixels +double_4
	;the batteries' bolts, Armour's foes': red, as wide as the gun's
	;emitter, longer and slower than yours to be seen as they come, never
	;thinner than so many pixels, gone once they have flown as far as a
	;battery locks on; Trench's turrets' zap, how loud and how far off half
	;as loud
	+foe_colour (doubles +double_1 (n2d 0.15) (n2d 0.1)) +foe_speed (n2d 300) +foe_long (n2d 16) +foe_pixels +double_2
	+foe_life +double_5 +foe_file "media/sounds/weapons/zap.wav" +foe_loud (n2d 0.7) +foe_heard (n2d 400)
	;the station's batteries' bolts, the same but green
	+station_colour (doubles (n2d 0.2) +double_1 (n2d 0.35))
	;the fighters', your squadron's yellow and the enemy's green
	+mates_colour (doubles +double_1 (n2d 0.85) (n2d 0.15)) +raiders_colour (doubles (n2d 0.15) +double_1 (n2d 0.2))
	;how long a battery's bolt flies before it may hit, clear of its ship
	+foe_clear (n2d 0.2)
	;how far ahead a bolt for show looks at once, seconds
	+show_look +double_1/10
	+bolt_colour (doubles (n2d 0.3) (n2d 0.6) +double_1) +bolt_bright (n2d 2.5)
	;a missile, Armour's but straight: how fast, how long till it goes off,
	;how long and wide, how fast it spins, its colour, how bright its motor
	;lights what it passes, and the flash as it goes off, how long it lasts
	;and how bright it is at first, dying away
	+missile_speed (n2d 200) +missile_life +double_4 +missile_long +double_4 +missile_wide +double_1 +missile_spin +double_9
	+missile_colour (doubles +double_1 (n2d 0.55) (n2d 0.15)) +missile_bright +double_5
	;the corvette's engines: how hard they burn docked, 1 under way, their
	;flicker, the plume of glow out of each funnel, its colour, how long it
	;is at least and more as they burn, how wide of the mouth, and its
	;glows, one in another from the mouth, the longest the narrowest, each
	;so much narrower and how bright
	+engine_idle (n2d 0.45) +engine_flicker (n2d 0.05) +plume_colour (doubles (n2d 0.45) (n2d 0.7) +double_1)
	+plume_least +double_4 +plume_more (n2d 40) +plume_wide (n2d 1.4) +plume_glows 4 +plume_narrower (n2d 0.22)
	+plume_bright (n2d 0.3)
	+burst_life (n2d 0.8) +burst_bright (n2d 40)
	;its trail, discs of exhaust so far apart behind it, so big, the most
	;a frame, lasting so long, how much they hide and their colour; and its
	;fire as it goes off, specks flung out, how many, how far out they
	;begin, how fast, how big, lasting so long and how much they hide; the
	;least pixels one is across, and nothing pulling them
	+trail_life (n2d 0.35) +trail_apart (n2d 0.45) +trail_size (n2d 0.375) +trail_specks 24 +trail_hide +double_1
	+trail_colour (doubles (n2d 0.55) (n2d 0.75) +double_1)
	+flare_life (n2d 0.7) +flare_specks 90 +flare_out +double_4 +flare_fast (n2d 22) +flare_size (n2d 2.2) +flare_hide (n2d 0.8)
	+puff_pixels +double_2 +no_pull (doubles +double_0 +double_0 +double_0)
	;what of the ring is blasted to dust, a puff of grey metal where it
	;was, lit by the sun: so many specks a metre of its size, no fewer, no
	;more, nor more than so many a frame all told, each so big at least,
	;thrown out so fast, lasting so long, how much they hide and how soft
	;they are to their edges
	+debris_specks (n2d 6) +debris_least 4 +debris_most 20 +debris_frame 400 +debris_size (n2d 0.3)
	+debris_throw (n2d 2.5) +debris_life (n2d 2.5) +debris_hide (n2d 0.7) +debris_soft (n2d 0.4)
	+debris_grey (doubles (n2d 0.6) (n2d 0.62) (n2d 0.66)) +debris_light (doubles (n2d 1.15) (n2d 1.12) (n2d 1.08))
	;what the energy cells flown through have made of the black hole bomb's
	;charge, 0 to 1, and what each adds; and how loud one is as it is taken,
	;how much of its sound, seconds, 5 as it was made, and how that fades
	;the bomb's charge, and what it starts with, a full one
	bomb_charge +double_1 +charge_start +double_1 +cell_charge (/ +double_1 (n2d 19.999)) +cell_loud +double_1/4 +cell_long +double_1/2 +cell_fade `'(,(n2d 0.01) ,(n2d 0.08) ,(n2d 0.6) ,(n2d 0.35))
	;how far off a cell or a pod is drawn in to you, and how fast it comes
	;by the time it is by you
	+scoop_far (n2d 120) +scoop_speed (n2d 150)
	;the bomb, ./bomb.inc: asked for, B; since when it charges, :nil if it
	;does not, and how long till it goes, as its sound has it; the hole that
	;is out, :nil none, how fast it goes; what pulls it, (hole-pulls), and
	;which of those is looked at next; how far it draws what is loose, and
	;how hard; no bite with more than so many moving; how wide its ring is,
	;of its size, how far out it is drawn, and the least pixels it is
	;across; its light, and its sound, which runs so long, how loud, and
	;when the next of that is
	bomb_asked :nil bomb_since :nil +bomb_wait (n2d 7) hole :nil +hole_speed (n2d 150) hole_pulls (list) hole_look 0
	;what of a section is falling in to it: how fast, how many things of
	;it a frame, and how many of a wreck may be loose for more to be
	hole_crush (list) +crush_fast (n2d 60) +crush_few 40 +crush_room 180
	+hole_far (n2d 400) +hole_draw (n2d 150) +hole_skin +double_2 +hole_patches (n2d 1.2) +hole_storeys (n2d 1.3) +hole_slabs 2 +hole_torn (n2d 0.7) +hole_ring +double_3 +hole_half (n2d 6.5) +hole_pixels +double_3
	+hole_bright (n2d 14) +hole_light (doubles (n2d 0.7) (n2d 0.82) +double_1) +hole_fizz 5
	+charge_file "media/sounds/weapons/charge.wav" charge_sound :nil

	;what is heard of it: nothing till it breaks something, then a crunch,
	;any two of these at once, low, louder the more it has broken since the
	;last, no fewer than so many, and no sooner after it, least and most,
	;seconds
	+crunch_files ''("media/sounds/impacts/crunch_1.wav" "media/sounds/impacts/crunch_2.wav" "media/sounds/impacts/crunch_3.wav" "media/sounds/impacts/crunch_4.wav"
		"media/sounds/impacts/crunch_5.wav" "media/sounds/impacts/crunch_6.wav" "media/sounds/impacts/crunch_7.wav")
	crunch_sounds (list) hole_broke 0 crunch_next +double_0 +crunch_parts 4 +crunch_full (n2d 60) +crunch_soft (n2d 0.35) +crunch_loud (n2d 0.9)
	+crunch_low (n2d 0.45) +crunch_high (n2d 0.9) +crunch_least (n2d 0.12) +crunch_most (n2d 0.5) +crunch_heard (n2d 600)
	+hole_files `'("lib/gpu/shaders/part_reversed_vertex.shader" ,(cat *app_root* "hole.shader"))
	;over a frame the GPU has bent round it, hole_frame.shader, and how much
	;nearer than it a thing is that is not bent, and hides it, and how many
	;rings out it bends, how far past it what hides a shot is looked for,
	;and how wide about a shot is not bent, of its width, (front-draws)
	+hole_over_files `'("lib/gpu/shaders/part_reversed_vertex.shader" ,(cat *app_root* "hole_over.shader"))
	;shield_fell, the parts of what has lost its shield since all there is
	;was counted, (loose-clear);
	;the shields, shield.inc, one a zone, (zone-of): where each one's
	;generator is, +site, and how many parts it is round, 0 till asked; the
	;harm of a bolt and of a missile; how far off a hull the bomb meets it, and a
	;shot is on it, and how often it rings as the bomb is thrown off one,
	;shield_rang the last time; how big a dome is of what it stands
	;on, no less and no more, and of how wide that is, and how much of the
	;place found for it it is then made, +dome_size; how flat it is there, of its size,
	;how far out it is felt for from, and how much its middle counts against
	;how high it is; and a flash of it
	shields :nil shield_sites (list) shield_domes (list) shield_parts (list) shield_overs (list) shield_fell 0 +bolt_harm (n2d 0.09) +missile_harm (n2d 0.55) +shield_out (n2d 12) +shield_touch +double_2 +shield_rings +double_1/4 shield_rang +double_0
	+dome_share (n2d 0.02) +dome_least +double_4 +dome_most (n2d 12) +dome_flat (n2d 0.35) +dome_over +double_5 +dome_middle (n2d 0.3) +dome_wide (n2d 0.3) +dome_size (n2d 0.8)
	+shield_colour (doubles +double_1 (n2d 0.12) (n2d 0.85))
	;how fast one that can be shot down now beats, radians a second
	+ready_beat +double_8
	;how many of the generators nearest you have a gauge, (shields-due),
	;and its colours, what is left, past that, and none left
	+dues_most 3 +dues_colours `'(,+shield_colour ,(doubles (n2d 0.16) (n2d 0.02) (n2d 0.13)) ,(doubles +double_1 (n2d 0.75) (n2d 0.95)))
	;a ship of too many parts for one: how far aft along it the next's
	;sections start, so each is round some 5,000 to 9,000; of each ship
	;then the zone of each of its sections, :nil one that has the one; and
	;of each design the boxes of its sections and how many parts each is of
	*ship_splits* `((,+ship_carrier 470) (,+ship_capital 520 780 1060)) ship_zones (list)
	kind_boxes (map (const (lambda (&ignore) :nil)) *designs*) kind_slabs (map (const (lambda (&ignore) :nil)) *designs*) kind_parts (map (const (lambda (&ignore) :nil)) *designs*)
	;the ripples on them, each (vessel at size life born), where in that
	;one's frame; how many at once; how wide each gets, metres, and how
	;long it takes, of a bolt, a missile, a shield that falls and the bomb;
	;and the vessel whose shield the last shot met
	ripples (list) +ripples_most 8 +ripple_bolt `'(,(n2d 9) ,(n2d 0.45)) +ripple_missile `'(,(n2d 24) ,(n2d 0.7))
	+ripple_fall `'(,(n2d 160) ,(n2d 1.6)) +ripple_bomb `'(,(n2d 420) ,(n2d 2.2)) shield_met :nil
	+hole_frame_files `'("lib/gpu/shaders/sky_reversed_vertex.shader" ,(cat *app_root* "hole_frame.shader"))
	+hole_none (doubles +double_0 +double_0 +double_1 +double_0) +hole_front (n2d 300) +hole_behind (n2d 120) +hole_front_file `(cat *app_root* "hole_front.shader") +hole_bends (n2d 2.4) +hole_past (n2d 600) +shot_mask +double_3
	+hole_shot_files ''("lib/gpu/shaders/part_vertex.shader" "apps/demos/fleet/hole_shot.shader")
	;the charges of the bolts and the missiles, Armour's: what a shot takes,
	;how soon the next may go, how long after the last it begins to come
	;back and how fast; and how far in front of the eye their gauges and
	;the sight are drawn, all else further, and how far off a shot is aimed
	;at what is under the sight, if that is nothing, and how near its line
	;a thing adrift is aimed as far off as
	bolt_charge (Charge (const (n2d 0.03)) (const (n2d 0.14)) +double_1/4 (const (n2d 0.35)))
	missile_charge (Charge (const (n2d 0.17)) +double_1/4 +double_1/2 (const (n2d 0.08)))
	+bar_at (n2d 1.2) +sight_far (n2d 4000) +sight_near +double_10 +zero_way (doubles +double_0 +double_0 +double_0)
	;the shots' sounds: how loud a bolt, how far to the side the guns are
	;heard and a blast at most, of 1, and how far off a missile going off
	;is half as loud
	+shot_file "media/sounds/weapons/laser.wav" +launch_file "media/sounds/engines/launch.wav" +boom_file "media/sounds/explosions/boom.wav"
	+hit_file "media/sounds/energy/shield_hit.wav" +thud_file "media/sounds/impacts/thud.wav" +cell_file "media/sounds/energy/small_energy_4.wav"
	+shot_loud (n2d 0.6) +gun_pan (n2d 0.235) +hit_pan (n2d 0.78) +missile_heard (n2d 250)
	;a bolt's hit, a shield's if what it hits has one, a thud if not, no
	;two alike: how low and how high it is pitched, how loud, of 1, your own
	;shield's how much of that, and how
	;far off it is heard half as loud; and when the next may begin, no
	;sooner than +hit_apart after the last; who has a shield: the corvette,
	;the shield round it its keep out, and you, so far round you, not the
	;station
	hit_next +double_0 thud_sound :nil +fighter_shield (n2d 6)
	+hit_low (n2d 0.95) +hit_high (n2d 1.05) +hit_loud (n2d 0.6) +shield_loud (n2d 0.3) +own_loud +double_1/2 +hit_heard (n2d 300) +hit_apart (n2d 0.12)
	;a ship casting off, how far off it is half as loud, and its pitch, low
	+cast_heard (n2d 400) +cast_pitch +double_1/2
	shot_sound :nil launch_sound :nil boom_sound :nil hit_sound :nil cell_sound :nil
	;the batteries, battery.inc, of each host that has them, vessels,
	;and their bolts in flight, each (from vel born wide colour side), and their
	;zap
	armed_guns :nil gun_tables (list) foe_bolts (list) foe_sound :nil
	;the fighters, ./fighters.inc, yours and the enemy's, and their
	;instances as last flown; theirs come out of a carrier's bays, so far
	;clear of where one stands, as fast, and yours by where you start, so
	;far apart; what a pod adds to the missiles' charge, of
	;full, and the most of that they hold; how wide a bolt of
	;theirs is, in metres, and how long it flies; how near one a missile
	;goes off to blow it up; the specks as one does, and its smoke once it
	;has been hit, a puff every so many frames; and how near one passes to
	;be heard, no sooner than so long after the last
	fighters :nil craft_insts (list) +bay_clear +double_10 +bay_speed (n2d 45) +wing_apart (n2d 28) +pod_charge +double_2 +pod_most +double_10
	+craft_bolt (n2d 0.3) +craft_bolt_life (n2d 1.2) +craft_blown (n2d 14) +craft_specks 40 +smoke_every 4 +smoke_size (n2d 1.1)
	+flyby_near (n2d 60) +flyby_apart (n2d 1.5) +flyby_loud (n2d 0.7) flyby_next +double_0
	+flyby_files ''("media/sounds/engines/flyby_1.wav" "media/sounds/engines/flyby_2.wav" "media/sounds/engines/flyby_3.wav") flyby_sounds (list)
	+burst_files ''("media/sounds/explosions/small_1.wav" "media/sounds/explosions/small_2.wav" "media/sounds/explosions/small_3.wav") burst_sounds (list)
	;the batteries' houses and guns as last posed, of each host, a floats
	;of their instances for each of (turret-meshes), or :nil if none,
	;(guns-step)
	guns_insts (list)
	;the box of each of the meshes of the parts and the
	;batteries, by their numbers from +mesh_part, (vec-bounds-box)
	mesh_boxes (list)
	;the farm that makes the ways they may face, ./child.lisp, till all
	;have come
	jobs :nil
	;the thrust's roar, Space's, media/sounds/engines/thrust.wav, the voice
	;it is held on and how loud it was last, :nil let go; how loud the
	;drive forward and the thrusters any other way, of 1, how long its
	;loop is, seconds, and its envelope, quickly up as the fighter thrusts
	;and dying away as it stops
	+thrust_file "media/sounds/engines/thrust.wav" thrust_sound :nil thrust_voice :nil thrust_on :nil
	+thrust_loud (n2d 0.8) +thrusters_loud (n2d 0.45) +thrust_long +double_6
	+thrust_shape `'(,(n2d 0.15) ,+double_0 ,+double_1 ,(n2d 1.2))
	;the bolts flying, each (from vel born), and the missiles, each (from
	;vel born trail_gone); the flashes of those gone off, each (at born
	;life bright colour); their trails and fires; the way the next shot
	;goes, the sight's or ahead; the left button held, a press of the right
	;asking for a missile, a first press saying which by its number, 3 the
	;right, a move with them down by bits, as the window gives them
	bolts (list) missiles (list) flashes (list) trail :nil flare :nil debris :nil aim_way :nil
	firing :nil pressed 0 missile_asked :nil +left_button 1 +right_button 4
	sky_files (list "lib/gpu/shaders/sky_reversed_vertex.shader" (cat *app_root* "sky.shader"))
	;the planet, lib/gpu/shaders/planet.shader: how big, metres, and how
	;high the battle is over it, in its radii, the least and the most, by
	;the seed; the way to it, opposite the Pillars; the most its pole
	;leans either way, by the seed; how many times it turns as the time
	;goes once round: none, every world an elevator world till the seed
	;says which, the planet turning with the station over its foot, as a
	;film has it, the sun going round them both
	+planet_radius (n2d 6000000) +orbit_low +double_1 +orbit_high (n2d 1.6) +tilt_most (n2d 0.4) +planet_turns +double_0
	;the space elevator, its station at the middle of the battle, where the
	;world starts, in a synchronous orbit as a film has it, its stalk up to
	;it from the ground and no further, no counterweight past it, exotic
	;matter holding it up as it holds the stalk together: how wide
	;the stalk is, metres; how far each way from the eye its mesh is drawn,
	;apps/demos/fleet/stalk_mesh.shader, the sky drawing it beyond,
	;apps/demos/fleet/stalk.shader; where you start, so far down the stalk
	;from the station and to its side; how fast its climbers get faster to
	;the middle of a run and slower from it, on magnetic rails, their
	;linear motors of exotic matter, as fast as a film likes, as near 1 g
	;felt all the way as can be, the passengers turned over at the middle:
	;at the ground's end 0.75 g, the ground's own pull on top of it, 1.5 g
	;felt leaving it, brief, as most can bear, 1 g felt higher, and at the
	;station's 1.2 g, the planet's pull, faded there, part of it, 1 g
	;felt; and where you start, so far up the stalk's way from the
	;station's middle, so far out from it along the sun's axis and so far
	;across it, between the solar wings, beside the corvette docked on the
	;spindle's top, facing its middle, its length across the view
	+stalk_wide (n2d 40) +stalk_near (n2d 15000) +start_up (n2d 470) +start_out (n2d -210) +start_across (n2d -130)
	+alone_up (n2d 280) +alone_out (n2d -460) +alone_across (n2d -140)
	+climber_ground (n2d 7.36)
	;how far the fighter is kept from the stalk and the station, metres
	+keep_clear (n2d 8) +keep_faces 4
	;a piece adrift so long, metres, at the least is met by a fighter, yours
	;or any, so far round its middle, so heavy as the pieces are; one ahead
	;gone round from so near it; and how fast you met one that is heard
	+bump_least +double_6 +bump_wide +double_4 +bump_mass (n2d 600) +bump_round (n2d 25) +bump_heard +double_2
	;how far off the face it meets what a shot does is, so it lights it
	+flash_off (n2d 1.5)
	;a bolt's hit, its flash, how long and how bright, and its sparks,
	;lib/gpu/sparks.inc, Armour's: how many shards and hot streaks,
	;and how many streaks off a shield, no shards; the sun's light on the
	;shards and the sky's, and the shaders
	+spark_life (n2d 0.3) +spark_bright +double_8 +hit_shards 3 +hit_streaks 14 +held_streaks 3
	+spark_daylight (doubles (n2d 1.5) (n2d 1.455) (n2d 1.38))
	+spark_above (doubles (n2d 0.03) (n2d 0.035) (n2d 0.05))
	sparks :nil +sparks_files `'(,+particle_reversed_vertex "lib/gpu/shaders/spark_lit.shader")
	;the station's parts, ./station.inc, their shaders, and as they are
	;drawn into the sun's map
	+station_files ''("apps/demos/fleet/station_vertex.shader" "apps/demos/fleet/station_lit.shader")
	+station_sun_files ''("apps/demos/fleet/station_sun.shader" "lib/gpu/shaders/sun_depth.shader")
	+battery_files ''("apps/demos/fleet/battery_vertex.shader" "apps/demos/fleet/station_lit.shader")
	+battery_sun_files ''("apps/demos/fleet/battery_sun.shader" "lib/gpu/shaders/sun_depth.shader")
	+stalk_files ''("apps/demos/fleet/part_shade_vertex.shader" "apps/demos/fleet/stalk_mesh.shader")
	;the ring's sections as what can be wrecked, ./section.inc, one wreck
	;of all of them, its sections' trees by their uses, (section-bases),
	;and its box; the sections hit, by their numbers; how far a bolt's blast reaches on
	;them, a panel or two, and a missile's, a bay of each storey round it
	+section_files ''("apps/demos/fleet/section_vertex.shader" "apps/demos/fleet/station_lit.shader")
	+section_sun_files ''("apps/demos/fleet/section_sun.shader" "lib/gpu/shaders/sun_depth.shader")
	;what can be wrecked of every vessel, ./hull_wreck.inc, one each, in
	;the order of vessels, :nil till it is hit; what the meshes of the last
	;thing that has its own are numbered from, (ids-new); the
	;frame of each as it stands now, (at turn), and of its host,
	;(guns-step); and of each design its tree, and how one is drawn till it is
	;hit, (moulds-new)
	+hull_files ''("apps/demos/fleet/block_vertex.shader" "apps/demos/fleet/station_lit.shader")
	+hull_sun_files ''("apps/demos/fleet/block_sun.shader" "lib/gpu/shaders/sun_depth.shader")
	+turret_files ''("apps/demos/fleet/turret_vertex.shader" "apps/demos/fleet/station_lit.shader")
	+turret_sun_files ''("apps/demos/fleet/turret_sun.shader" "lib/gpu/shaders/sun_depth.shader")
	wrecks (list) ids_last 0 wreck_frames (list) host_places (list) moulds (list)
	;those hit, by their numbers, and how far their pieces are still shot
	;at; and of each vessel its sections hit, their hulls met no more
	wrecks_hit (list) +wrecks_far (n2d 800) sections_open (list)
	;all that is loose but what turns with the ring, one wreck, craft_n's,
	;(loose-new), and the world as it is in the station's frame; and more
	;batteries than any host has
	loose :nil world_in_station :nil +turret_rows 1024
	;the parts of ships come away, each a vessel after all of the fleet's,
	;an (Adrift), how often a ship hit is looked at for one, (parts-off),
	;when it next is, of each, and how many of its own size off one is
	;lost, in your view and out of it
	isle_blast :nil isles (list) +isle_every (n2d 0.2) isle_next (Fmap 11) stood_were (Fmap 11) +isle_specks 120 +isle_speck (n2d 0.06)
	;the spokes broken, their sections of the ring let go of, and those
	;with nothing left at their feet
	spokes_broken (list) feet_gone (list)
	;of each host its turrets that aim no more, live in its wreck, by their
	;rows; how far out from its host's middle one is at most and its reach;
	;how near one a shot goes off to be a hit on it, of the blast's reach;
	;of each design of ship the parts its turrets stand on and its engines'
	;plasma is of, (hull-feet); and how fast one comes loose, metres a second
	turrets_off (list) +turret_reach (n2d 12) hosts_reach (list) +turret_share (n2d 0.25) hull_feet (map (const (lambda (&ignore) :nil)) *designs*) mouth_feet (map (const (lambda (&ignore) :nil)) *designs*) +loose_out (n2d 1.5) +loose_away +double_2 +loose_spin (n2d 0.4)
	ring :nil ring_bases :nil ring_box :nil ring_hit (list) +bolt_reach (n2d 9) +missile_reach (n2d 20)
	;the sun's map, lib/gpu/sun.inc, of the shade of what stands in the
	;sun, the station: so many pixels across, a square so wide about the
	;station, as wide as it is, so a moving shade's edge steps no more
	;than half a metre, from so far nearer the sun than it to so far
	;further, as deep as it is, its depth in steps of 3 cm, finer than a
	;face's relief, so a face is not shaded by itself in patches that
	;crawl as the sun turns; the stalk under it, further, is still in its
	;shade, lib/gpu/shaders/sun.shader; and how far out
	;from a face, in its pixels, a place is looked up in it; the shaders of
	;what is drawn into it, and the map when the GPU does not draw the frame
	+sun_texels 4096 +sun_size (n2d 1800) +sun_deep (n2d 2000) +sun_push +double_3
	;each ship's own sun's map, (ship-lens), so many pixels across, about
	;its middle, as wide and deep as it reaches each way and a quarter
	;more, as (sun-lit) fades its shade over the edge of a map: a pixel
	;of 8.5 cm on a corvette, its depth in steps of 5 mm; what is nearer
	;the sun, a ship or the station, flattened onto its near face,
	;./station_sun.shader; each map drawn of only what reaches it,
	;(sun-casters), a ship's batteries by its own reach and so much more
	;while it is in view, (ship-maps): every frame if the eye is within
	;+ship_near of it or it is on its way out, else one ship a frame in
	;turn, the map kept on the GPU, ship_maps each ship's (lens size deep)
	;its map was last drawn by, ship_turn whose turn was last
	+ship_texels 4096 +ship_more (n2d 2.5) +guns_reach (n2d 10) +ship_near (n2d 400) +ship_round (n2d 1.25)
	ship_maps (list) ship_turn 0
	;the station's own map drawn every frame any of the ring is in view, as
	;it turns: read a frame late its spokes are in their own shade; else
	;every other; the view it was last drawn by, and how far round it is
	sun_kept :nil +station_round (n2d 900)
	;what is loose let go of, (loose-clear): how many times its size off,
	;out of view and in it, where a leaf is two pixels; how many may be
	;loose of all there is, and so many over that go a frame; and for how
	;long the ways you faced are kept, how often one is, so what is
	;behind you as you glance away is there as you look back
	+loose_near (n2d 100) +loose_far (n2d 400) +loose_most 400 +loose_go 16 +seen_for +double_3 +seen_every (n2d 0.75)
	;and how many parts there may be in all, loose, of what is open and of
	;what no shield is round, as many as are drawn at 60 frames a second
	+scene_most 16000 scene_budget (Budget +loose_most +scene_most +loose_go)
	views_seen (list) look_frame :nil
	;the close map round the eye, lib/gpu/shaders/close.shader, so many
	;pixels across, so wide and deep, its middle so far of its size ahead
	;of the eye: a pixel of 5.9 cm, its depth in steps of 9 mm, so the
	;shade of a battery or a spoke near is as sharp as a ship's on itself
	+close_texels 4096 +close_size (n2d 240) +close_deep (n2d 600) +close_ahead (n2d 0.25)
	sun_blank :nil
	;the stalk's face, its bump and its paint, apps/demos/fleet/bake_stalk.lisp
	stalk_bump :nil stalk_paint :nil hull_bump :nil
	;the sheet of the ships' names' letters, how wide each is and how high,
	;pixels, (name-sheet), and each ship's name as its draw's inputs,
	;(name-vals)
	name_sheet :nil name_widths :nil name_high 0 name_vals (list)
	planet_way (vec-norm (nums-scale pillars_at +double_-1))
	;the time, 0 to 1: as it goes once round, in +day_slow seconds, the
	;fleet goes round its orbit, seen as the sun going round the sky, from where
	;Space has it, behind the planet and back, about the way across the
	;two, and the planet turns +planet_turns times, (Day)
	+day_slow (n2d 1800) day :nil
	sun_axis (vec-norm (vec-cross-3d sun_at planet_way))
	;the station's frame, held still: the ways across, along and up its
	;axis, from the planet, right handed, and the turn from the world into
	;it and back; where each ship of the fleet is and how it is turned,
	;fleet_at, (fleet-places), their designs of *designs*; the
	;host of *hosts* and the design of every vessel, the ships, then the
	;station's docks, its spokes, every +armed_every armed, what has come
	;off the fighters, craft_n, in the world's frame, and its solar wings; and all of it as what may be met, baked
	;of its meshes, ./hulls.inc
	station_frame (list (defq _ (vec-norm (vec-cross-3d (nums-scale planet_way +double_-1) sun_axis)))
		(vec-cross-3d (nums-scale planet_way +double_-1) _) (nums-scale planet_way +double_-1))
	*carrier_bays* (carrier-bays) station_turn (apply (const quat-axes-turn) station_frame) station_back (quat-conj station_turn)
	fleet *home_fleet* fleet_at (fleet-places station_frame fleet) fleet_ships (fleet-kinds fleet)
	station_vessels (cat (map! (# (if (= (% (!) 2) 0) +ship_dock +ship_clamp)) '() 0 +docks) (list +ship_berth) (map! (# (if (= (% (!) +armed_every) 0) +ship_spoke +ship_bare)) '() 0 +ring_sections) (list +ship_craft +ship_solar +ship_solar))
	;and with no stalk its spindle and its hub, that then may be broken
	core_vessels (cat (list +ship_core_low +ship_core_top) (map! (const (lambda () +ship_wedge)) '() 0 +wedges))
	vessels (cat fleet_ships station_vessels)
	craft_n (find +ship_craft vessels) craft_place (frame-back *vessel_own*) craft_model (frame-model (list +zero_way (quat-unity)))
	;the station's meshes and its ring's solids, of which hulls are
	hulls :nil part_meshes (list) ring_solids (list)
	;each ship's mooring, ./mooring.inc, in the order of fleet_ships, :nil
	;for one that stands off from the start
	moorings (list)
	;the big things that meet, ./shove.inc, made as the first of them
	;moves, each ship by its number, each part come away by its own and the
	;station by +shove_station; how each ship knocked goes, an Adrift, :nil
	;one that has not been; how much of that its engines take off a second;
	;how slow a knock moves no ship; and one heard, how fast they closed at
	;least, how fast as loud as it gets, how low, and how long till the next
	;is heard; and of each vessel in the world of what is loose, by its
	;number, where its walls are there, (vessel-hold), and if any of that
	;moves it, (. shoves :lend)
	holds (Fmap 31)
	;the ring among the wrecks what is loose is taken from, by its key and
	;what it is drawn by, and the frames counted, (turning-take)
	+taken_ring -1 take_frame 0
	;how far from you a car knocked loose is let go of, and how far down the
	;stalk one is drawn, metres
	+lift_far (n2d 2000) +lift_sight (lift-below +lift_seen)
	shoves :nil +shove_station -1 knocked (list) +ship_steady (n2d 0.16) +ship_budge (n2d 0.02)
	+knock_least (n2d 0.25) +knock_full (n2d 4) +knock_low (n2d 0.35) +knock_apart (n2d 0.35) knock_next +double_0
	;a ship's place in the frame of its sections, (vessel-frame)
	+vessel_place `'(,(doubles +double_0 +double_0 +double_0) ,(quat-axis-angle (doubles +double_0 +double_1 +double_0) +double_hpi))
	;the planet of the seed: how far its middle is, in its radii, its pole,
	;and how far round it is turned at the start; the time, 0 to 1 round,
	;where it started, where it is, when a hand last had its slider, and
	;the way to the sun then
	;and what world it is, ./world.inc
	*rings_none* (list (doubles +double_0 +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0))
	;one with rings is seen from further off, all of them in view, from over
	;their one side or the other, its pole leant to you or away
	+ringed_low (n2d 2.3) +ringed_high (n2d 3) +ringed_least (n2d 0.28) +ringed_most (n2d 0.5)
	world (world-of "home fleet") planet_far +double_3 pole sun_axis meridian_at +double_0
	;the planet's maps, of its seed, apps/demos/fleet/planet_bake.shader, so
	;many pixels, kept, cache/fleet/, ./farm.inc; the maps,
	;its colours, what it is and its clouds, and their sizes, pixels
	+planet_map_sizes ''((4096 2048) (4096 2048) (4096 2048)) +planet_bake "apps/demos/fleet/planet_bake.shader"
	+moon_map "lib/gpu/data/moon.cpm"
	*planet_sources* (list +planet_bake "lib/gpu/shaders/noise.shader" "apps/demos/fleet/world.inc" +moon_map)
	planet_map :nil planet_info :nil planet_cloud :nil planet_pixels :nil cloud_pixels :nil
	;how many times its weather goes from one to the other and back as the
	;time goes once round, a whole number, so it goes on smooth past the
	;turn of the time
	+cloud_cycles (n2d 12)
	;its three great storms, each a way out in its map's frame and its
	;radius, radians, as the bake has them
	*storm_radii* (list (const (n2d 0.32)) (const (n2d 0.26)) +double_1/5) storm_vals '()
	sun_way sun_at
	;the seconds since the app began, as the frame being drawn has them
	seconds_now +double_0
	;the sky's map, of all of it, and its size in pixels
	sky_map :nil sky_pixels :nil
	;the fighter: where it is, its turn, how fast it turns now about its
	;own across, up and back, how fast it flies, its own right, up and
	;forward; the keys held, and the pointer over the picture
	eye (doubles +double_0 +double_0 +double_0) turn (quat-unity) spin (doubles +double_0 +double_0 +double_0)
	vel (doubles +double_0 +double_0 +double_0) held (list) stick :nil
	;semi-auto's way round what is ahead, a unit in the world, or :nil,
	;and for how many frames more, (keep-clear)
	clear_way :nil clear_for 0
	;the pointer's last place over the picture, kept when it leaves it, and
	;the last second's frames
	pointed :nil seen_rate 0
	;the name of the battle, its seed, any name; who flies and who aims,
	;:auto the autopilot both, :semi you fly and it keeps you clear of the
	;station, (keep-clear), :manual you fly; whether it flies, or is held where it is, its clock stopped
	;too, and when it began, as that clock has it
	name "home fleet" mode :manual modes '(:auto :semi :manual) flying :t began (pii-time)
	;the place as it was last kept, and when
	kept "" kept_at 0
	select :nil id :t render :nil frames 0 since (pii-time) frame_last (pii-time)
	given 0 frame_took 0 due 0
	want +small size +small shown :nil zoom 0
	;a battle's name typed, till it is the one there is, (next-frame)
	name_next :nil
	;the ladders, the CPU's with no rungs of its own yet, the GPU's the
	;sub-frames', and how many there are
	sub_frames 1 ladder :nil +rate_least 28 +rate_most 50
	music :nil music_on :t
	*config* :nil +config_version 100 +config_file (cat (get :home *env*) "fleet.tre"))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Fleet" (+sym_close +sym_max +sym_min) +event_close)
	;the battle by its name, any name; the flight, held and let go; who
	;flies and aims; the music, the song last, cut off where the row ends;
	;the bars of tools each the other toolbar colour from the last
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-textfield *name* (:paper +argb_white :font :font_body :hint_text "any name..." :clear_text "" :min_width 110)) :connect +event_name)
		(ui-tool-bar *fly* (:paper :paper_toolbar2)
			(ui-buttons (+sym_run_hold) +event_fly))
		(. (ui-radio-bar *mode* (+sym_full_auto +sym_semi_auto +sym_manual)) :connect +event_mode)
		(ui-grid *music* (:grid_height 1 :paper :paper_toolbar2 :font :font_symbol)
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_prev))
		(ui-label *status* (:text "..." :font :font_body)))
	;the time, which goes on, and is dragged to another
	(. (ui-slider *day* (:value 0 :maximum 1000 :portion 1 :min_height 12)) :connect +event_day)
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first +small) :min_height (second +small))
		(ui-element *canvas* (make-canvas +small))))

(ui-tool-tips *mode* '("autopilot" "you fly, it keeps you clear" "manual"))
(ui-tool-tips *music* '("prev" "play" "next"))

(defun picture (file)
	; (picture file) -> canvas
	;a picture of the tree's data, its pixels in shared memory if the host
	;has it, so the nodes that draw a strip each all read the one copy
	(. (shader-strip-picture (canvas-load file (+ +load_flag_noswap +load_flag_nodes))) :swap +swap_write))

(defun held? (&rest keys)
	; (held? key ...) -> :nil | :t
	;is any of these keys held
	(some (# (find %0 held)) keys))

(defun stick-at (s)
	; (stick-at s) -> double
	;the pointer's place across or up the picture, -1 to 1, as a stick's:
	;none in the middle, then from 0 to 1 at the edge
	(defq a (abs s))
	(if (<= a +stick_dead) +double_0
		(* (if (< s +double_0) +double_-1 +double_1)
			(/ (- a +stick_dead) (const (- +double_1 +stick_dead))))))

(defun auto-way ()
	; (auto-way) -> doubles
	;the way the autopilot faces: the station, held still, +auto_speed,
	;watching it; the fleet will be where it goes
	(vec-norm (nums-sub +zero_way eye)))

(defun station? ()
	; (station?) -> :t | :nil
	;has the world a station, or only its ships
	(elem-get world +world_station))

(defun stalk-wide ()
	; (stalk-wide) -> metres
	;how wide the stalk is, 0 a world of none
	(if (elem-get world +world_stalk) +stalk_wide +double_0))

(defun stalk-reach ()
	; (stalk-reach) -> (bottom top)
	;how far along the stalk from the station its mesh goes, down and up,
	;metres: from +stalk_near below where the eye is along it to as far
	;up, no further than the ground or the spindle's top it runs into
	(defq at (nums-dot eye (nums-scale planet_way +double_-1)))
	(list (max (* (- +double_1 planet_far) +planet_radius) (- at +stalk_near))
		(min +spindle_half (+ at +stalk_near))))

(defun ring-near? (y)
	; (ring-near? y) -> :t | :nil
	;is a place so far up from the ring's outer face, y in its frame, out
	;past where what is thrown from it is let go of, 600 m, in as far as
	;its frame bends round the axis true, (section-frame)
	(and (station?) (< (const (n2d -700)) y (const (n2d 600)))))

(defun ring-left (p r turn_now)
	; (ring-left p r turn_now) -> :nil | (depth out)
	;how far in r of what still stands of the ring's sections that have
	;been hit a place in the station's frame is, of what it is most in,
	;and the way out, in that frame, the ring turned so far, (. ring
	;:stands): of its parts, boxes, no further out than its hull was, (.
	;hulls :shell), and of the pieces loose in it as they are
	(when (nempty? ring_hit)
		(defq at (section-frame p +hulls_frame turn_now) most +double_0 way :nil shell (. hulls :shell p r turn_now))
		(when (ring-near? (second at))
			(each (lambda ((depth to loose))
					(cond
						(loose (if (> depth most) (setq most depth way to)))
						(shell (if (> (defq d (min depth (first shell))) most) (setq most d way (if (= d depth) to :shell))))))
				(. ring :stands at r ring_hit))
			(cond
				((not way) :nil)
				((eql way :shell) (list most (second shell)))
				((list most (nums-scale (section-way way at +hulls_frame turn_now) +double_-1)))))))

(defun turrets-each (at reach fnc_turret)
	; (turrets-each at reach fnc)
	;each battery not shot off within reach of a place in the world, by its
	;host, (fnc n row b place), of what it stands on, run in the scope of
	;what called this
	(defq caller (penv))
	(each (lambda (host far guns off)
			(when (< (vec-dist at (first host)) (+ far reach))
				(defq host_n (!) in_host (frame-in at host))
				(each (lambda (b)
						(defq row (!))
						(and b (< (vec-dist in_host (elem-get b +battery_at)) (+ reach +turret_reach)) (not (find row off))
							(callback fnc_turret caller host_n row b host)))
					guns)))
		host_places hosts_reach armed_guns turrets_off))

(defun wrecks-left (at r)
	; (wrecks-left at r) -> :nil | (depth out)
	;how far in r of what is left of the ships' hulls hit, or of a turret,
	;a ball round its middle, a place in the world is, and the way out, in
	;the world, (. hull :stands)
	(defq left_most :nil)
	(each (lambda (n)
			(defq frame (elem-get wreck_frames n) got (. (elem-get wrecks n) :stands (frame-in at frame) r))
			(and got (or (not left_most) (> (first got) (first left_most)))
				(setq left_most (list (first got) (quat-vec3-rot (second frame) (second got))))))
		wrecks_hit)
	(turrets-each at r (lambda (n row b host)
		(enum-bind +gun_type (elem-get +gun_types (elem-get b +battery_type)) scale)
		(defq mid (frame-out (elem-get b +battery_base) host) off (nums-sub at mid) far (vec-length off) depth (- (+ r (* +tub_radius scale)) far))
		(and (> depth +double_0) (> far +double_0) (or (not left_most) (> depth (first left_most)))
			(setq left_most (list depth (nums-scale off (/ +double_1 far)))))))
	left_most)

(defun station-near (at r &optional ahead)
	; (station-near at r [ahead]) -> :nil | (depth out)
	;how far in r of the station, the stalk or a ship docked a place is, of
	;what it is most in, as they stand now or so many seconds ahead, the
	;ring turned on, and the way out of it, in the world, (. hulls :near):
	;what is left of the ring's sections that have been hit as well,
	;(ring-left), so where one is shot away there is a way through
	(defq turn_now (* (if ahead (+ seconds_now ahead) seconds_now) +ring_turn) p (quat-vec3-rot station_back at)
		whole (. hulls :near p r turn_now) left (ring-left p r turn_now)
		most (if (and whole left) (if (> (first left) (first whole)) left whole) (ifn whole left)) ship (wrecks-left at r))
	(if (and ship (or (not most) (> (first ship) (first most))))
		ship
		(if most (list (first most) (quat-vec3-rot station_turn (second most))))))

;the shields
(defun vessel-kind (n)
	; (vessel-kind n) -> kind
	;what vessel n is, +ship, a part come away what it came off, isles
	(defq fixed (length vessels))
	(elem-get vessels (if (< n fixed) n (get :ship (elem-get isles (- n fixed))))))

(defun boxes-of (kind)
	; (boxes-of kind) -> (box ...)
	;the boxes of a design's sections, (section-box)
	(ifn (elem-get kind_boxes kind)
		(elem-get (elem-set kind_boxes kind (map (const section-box) ((elem-get (elem-get *designs* kind) +design_sections) kind))) kind)))

(defun slabs-of (kind)
	; (slabs-of kind) -> ((box ...) ...)
	;a design's sections as boxes to be knocked, (section-parts)
	(ifn (elem-get kind_slabs kind)
		(elem-get (elem-set kind_slabs kind (map (const section-parts) ((elem-get (elem-get *designs* kind) +design_sections) kind))) kind)))

(defun section-near (n p)
	; (section-near n p) -> (k off)
	;the section of vessel n nearest a place in its frame, with any of it
	;left, by its box, and how far off
	(defq hull (if (find n wrecks_hit) (elem-get wrecks n)) at 0 off :nil)
	(each (lambda ((lo hi))
			(defq far (box-far p lo hi))
			(and (or (not off) (< far off)) (or (not hull) (. hull :left? (!))) (setq at (!) off far)))
		(boxes-of (vessel-kind n)))
	(list at (ifn off +double_10)))

(defun zone-of (n &optional k)
	; (zone-of n [k]) -> :nil | zone
	;whose shield section k of vessel n is in, or of a part come away from
	;a ship, as it was there: a ship's own, by its number, or of one split,
	;*ship_splits*, that of the section, ship_zones; then the ring's
	;sections, each with its spoke; then the core's, the docks and the
	;berth; then each solar wing's own; none for a fighter's pieces
	(if (>= n (length vessels)) (setq n (get :ship (elem-get isles (- n (length vessels))))))
	(defq ships (length fleet_ships) spoke (find +ship_spoke vessels) wing (find +ship_solar vessels))
	(cond
		((< n ships) (if (defq zones (elem-get ship_zones n)) (elem-get zones (ifn k 0)) n))
		((= n craft_n) :nil)
		((< (dec spoke) n (+ spoke +ring_sections)) (+ ships (- n spoke)))
		((>= n wing) (+ ships +ring_sections 1 (- n wing)))
		((+ ships +ring_sections))))

(defun vessel-shielded? (n &optional k)
	; (vessel-shielded? n [k]) -> :t | :nil
	;has section k of vessel n its shield up
	(and (defq z (zone-of n k)) (. shields :up? z)))

(defun vessel-shelter (n)
	; (vessel-shelter n)
	;what is hit of a ship that is split broken by no blast where a shield
	;is up yet, (. wreck :shelter)
	(defq home (if (< n (length vessels)) n (get :ship (elem-get isles (- n (length vessels))))))
	(and (< home (length fleet_ships)) (elem-get ship_zones home)
		(. (elem-get wrecks n) :shelter (filter (# (vessel-shielded? n %0)) (map (const !) (elem-get ship_zones home))))))

(defun ring-shielded? (k)
	; (ring-shielded? k) -> :t | :nil
	(. shields :up? (+ (length fleet_ships) k)))

(defun pull-shielded? (pull)
	; (pull-shielded? pull) -> :t | :nil
	;is what pulls the bomb in a shield
	(enum-bind +pull pull ship sect)
	(if (= ship -1) (ring-shielded? sect) (vessel-shielded? ship sect)))

(defun shield-place (z)
	; (shield-place z) -> (at turn size)
	;where a zone's generator is now in the world, its foot, its turn and
	;how big its dome is
	(enum-bind +site (elem-get shield_sites z) vessel at turn dome)
	(defq frame (elem-get wreck_frames vessel))
	(list (frame-out at frame) (quat-mul (second frame) turn) dome))

(defun shields-each (fnc_shield)
	; (shields-each fnc)
	;each generator that is up, (fnc zone middle radius), of its dome in
	;the world as this frame has it, shield_domes, run in the scope of what
	;called this
	(defq caller (penv))
	(each (lambda ((z mid r))
			(if (. shields :up? z) (callback fnc_shield caller z mid r)))
		shield_domes))

(defun shields-aim (from way far)
	; (shields-aim from way far) -> :nil | along
	;how far along a way a generator is first met, no further than far
	(defq along :nil)
	(each (lambda ((z mid r))
			(and (defq hit (ball-along from way mid r far)) (. shields :up? z) (setq along hit far hit)))
		shield_domes)
	along)

(defun ring-hit (from to)
	; (ring-hit from to) -> :nil | (along at)
	;where a shot flown from from to to this frame first meets what is left
	;of a section of the ring hit before, (. ring :meets), its flight in the
	;ring's frame, (section-frame), as straight there as it is near enough
	;over a frame: how far along, 0 to 1, and the place, off the face it
	;met by +flash_off; :nil if it meets none, or is not in the ring's
	;reach, (ring-near?), what is thrown out of it as far as it goes, what
	;stands from where it comes into its hull as it was, (. hulls
	;:shell-meet)
	(when (nempty? ring_hit)
		(defq frame station_frame turn (* seconds_now +ring_turn)
			a (section-frame from frame turn) b (section-frame to frame turn (first a))
			way (nums-sub b a) far (vec-length way))
		(when (and (> far +double_0) (ring-near? (second a)))
			(setq way (nums-scale way (/ +double_1 far)))
			(defq in (. hulls :shell-meet (quat-vec3-rot station_back from) (quat-vec3-rot station_back (nums-sub to from)) turn)
				along (. ring :meets a way far (if in (* in far))))
			(if along (list (/ along far) (section-world (nums-add a (nums-scale way (- along +flash_off))) frame turn))))))

(defun ring-key (k)
	; (ring-key k) -> key
	;what section k of the ring is among the walls of the spokes' wrecks
	(sym (str ":ring_" k)))

(defun ring-open (k)
	; (ring-open k)
	;section k of the ring as its wreck has it from now on, its hull met no
	;more
	(unless (find k ring_hit)
		(push ring_hit k)
		(. hulls :hit k)
		(each (# (. (elem-get wrecks %0) :unwall (ring-key k))) wrecks_hit)))

(defun ring-section-at (p)
	; (ring-section-at p) -> :nil | k
	;the section of the ring a place in its frame is at
	(bind '(x y z) p)
	(and (station?) (< +double_-4 y (const (+ +section_high +double_4))) (< (abs z) (const (+ +ring_half_wide +double_4)))
		(% (n2i (floor (/ x +section_long))) +ring_sections)))

(defun shield-at (at)
	; (shield-at at) -> :nil | vessel
	;the vessel, or the part come away from one, whose shield a place in the
	;world is on: what it touches, within +shield_touch, and never what is
	;only near, or a shot at what is open by it would be taken by it too
	(defq turn_now (* seconds_now +ring_turn))
	(cond
		((and (defq k (ring-section-at (section-frame at station_frame turn_now))) (ring-shielded? k))
			(+ (find +ship_spoke vessels) k))
		;a section with its shield up is never opened, so its skin is there
		((defq skin (. hulls :skin_at (quat-vec3-rot station_back at) +shield_touch turn_now))
			(bind '(n k &ignore) skin)
			(if (= n -1) (and (ring-shielded? k) (+ (find +ship_spoke vessels) k)) (and (vessel-shielded? n k) n)))
		((some (lambda (isle)
				(defq n (get :n isle))
				(when (find n wrecks_hit)
					(bind '(k off) (section-near n (frame-in at (elem-get wreck_frames n))))
					(and (< off +shield_touch) (vessel-shielded? n k) n)))
			isles))))

(defun ring-blast (at reach)
	; (ring-blast at reach)
	;a shot gone off at a place: what of the ring's wreck is there blasted,
	;reaching so far, (. ring :blast), a piece thrown out of it as well as
	;a section, if it is in the ring's reach, (ring-near?); a section of
	;the ring it is at hit from then on
	(defq turn (* seconds_now +ring_turn) p (section-frame at station_frame turn))
	(when (ring-near? (second p))
		(defq k (ring-section-at p))
		(cond
			;its shield takes it
			((and k (ring-shielded? k)) (setq shield_met (+ (find +ship_spoke vessels) k)))
			(:t (. ring :blast p reach)
				(if k (ring-open k))))))

(defun solar-places (frame)
	; (solar-places frame) -> ((at turn) (at turn))
	;the solar wings, (vessel-places), the sun where it is now
	(defq sun (if (eql frame +hulls_frame) (quat-vec3-rot station_back sun_way) sun_way))
	(list (solar-place frame 0 sun) (solar-place frame 1 sun)))

(defun heard-at (to half)
	; (heard-at to half) -> (heard pan)
	;how loud a sound at a place is heard, the further off the quieter,
	;half as loud so far off, and from which side of the eye
	(bind '(heard side) (sfx-heard (nums-sub to eye) (first (quat-axes turn)) half))
	(list heard (* side +hit_pan)))

(defun fleet-now (frame)
	; (fleet-now frame) -> ((at turn) ...)
	;where each ship of the fleet is now and how it is turned, (fleet-places),
	;and as far out from its berth as it has gone, its mooring; one that has been
	;knocked wherever that has left it
	(map (lambda (place moor)
			(cond
				((and (defq off (if (< (!) (length knocked)) (elem-get knocked (!)))) (setq off (frame-on (. off :frame) +vessel_place)))
					(if (eql frame +hulls_frame) (frame-on world_in_station off) off))
				(moor (. moor :place place))
				(place)))
		(fleet-places frame fleet) moorings))

(defun lift-of (n)
	; (lift-of n) -> :nil | lift
	;the mooring of vessel n if it is a car of the elevator, (Lift), the
	;last of the ships
	(defq ships (length fleet_ships))
	(and (<= (- ships (fleet-lifts fleet)) n) (< n ships) (< n (length moorings)) (elem-get moorings n)))

(defun ship-leaving? (n)
	; (ship-leaving? n) -> :t | :nil
	;is vessel n a ship on its way out from its berth
	(and (< n (length moorings)) (defq moor (elem-get moorings n)) (. moor :leaving?)))

(defun vessel-places (frame turn)
	; (vessel-places frame turn) -> ((at turn) ...)
	;where each of vessels is and how it is turned, its frame's start and
	;turn, in the station's frame (x y z) and its ring turned so far: each
	;ship's, (fleet-now), each module's of the docks, (dock-place),
	;and the berth's, (berth-place), and each
	;spoke's, turned with the ring, (spoke-place), and each solar wing's,
	;turned to the sun, (solar-place), the fighters' pieces between them, and
	;last, with no stalk, its core's, (core-place), (wedge-place)
	(cat (fleet-now frame)
		(if (station?) (cat (map! (# (dock-place frame (!))) '() 0 +docks) (list (berth-place frame))
			(map! (# (spoke-place frame (+ turn (spoke-angle (!))))) '() 0 +ring_sections)) '())
		(list craft_place) (if (station?) (solar-places frame) '())
		(if (and (station?) (not (elem-get world +world_stalk)))
			(cat (list (core-place frame) (core-place frame)) (map! (# (wedge-place frame (!))) '() 0 +wedges)) '())))

(defun vessel-frames (places)
	; (vessel-frames places) -> ((at turn) ...)
	;the frame of each of vessels' sections, and so of its wreck, of its place
	(map (const vessel-frame) places))

(defun vessel-design (n)
	; (vessel-design n) -> design
	(elem-get *designs* (vessel-kind n)))

(defun vessel-turns? (n)
	; (vessel-turns? n) -> :t | :nil
	;does vessel n turn with the ring
	(elem-get (vessel-design n) +design_turns))

(defun ship-knocked (n)
	; (ship-knocked n) -> :nil | adrift
	;how vessel n goes, a ship that has been knocked and is not steady yet
	(and (< n (length knocked)) (defq off (elem-get knocked n)) (get :under_way off) off))

(defun ship-under-way? (n)
	; (ship-under-way? n) -> :t | :nil
	;is vessel n a ship that moves
	(or (ship-leaving? n) (if (ship-knocked n) :t)))

(defun vessel-moves? (n)
	; (vessel-moves? n) -> :t | :nil
	;does vessel n move, as the solar wings do
	(elem-get (vessel-design n) +design_moves))

(defun skin-key (n k)
	; (skin-key n k) -> key
	;what section k of vessel n is among the walls of the other wrecks
	(sym (str ":skin_" n "_" k)))

(defun vessels-solids ()
	; (vessels-solids) -> ((sections place turns part) ...)
	;every vessel, in the station's frame, as (Station-hulls) takes them,
	;those of a design of the one list
	(defq made (map (# (vessel-skins ((elem-get %0 +design_sections) 0))) *designs*))
	(map (# (list (elem-get made %1) %0 (vessel-turns? (!)) (>= (!) (length fleet_ships)))) (vessel-places +hulls_frame +double_0) vessels))

(defun ids-new ()
	; (ids-new) -> id
	;what the meshes of a wreck, or of a design whole, are numbered from,
	;+wreck_meshes of them: never what any before had, of this battle or
	;the last, as the render keeps a mesh by its number for good
	(setq ids_last (+ ids_last +wreck_meshes)))

(defun wreck-new (kind tree)
	; (wreck-new kind tree) -> wreck
	;a wreck of a design, of its tree
	(defq design (elem-get *designs* kind))
	(. (. (Hull-wreck render +hull_files (ids-new) +mesh_hull) :shots +bolt_reach) :build tree
		(elem-get design +design_pull) (elem-get design +design_held)))

(defun feet-find (kind tree)
	; (feet-find kind tree) -> (turret_feet mouth_feet)
	;the parts of a design its turrets stand on and those its engines'
	;plasma is of, (hull-feet)
	(list (hull-feet tree (battery-ats (elem-get (elem-get *hosts* kind) +host_guns)))
		(hull-feet tree (map (# (frame-in (first %0) *vessel_own*)) ((elem-get (elem-get *designs* kind) +design_mouths))))))

(defun mould-look (tree)
	; (mould-look tree) -> ((mesh insts) ...)
	;how a vessel of a design is drawn while none of it has been hit: its
	;sections' looks, (block-look), as one, a mesh of instances for each
	;shape, kept by the render
	(defq look (list) id (ids-new))
	(each (# (each (lambda ((key insts))
				(unless (defq of (some (# (if (eql (first %0) key) %0)) look)) (push look (setq of (list key (list)))))
				(push (second of) insts))
			(last %0)))
		(third (rest (second tree))))
	(map (lambda ((key insts))
			(. render :mesh (+ id (!)) (apply (const cat) insts) (first +hull_files))
			(list (+ +mesh_hull (find key +hull_keys)) (+ id (!))))
		look))

(defun kept-made (what said files kept_new)
	; (kept-made what said files new) -> list
	;a thing of lists and arrays that (new) makes, by what it is, made the
	;once and kept under cache/fleet/ till any of the files that make it, or
	;what they import, changes: read back in a twentieth of the time it is
	;made in, as an I-frame is. Said, (hold-say), if it is to be made
	(defq data (string-stream (cache-made "fleet" what (apply (const cat) (map (const cache-imports) files))
		(lambda ()
			(hold-say said)
			(defq out (string-stream (cat "")))
			(iframe-write out (kept_new) (iframe-sent))
			(str out))
		+cache_most)))
	(iframe-read data (iframe-outlines data (list))))

(defun mould-tree (kind)
	; (mould-tree kind) -> (tree feet mouth_feet)
	;the tree of a design, (vessel-tree), of the seed its number, and what
	;stands on what of it, (feet-find), kept, (kept-made)
	(kept-made (cat "tree " (first (elem-get *hosts* kind)) " " (str kind)) (cat "the " (first (elem-get *hosts* kind))) '("apps/demos/fleet/ships.inc" "apps/demos/fleet/hull_wreck.inc")
		(lambda ()
			(defq tree (vessel-tree ((elem-get (elem-get *designs* kind) +design_sections) kind)))
			(cat (list tree) (feet-find kind tree)))))

(defun moulds-new ()
	; (moulds-new)
	;of each design of vessel its tree, all of that design are copies of,
	;and how one is drawn till it is hit, (mould-look), (tree look), moulds;
	;and the parts of it its turrets stand on and its engines' plasma is of,
	;hull_feet and mouth_feet, but for those made already
	(if (empty? moulds) (setq moulds (map (lambda (&ignore) :nil) *designs*)))
	(each (lambda (kind)
			(unless (elem-get moulds kind)
				(defq design (elem-get *designs* kind) feet :nil)
				(unless (defq mould (some (# (and %0 (eql (elem-get design +design_sections) (elem-get %1 +design_sections)) %0)) moulds *designs*))
					(bind '(tree &rest feet) (mould-tree kind))
					(task-slice)
					(setq mould (list tree (mould-look tree))))
				(elem-set moulds kind mould)
				(bind '(turrets mouths) (ifn feet (feet-find kind (first mould))))
				(elem-set hull_feet kind turrets)
				(elem-set mouth_feet kind mouths)))
		vessels))

(defun hulls-new (part_meshes solids)
	; (hulls-new part_meshes solids) -> hulls
	;the station and its ships as what may be met, (Station-hulls), of the
	;parts' meshes and the ring's sections' solids, the bakes of its hulls
	;kept, (kept-made), in the order they are asked for
	(defq places (vessels-solids) long (+ +spindle_half +stalk_near) bake_at 0
		hulls_make (lambda (bake) (Station-hulls part_meshes solids places (stalk-wide) long bake))
		bakes (kept-made (cat "hulls " (str fleet) (str vessels) (str (stalk-wide)) (str long)) "the hulls" '("apps/demos/fleet/hulls.inc" "apps/demos/fleet/section.inc")
			(lambda ()
				(defq all_bakes (list))
				(hulls_make (lambda (solids deep) (hold-say (cat "the hulls, " (str (inc (length all_bakes))))) (push all_bakes (defq baked (hull-bake solids deep))) baked))
				all_bakes)))
	(hulls_make (lambda (&ignore) (elem-get bakes (dec (setq bake_at (inc bake_at)))))))

(defun wreck-walls (n)
	; (wreck-walls n)
	;the wreck of vessel n, one that turns with the ring, given what is
	;round it that does, for what comes loose of it to be knocked off, the
	;ring's sections at a spoke's foot too
	(defq wreck (elem-get wrecks n) frame (elem-get (vessel-frames (vessel-places +hulls_frame +double_0)) n))
	(. wreck :walls :station (. hulls :walls frame :t))
	(times (length vessels)
		(defq m (!))
		(and (/= m n) (vessel-turns? m)
			(times (length (elem-get (get :skins hulls) m)) (. wreck :walls (skin-key m (!)) (. hulls :ship_walls m (!) frame)))))
	(each (# (defq k (% (+ (- n (find +ship_spoke vessels)) +ring_sections %0) +ring_sections))
		(. wreck :walls (ring-key k) (. hulls :ring_walls k frame))) '(-1 0 1)))

(defun vessel-hold (n (at turn))
	; (vessel-hold n frame) -> (at spin thing moves lent)
	;vessel n in the world of what is loose, in its frame the first it is
	;asked for: where its walls are, held by all of them, so is how it is
	;turned, a thing there that what meets them knocks, do they move, and
	;is it one that is knocked, (holds-lend)
	(unless (defq hold (. holds :find n))
		(. holds :insert n (setq hold (list (cat at) (cat +zero_way turn)
			(. loose :vessel at) :nil :nil))))
	hold)

(defun ship-wall (n)
	; (ship-wall n)
	;the sections of vessel n never hit walls to all that is loose, that go
	;with it, (holds-lend)
	(times (length (elem-get (get :skins hulls) n))
		(when (nempty? (defq walls (. hulls :ship_walls n (!) world_in_station)))
			(. loose :walls (skin-key n (!)) walls (vessel-hold n (second (first walls)))))))

(defun vessel-adrift? (n)
	; (vessel-adrift? n) -> :t | :nil
	;does vessel n move: a part come away, a ship on its way out, or one
	;that does as it is made, (vessel-moves?)
	(or (>= n (length vessels)) (vessel-moves? n) (ship-under-way? n)))

(defun wreck-hit (n)
	; (wreck-hit n) -> wreck
	;the wreck of vessel n, live from the first it is hit: made
	;then of its design's mould; one that turns with the ring given what is
	;round it, (wreck-walls), any other one of the world, (. hull :joins),
	;its sections hit already walls there as they are
	(unless (find n wrecks_hit)
		(elem-set wrecks n (defq wreck (wreck-new (elem-get vessels n) (vessel-copy (first (elem-get moulds (elem-get vessels n)))))))
		(push wrecks_hit n)
		(cond
			((= n craft_n))
			((vessel-turns? n) (wreck-walls n))
			(:t (defq frame (elem-get wreck_frames n))
				(. wreck :joins loose n frame :nil (vessel-adrift? n) (third (vessel-hold n frame)))
				(each (# (. wreck :stand_open %0)) (elem-get sections_open n))))
		(vessel-shelter n))
	(elem-get wrecks n))

(defun loose-new ()
	; (loose-new)
	;the one wreck of all that is loose, whatever it came from, but what
	;turns with the ring, craft_n's, in the world's frame, nothing yet; its
	;walls the station and every vessel that stands still, and each hull
	;hit from then on as it is, (. hull :joins)
	(each (# (elem-set %0 +site_vessel (elem-get %0 +site_home))) shield_sites)
	(setq loose (wreck-hit craft_n) world_in_station (frame-back (list +zero_way station_turn)))
	(. loose :takes)
	(. loose :walls :station (. hulls :walls world_in_station :nil))
	(times (length vessels)
		(unless (or (vessel-turns? (!)) (vessel-moves? (!))) (ship-wall (!)))))

(defun wrecks-new ()
	; (wrecks-new)
	;every vessel whole again, not to be made till it is hit, and every
	;turret on its host, the last ones' meshes let go of
	(each (# (if %0 (. %0 :unmesh))) wrecks)
	(setq wrecks_hit (list) isles (list) isle_next (Fmap 11) stood_were (Fmap 11) spokes_broken (list) feet_gone (list) sections_open (map (lambda (&ignore) (list)) vessels) turrets_off (map (lambda (&ignore) (list)) vessels)
		wrecks (map (lambda (&ignore) :nil) vessels) ripples (list) shields (Shields (length shield_sites)) shield_fell 0 shield_overs (map (lambda (&ignore) 0) shield_sites) shield_domes (list) shield_parts (map (lambda (&ignore) 0) shield_sites)
		loose :nil holds (Fmap 31) hosts_reach (map (lambda (host)
			(+ +turret_reach (reduce (const max) (map (# (vec-length (first (battery-mount %0)))) (elem-get (elem-get *hosts* host) +host_guns)) +double_0))) vessels))
	(loose-new))

(defun vessel-going (n)
	; (vessel-going n) -> (vel round mid)
	;how fast vessel n goes, in the world, and turns, a way as long as how
	;fast, about where
	(defq still (const (doubles +double_0 +double_0 +double_0)))
	(cond
		((>= n (length vessels))
			(defq isle (elem-get isles (- n (length vessels))))
			(list (get :vel isle) (nums-scale (get :axis isle) (get :rate isle)) (get :at isle)))
		((defq off (ship-knocked n)) (cat (. off :going) (list (get :at off))))
		((ship-leaving? n)
			(list (nums-scale (quat-vec3-rot (second (elem-get fleet_at n)) +moor_aft) (get :speed (elem-get moorings n))) still still))
		(:t (list still still still))))

(defun loose-take ()
	; (loose-take)
	;what has come loose of every hull but those that turn with the ring
	;given to the one that has it all, (. wreck :take_loose), as fast as
	;that hull goes, drawn with the ship it came from
	(each (lambda (n)
			(defq wreck (elem-get wrecks n))
			(when (and (/= n craft_n) (get :beside wreck) (nempty? (get :moving wreck)))
				(bind '(vel round mid) (vessel-going n))
				(. loose :take_loose wreck n (if (< n (length vessels)) n (get :ship (elem-get isles (- n (length vessels)))))
					(elem-get wreck_frames n) vel round mid)))
		wrecks_hit))

(defun turning-take ()
	; (turning-take)
	;what has come loose of the ring and its spokes and is clear of them,
	;(section-clear?) (spoke-clear?), given to the wreck of all that is
	;loose, going as the turn threw it: there it goes straight, bent round
	;the ring no more, and meets the ships. A quarter of it looked at a
	;frame
	(defq turn_now (* seconds_now +ring_turn) quarter (logand (setq take_frame (inc take_frame)) 3)
		recs (get :recs ring) mover (. (get :world ring) :mover))
	(each (lambda (thing)
			(when (= (logand thing 3) quarter)
				(defq p (. mover :place thing))
				(when (section-clear? p (. mover :turned thing) (elem-get (elem-get recs thing) +rec_dims))
					(bind '(at turn vel round) (section-going p (defq v (. mover :velocity thing)) station_frame turn_now))
					(. loose :take_loose ring +taken_ring +taken_ring (list (nums-sub at (quat-vec3-rot turn p)) turn)
						(nums-sub vel (quat-vec3-rot turn v)) round at (list thing)))))
		(cat (get :moving ring)))
	(each (lambda (n)
			(when (and (vessel-turns? n) (nempty? (get :moving (defq wreck (elem-get wrecks n)))))
				(defq recs (get :recs wreck) mover (. (get :world wreck) :mover))
				(if (nempty? (defq clear (filter (# (and (= (logand %0 3) quarter) (spoke-clear? (. mover :place %0) (elem-get (elem-get recs %0) +rec_dims)))) (get :moving wreck))))
					(. loose :take_loose wreck n n (elem-get wreck_frames n) +zero_way (nums-scale (third station_frame) +ring_turn) +zero_way clear))))
		wrecks_hit))

(defun dock-ship (n)
	; (dock-ship n) -> :nil | ship
	;the ship whose berth vessel n is, one of the docks, if it had one, in
	;the order of (corvette-berths): the first at the berth on the core's
	;top, each of the rest at a clamp, every other module, (dock-place)
	(when (station?)
		(defq k (- n (length fleet_ships)) ship (cond ((= k +docks) 0) ((and (< -1 k +docks) (= (% k 2) 1)) (/ (inc k) 2))))
		(and ship (< ship (first fleet)) ship)))

(defun tree-parts (tree)
	; (tree-parts tree) -> num
	;how many parts a vessel's tree is of, those shown of each mass,
	;(wreck-tree)
	(bind '(& (& & & flat &ignore) &ignore) tree)
	(reduce (lambda (n (& & & & & & & & & & shown &ignore)) (reduce (const +) shown n)) flat 0))

(defun vessel-left (n sections)
	; (vessel-left n (section ...)) -> (:nil | section ...)
	;what there is for each section of a vessel, (boxes-of) or (slabs-of) its
	;kind, :nil one with nothing of it standing
	(defq hull (if (find n wrecks_hit) (elem-get wrecks n)))
	(map (# (if (or (not hull) (. hull :left? (!))) %0)) sections))

(defun vessel-slabs (n)
	; (vessel-slabs n) -> (:nil | (box ...) ...)
	;a vessel's sections as boxes to be knocked, (slabs-of) its kind, or of
	;one opened what stands of it yet
	(defq hull (if (find n wrecks_hit) (elem-get wrecks n)))
	(map (# (cond ((not hull) %0) ((not (. hull :left? (!))) :nil) ((nempty? (defq left (. hull :left_boxes (!)))) (boxes-slabs left)) (%0)))
		(slabs-of (vessel-kind n))))

(defun ship-mass (n)
	; (ship-mass n) -> :nil | mass
	;how heavy vessel n is, by how many parts it is of; :nil one that
	;nothing moves, the station's, and a ship at its berth or on its way
	;out from it
	(and (< n (length fleet_ships)) (or (not (defq moor (elem-get moorings n))) (eql (get :state moor) :away))
		(n2d (tree-parts (first (elem-get moulds (elem-get vessels n)))))))

(defun lift-loosed (n)
	; (lift-loosed n)
	;a car just knocked off the stalk: it goes on as it went and off from
	;that, turning, (. lift :thrown), nothing to steady it, one of the big
	;things that meet from now, let out of the station, whose stalk it is by
	(defq place (elem-get fleet_at n) frame (vessel-frame place)
		off (Adrift n n frame (elem-get (vessel-design n) +design_box) 1))
	(bind '(vel spin) (. (lift-of n) :thrown place))
	(def off :under_way :t)
	(elem-set knocked n (. off :knocked vel spin))
	(when shoves
		(.-> shoves (:gone n) (:add n frame (vessel-slabs n) (ship-mass n) (list +shove_station)) (:place n frame vel spin))))

(defun ship-attacked (n)
	; (ship-attacked n)
	;vessel n hit by you: a ship at its berth casts off, heard, and so
	;does one whose berth it is, (dock-ship), but not while its shield is
	;up, so it is there yet for you to break
	(each (lambda (n)
			(when (and n (< n (length moorings)) (not (vessel-shielded? n)) (defq moor (elem-get moorings n)) (. moor :cast_off))
				(bind '(heard pan) (heard-at (first (elem-get fleet_at n)) +cast_heard))
				(sfx-play thud_sound :volume heard :pitch +cast_pitch :pan pan)
				(if (lift-of n) (lift-loosed n))))
		(list n (dock-ship n))))

(defun ships-berth ()
	; (ships-berth)
	;every ship at its berth, or where it stands off from the start
	(defq ships (length fleet_ships) lift_first (- ships (fleet-lifts fleet)))
	(setq moorings (map! (# (cond ((< (!) (first fleet)) (Mooring)) ((>= (!) lift_first) (Lift (- (!) lift_first))))) '() 0 ships)
		knocked (map (lambda (&ignore) :nil) moorings) shoves :nil fleet_at (fleet-now station_frame))
	(if hulls (each (# (. hulls :moved (!) %0)) (fleet-now +hulls_frame))))

(defun turret-loose (n row b &optional blast)
	; (turret-loose n row b [blast])
	;a battery of host n shot at, or with nothing under it: it aims and
	;fires no more, and has come off its host whole, turned and lifted as
	;it is, up from what it stood on, going as that goes, and away from a
	;blast, a place in the world, (. hull :turret_loose); one of a host
	;that turns with the ring that host's own
	(push (elem-get turrets_off n) row)
	(defq own (vessel-turns? n) frame (elem-get wreck_frames n) host (elem-get host_places n)
		places (battery-places b (if own (frame-on (frame-back frame) host) host)))
	(bind '((at turn) &ignore) places)
	(defq out (nums-scale (quat-vec3-rot turn +battery_y) +loose_out))
	(if blast (setq out (nums-add out (nums-scale (vec-norm (nums-sub at (if own (frame-in blast frame) blast))) +loose_away))))
	(unless own (setq out (nums-add out (first (vessel-going n)))))
	(. (if own (wreck-hit n) loose) :turret_loose (+ (* n +turret_rows) row) (elem-get b +battery_type) places
		out (nums-scale (rnd-way) +loose_spin) (if own :nil n)))

(defun turrets-loose (n &optional blast)
	; (turrets-loose n [blast])
	;the turrets of vessel n whose bays of hull have gone come off it,
	;(turret-loose)
	(defq hull (elem-get wrecks n))
	(each (lambda ((d p) b)
			(defq row (!))
			(unless (or (not b) (find row (elem-get turrets_off n)) (. hull :there? d p))
				(turret-loose n row b blast)))
		(elem-get hull_feet (elem-get vessels n)) (elem-get armed_guns n)))

(defun section-open (n k)
	; (section-open n k)
	;section k of vessel n as its wreck has it from now on, its skin met no
	;more
	(defq open (elem-get sections_open n))
	(unless (find k open)
		(push open k)
		(. hulls :hit_ship n k)
		(each (# (. (elem-get wrecks %0) :unwall (skin-key n k))) wrecks_hit)
		;what is there of it is met instead
		(and (find n wrecks_hit) (get :beside (elem-get wrecks n)) (. (elem-get wrecks n) :stand_open k))))

(defun wrecks-blast (at reach &optional bites)
	; (wrecks-blast at reach [bites])
	;a shot gone off at a place: a turret it hits, (turret-far), knocked off
	;its host, (turret-loose), and what is there of a vessel or of what is
	;loose blasted, that turret into its parts, reaching so far; a vessel's
	;section hit from then on, its skin met no more. What was hit before is
	;asked wherever the shot is, as its pieces drift off. A ship at its
	;berth casts off, (ship-attacked). One that lands on a shield,
	;(shield-at), hurts no hull, and that is shield_met; one that lands on
	;what is open has all there is open in its reach, up to the join; so
	;has the bomb, bites, whatever it is by
	(defq met (if bites :nil (shield-at at)))
	(turrets-each at reach (lambda (n row b host)
		(when (< (defq far (turret-far (elem-get b +battery_type) (battery-places b host) at)) (* reach +turret_share))
			(cond
				((not (vessel-shielded? n (first (elem-get (elem-get hull_feet (elem-get vessels n)) row))))
					(ship-attacked n)
					(turret-loose n row b at))
				((and (not bites) (< far +shield_touch)) (setq met n))))))
	;what is loose before what comes loose now, or that is thrown twice
	(. loose :blast at reach)
	(cond
		(met (setq shield_met met))
		(:t (each (lambda (frame open skins)
				(defq n (!) p (frame-in at frame))
				(and (nempty? skins)
					(some (# (and (< (box-far p (first %0) (second %0)) reach) (not (vessel-shielded? n (!))))) (boxes-of (elem-get vessels n)))
					(progn (ship-attacked n)
						(each (lambda (k)
								(unless (vessel-shielded? n k) (section-open n k)))
							(. (wreck-hit n) :reached p reach))))
				(when (and (/= n craft_n) (find n wrecks_hit))
					(. (elem-get wrecks n) :blast p reach)
					(if (nempty? open) (turrets-loose n at))))
			wreck_frames sections_open (get :skins hulls))
		;and the parts come away
		(each (lambda (isle)
				(defq n (get :n isle))
				(if (find n wrecks_hit) (. (elem-get wrecks n) :blast (frame-in at (elem-get wreck_frames n)) reach)))
			isles)))
	(loose-take)
	;where it was, for what it cuts off
	(setq isle_blast at))

(defun wrecks-hit (from way far &optional show)
	; (wrecks-hit from way far [show]) -> :nil | along
	;how far along a way a turret is first met, (turret-aim), or what is
	;left of what was hit before, by its leaves, (. hull :aim), no further
	;than far; for show, no turret, and only what it is near
	(defq along :nil)
	(each (lambda (n)
			(defq frame (elem-get wreck_frames n) p (frame-in from frame))
			;what is loose of it is wherever it has gone, a fighter's anywhere
			(when (or (and (not show) (nempty? (get :moving (elem-get wrecks n)))) (design-near? (vessel-design n) p (+ far +wrecks_far)))
				(when (defq hit (. (elem-get wrecks n) :aim p (quat-vec3-rot (quat-conj (second frame)) way) far))
					(setq along (first hit) far along))))
		wrecks_hit)
	(and (not show) (defq hit (shields-aim from way far)) (setq along hit far hit))
	(unless show (turrets-each from far (lambda (n row b host)
		(if (defq hit (turret-aim (elem-get b +battery_type) (battery-places b host) from way far)) (setq along hit far hit)))))
	along)

(defun dust-puff (mid vel size n seconds)
	; (dust-puff mid vel size n seconds) -> (piece ...)
	;a piece so big gone to dust: a puff of n specks where it was, going on
	;as it went
	(defq speck (max +debris_size (/ size (sqrt (n2d n)))))
	(map! (lambda ()
			(particle-piece (nums-add mid (nums-scale (rnd-way) (* size +double_1/2 (rnd-unit))))
				(nums-add vel (nums-scale (rnd-way) (* +debris_throw (rnd-unit))))
				(rnd-way) +double_0 (* speck (+ +double_1/2 (rnd-unit))) seconds))
		'() 0 n))

(defun dust-specks (size left)
	; (dust-specks size left) -> num
	;the specks of a puff, the more the bigger it was, of those left of the
	;frame's
	(min left (max +debris_least (min +debris_most (n2i (* size +debris_specks))))))

(defun wrecks-dust (seconds)
	; (wrecks-dust seconds)
	;what of the ships' hulls and the turrets was blasted to dust this
	;frame, a puff each
	(defq left +debris_frame pieces (list))
	(each (lambda (n)
			(defq frame (elem-get wreck_frames n))
			(each (lambda ((at size vel &ignore))
					(when (> left 0)
						(defq specks (dust-specks size left))
						(setq left (- left specks))
						(each (# (push pieces %0)) (dust-puff (frame-out at frame) (quat-vec3-rot (second frame) vel) size specks seconds))))
				(. (elem-get wrecks n) :dusted)))
		wrecks_hit)
	(. debris :add 0 seconds pieces))

(defun fly-way ()
	; (fly-way) -> doubles
	;how fast the fighter flies, in the world
	(bind '(right up back) (quat-axes turn))
	(bind '(vr vu vf) vel)
	(nums-add (nums-add (nums-scale right vr) (nums-scale up vu)) (nums-scale back (neg vf))))

(defun cells-collect (dt)
	; (cells-collect dt)
	;the energy cells adrift near you drawn in, (. hull :scoop), from
	;further than semi-auto keeps you off what stands, and those that
	;reach you taken, each more of the bomb's charge, bomb_charge, a hair
	;over a twentieth, so any handfuls of twenty fill it, and heard; full,
	;they are left
	(when (< bomb_charge +double_1)
		(defq n (. (. loose :scoop eye (fly-way) +scoop_far +scoop_speed dt) :collect eye))
		(when (> n 0)
			(setq bomb_charge (min +double_1 (+ bomb_charge (* (n2d n) +cell_charge))))
			(sfx-play cell_sound :volume +cell_loud :duration +cell_long :adsr +cell_fade))))

(defun pods-collect (dt)
	; (pods-collect dt)
	;the fighters' pods adrift near you, drawn in as the cells are, those
	;shot off and those of what stood in a hangar, each two full
	;charges more of the missiles', up to ten, what the bar then stands
	;for till they are fired back to one, and heard; with no room for another they are left
	(when (<= (get :level missile_charge) (const (- +pod_most +pod_charge)))
		(defq n (. (. loose :scoop eye (fly-way) +scoop_far +scoop_speed dt :t) :collect eye :t))
		(when (> n 0)
			(def missile_charge :level (min +pod_most (+ (get :level missile_charge) (* (n2d n) +pod_charge))))
			(sfx-play cell_sound :volume +cell_loud :duration +cell_long :adsr +cell_fade))))

(defun spoke-step (n wreck)
	; (spoke-step n wreck)
	;a section of the ring is held by its spoke: broken anywhere, (. hull
	;:through?), it lets the section go; and a spoke's foot stands on the
	;section, while that is there
	(defq k (- n (find +ship_spoke vessels)))
	(unless (find n spokes_broken)
		(unless (. wreck :through?)
			(push spokes_broken n)
			(ring-open k)
			(. ring :let_go k)))
	(unless (find n feet_gone)
		(unless (. ring :foot? k)
			(push feet_gone n)
			(. wreck :let_go +spoke_by_foot))))

(defun views-keep (sides seconds)
	; (views-keep sides seconds)
	;the sides of the view, (view-sides), those it has now first, and those
	;it had of late, +seen_for, each (when sides), views_seen
	(defq was (filter (# (< (- seconds (first %0)) +seen_for)) (if (empty? views_seen) '() (rest views_seen))))
	(if (or (empty? was) (>= (- seconds (first (first was))) +seen_every)) (setq was (cat (list (list seconds sides)) was)))
	(setq views_seen (cat (list (list seconds sides)) was)))

(defun loose-look (at size)
	; (loose-look at size) -> (far seen)
	;how far a place is from the eye, and is a thing so big there in view,
	;or was of late, (views-keep)
	(defq to (nums-sub at eye))
	(list (vec-length to) (some (lambda ((& sides)) (every (# (> (nums-dot %0 to) (neg size))) sides)) views_seen)))

(defun wreck-counted (n)
	; (wreck-counted n) -> (wreck masses)
	;the wreck of vessel n as (. budget :sweep) is to count it: none of
	;what stands in a shield
	(defq wreck (elem-get wrecks n) sheltered (get :sheltered wreck))
	(list wreck (if (nempty? sheltered) (filter (# (not (find %0 sheltered))) (map (const !) (get :masses wreck))))))

(defun field-out (p)
	; (field-out p) -> (far out)
	;how far a place is from what the field is round, and the way out from
	;it: the station, if there is one, each ship that yet stands, by its box
	;in the world, (. shoves :box), and the way to that
	(field-nearest p (reduce (lambda (ats n)
			(when (defq box (. shoves :box n))
				(bind '(lo hi) box)
				(push ats (near-box p lo hi) (near-line p +zero_way (nums-scale (nums-add lo hi) +double_1/2))))
			ats)
		(map (const !) fleet_ships)
		(if (station?) (list (quat-vec3-rot station_turn (near-drum (quat-vec3-rot station_back p) +ring_radius (const (neg +spindle_half)) +spindle_half))) (list)))))

(defun loose-clear ()
	; (loose-clear)
	;what is loose of the ships and the ring let go of as it is far off, or
	;more than +loose_most are, and all there is counted, (. budget :sweep)
	(. scene_budget :sweep (cat (list (list ring ring_hit)) (map (const wreck-counted) wrecks_hit)) +loose_near +loose_far
		(lambda (i) (setq look_frame (if (> i 0) (elem-get wreck_frames (elem-get wrecks_hit (dec i)))))))
	(setq shield_fell 0))

(defun part-off (n ds)
	; (part-off n ds)
	;those sections of vessel n, with nothing left holding them to it, come
	;away, a vessel of their own, (Adrift), going as it went and off from
	;it and from the last blast
	(defq hull (elem-get wrecks n) frame (elem-get wreck_frames n) new_n (length wrecks) ship (if (< n (length vessels)) n (get :ship (elem-get isles (- n (length vessels)))))
		parts (reduce (# (+ %0 (. hull :standing %1))) ds 0) boxes (get :details hull)
		;the middle of what it leaves, and its own box
		box_of (lambda (all) (list (reduce (const nums-min) (map (const first) all)) (reduce (const nums-max) (map (const second) all))))
		box (box_of (map (# (elem-get (elem-get boxes %0) +det_box)) ds)) left (list))
	(each (lambda (det) (and (not (find (!) ds)) (> (. hull :standing (!)) 0) (push left (elem-get det +det_box)))) boxes)
	;the ship at it, if it is a dock, goes
	(ship-attacked n)
	;all of it going, it is from where its frame is, the docks' the core
	(defq from (if (empty? left) (first frame) (frame-out (nums-scale (reduce (const nums-add) (box_of left)) +double_1/2) frame))
		vel (first (vessel-going n))
		other (. (. (Hull-wreck render +hull_files (ids-new) +mesh_hull) :shots +bolt_reach) :build :nil))
	;met where they were no more, or one never hit left a wall there that
	;nothing is seen of
	(if (< n (length vessels)) (each (# (section-open n %0)) ds))
	(. other :joins loose new_n frame :t :t (third (vessel-hold new_n frame)))
	(. hull :part ds other)
	;the bomb is pulled by them where they are
	(each (# (and (= (elem-get %0 +pull_ship) n) (find (elem-get %0 +pull_sect) ds) (elem-set %0 +pull_ship new_n))) hole_pulls)
	(push wrecks other) (push wreck_frames frame) (push wrecks_hit new_n)
	(push isles (. (Adrift new_n ship frame box parts) :off vel from isle_blast))
	;a generator on them goes with them
	(each (# (and (= (elem-get %0 +site_vessel) n) (find (elem-get %0 +site_sect) ds) (elem-set %0 +site_vessel new_n))) shield_sites)
	(vessel-shelter n)
	(vessel-shelter new_n))

(defun parts-off (seconds)
	; (parts-off seconds)
	;each ship that has been hit, each of the docks and each solar wing, and
	;each part come away from one, looked at for what is held to it by nothing now, (. hull :cut_off), once in
	;+isle_every while it loses more: no two in one frame
	(some (lambda (n)
			(when (or (>= n (length vessels)) (nor (= n craft_n) (vessel-turns? n)))
				(defq hull (elem-get wrecks n) lost (get :losses hull))
				(bind '(at was) (ifn (. isle_next :find n) (list +double_0 0)))
				(when (and (/= lost was) (>= seconds at))
					(. isle_next :insert n (list (+ seconds +isle_every) lost))
					(each (# (part-off n %0)) (. hull :cut_off))
					;and what meets a section meets what stands of it, nothing if
					;none does
					(. shoves :left n (# (. hull :left? %0)))
					(when (. shoves :find n)
						(defq stood (ifn (. stood_were :find n) '()) stands (map (lambda (&ignore) (. hull :standing (!))) (get :joints hull)))
						(each (lambda (is)
								(and (> is 0) (nql is (if (< (!) (length stood)) (elem-get stood (!)))) (nempty? (defq left (. hull :left_boxes (!))))
									(. shoves :part n (!) (boxes-slabs left))))
							stands)
						(. stood_were :insert n stands))
					:t)))
		(cat wrecks_hit)))

(defun ripple-new (n at (size life) seconds)
	; (ripple-new n at (size life) seconds)
	;a ripple on the shield of vessel n, out from a place in the world, no
	;more than +ripples_most at once, the oldest gone first
	(push ripples (list n (frame-in at (elem-get wreck_frames n)) size life seconds))
	(if (> (length ripples) +ripples_most) (setq ripples (rest ripples))))

(defun shield-falls (z mid seconds)
	; (shield-falls z mid seconds)
	;a generator gone, its middle there: its shield down, and it goes off
	(setq shield_fell (+ shield_fell (elem-get shield_parts z)))
	(push flashes (list mid seconds +burst_life +burst_bright +shield_colour))
	(bind '(heard pan) (heard-at mid +missile_heard))
	(sfx-play boom_sound :volume heard :pan pan)
	(sparks-throw sparks mid seconds (* +hit_shards 3) (* +hit_streaks 3) +double_2 (vec-norm (nums-sub eye mid)))
	(each (const vessel-shelter) (filter (# (/= %0 craft_n)) wrecks_hit))
	(ripple-new (elem-get (elem-get shield_sites z) +site_vessel) mid +ripple_fall seconds))

(defun isle-dust (isle)
	; (isle-dust isle)
	;a part out of the field gone to dust, a cloud of it all through each of
	;its sections, and let go of; a generator on it goes off, what that held
	;left open
	(defq n (get :n isle) at (get :at isle) frame (elem-get wreck_frames n) vel (get :vel isle)
		speck (* (get :size isle) +isle_speck))
	(each (# (if (= (elem-get %0 +pull_ship) n) (elem-set %0 +pull_big +double_0))) hole_pulls)
	(each (# (and (= (elem-get %0 +site_vessel) n) (. shields :up? (!))
			(eql (. shields :hit (!) +double_10 :t) :falls) (shield-falls (!) at seconds_now)))
		shield_sites)
	(each (lambda ((lo hi))
			(. debris :add 0 seconds_now (map! (lambda ()
				(particle-piece (frame-out (apply (const doubles) (map (const rnd-between) lo hi)) frame)
					(nums-add vel (nums-scale (rnd-way) (* +debris_throw (rnd-unit)))) (rnd-way) +double_0
					(* speck (+ +double_1/2 (rnd-unit))) seconds_now)) '() 0 +isle_specks)))
		(filter (const identity) (vessel-left n (boxes-of (vessel-kind n)))))
	(bind '(heard pan) (heard-at at +missile_heard))
	(if (nempty? crunch_sounds) (sfx-play (elem-get crunch_sounds (random (length crunch_sounds))) :volume heard :pitch +knock_low :pan pan))
	(. (. (elem-get wrecks n) :stand_out) :unmesh)
	(if shoves (. shoves :gone n))
	(when (defq hold (. holds :find n))
		(. (get :world loose) :remove (third hold))
		(. holds :erase n))
	(setq wrecks_hit (filter (# (/= %0 n)) wrecks_hit)))

(defun lift-gone (n)
	; (lift-gone n)
	;a car knocked loose that is destroyed, or far off: what is left of it
	;gone to dust, (isle-dust), and nothing of it met or in the way of what
	;is loose, its track open again
	(wreck-hit n)
	(times (length (boxes-of (vessel-kind n))) (section-open n (!)))
	(isle-dust (elem-get knocked n))
	(elem-set wrecks n :nil)
	(elem-set knocked n :nil)
	(. isle_next :erase n)
	(. stood_were :erase n)
	(. (lift-of n) :gone))

(defun lift-renew (n)
	; (lift-renew n)
	;a new car in the place of the one gone: every section of it there, its
	;shield up, and a wall to what is loose, as they were as the battle began
	(elem-set sections_open n (list))
	(. hulls :whole_ship n)
	(. shields :raise (zone-of n))
	(each (# (if (= (elem-get %0 +site_home) n) (elem-set %0 +site_vessel n))) shield_sites)
	(ship-wall n)
	(. (lift-of n) :renewed))

(defun lifts-step ()
	; (lifts-step)
	;the elevator's cars that are off the stalk: one with nothing left of
	;it, or that has drifted far enough off, gone, (lift-gone); and one
	;gone, once nothing that came off it is about, a new one, (lift-renew).
	;The tracks of those loose yet shut to the rest
	(defq shut (list) ships (length fleet_ships) lifts (map! (const !) '() (- ships (fleet-lifts fleet)) ships))
	(each (lambda (n)
			(defq lift (lift-of n))
			(cond
				((and (eql (get :state lift) :away) (defq off (elem-get knocked n)))
					(if (or (> (vec-dist eye (get :at off)) +lift_far) (notany (const identity) (vessel-left n (boxes-of (vessel-kind n)))))
						(lift-gone n)
						(push shut (get :track lift))))
				((and (eql (get :state lift) :gone) (notany (# (and (= (get :ship %0) n) (find (get :n %0) wrecks_hit))) isles))
					(lift-renew n))))
		lifts)
	(each (# (def (lift-of %0) :shut shut)) lifts))

(defun ships-step (dt)
	; (ships-step dt)
	;each ship on its way out from its berth, or knocked, moved on, one
	;knocked till its engines have it steady: where it is, its
	;hull as it is met, and what the bomb is pulled by of it; and once it
	;is there, still, and as heavy as it is there. The cars of the elevator
	;with them, but that nothing steadies one of those, (lifts-step)
	(lifts-step)
	(defq out (filter (const ship-under-way?) (map (const !) moorings)))
	(each (# (if %0 (. %0 :step dt))) moorings)
	(each (lambda (off)
			(when (and off (get :under_way off))
				(. off :step dt)
				(and (not (lift-of (!))) (. off :steady (* +ship_steady dt)) (def off :under_way :nil))))
		knocked)
	(when (nempty? out)
		(setq fleet_at (fleet-now station_frame))
		(defq places (fleet-now +hulls_frame))
		(each (lambda (n)
				(defq frame (vessel-frame (elem-get fleet_at n)))
				(. hulls :moved n (elem-get places n))
				(each (# (if (= (elem-get %0 +pull_ship) n) (hole-pull-moved %0 frame))) hole_pulls)
				(unless (ship-under-way? n)
					(and shoves (. shoves :find n) (.-> shoves (:weigh n (ship-mass n)) (:place n frame (cat +zero_way) (cat +zero_way))))))
			out)))

(defun isles-step (dt)
	; (isles-step dt)
	;the parts come away moved on, each as one, drawn in to the bomb if it
	;is out, (. adrift :drawn), but one a shield is round yet; one out of
	;the field goes to dust, (. adrift :leaves)
	(each (lambda (isle)
			(defq n (get :n isle))
			(when (find n wrecks_hit)
				(and hole (notany (lambda (&ignore) (and (vessel-shielded? n (!)) (. (elem-get wrecks n) :left? (!)))) (boxes-of (vessel-kind n)))
					(. isle :drawn (get :at hole) +hole_far dt))
				(elem-set wreck_frames n (. (. isle :step dt) :frame))
				(each (# (if (= (elem-get %0 +pull_ship) n) (hole-pull-moved %0 (elem-get wreck_frames n)))) hole_pulls)
				(bind '(far out) (field-out (get :at isle)))
				(if (. isle :leaves far out dt) (isle-dust isle))))
		isles))

(defun shoves-new ()
	; (shoves-new) -> shoves
	;every big thing there is but what has come away: the station's own
	;hull, but not what turns, and each vessel that does not
	(setq shoves (Shoves))
	(each (lambda ((shape frame)) (. shoves :wall +shove_station shape frame)) (. hulls :walls world_in_station :nil))
	(each (lambda (frame)
			;a car on the stalk is in none's way, and in and out of the station
			(unless (or (= (!) craft_n) (lift-of (!)) (vessel-turns? (!)) (>= (!) (length vessels)))
				(defq boxes (vessel-slabs (!)))
				(if (some (const identity) boxes) (. shoves :add (!) frame boxes (ship-mass (!))))))
		wreck_frames)
	shoves)

(defun shove-knocked (n)
	; (shove-knocked n)
	;ship n as what it met has left it: one that was still, moved enough
	;that it shows, goes from now, no wall to what is loose till it is
	;steady again
	(bind '(vel spin) (. shoves :going n))
	(cond
		((defq off (ship-knocked n)) (. off :knocked vel spin))
		((and (ship-mass n) (> (+ (vec-length vel) (vec-length spin)) +ship_budge))
			(defq off (Adrift n n (elem-get wreck_frames n) (elem-get (vessel-design n) +design_box) 1))
			(def off :under_way :t)
			(elem-set knocked n (. off :knocked vel spin)))))

(defun shoves-step (dt seconds)
	; (shoves-step dt seconds)
	;the big things that move, ships and what has come away, knocked off
	;what they meet, (. shoves :meet), a crunch and sparks where they do
	(defq adrift (filter (# (find (get :n %0) wrecks_hit)) isles) under_way (filter (# (and (ship-under-way? %0) (. shoves :find %0))) (map (const !) fleet_ships)))
	(when (or (nempty? adrift) (nempty? under_way))
		(each (lambda (isle)
				(defq n (get :n isle) ship (get :ship isle))
				(unless (. shoves :find n)
					;let out of all that was one with it; none that is all gone
					;before it was ever here
					(if (some (const identity) (defq boxes (vessel-slabs n)))
						(. shoves :add n (elem-get wreck_frames n) boxes (n2d (max 1 (get :parts isle)))
							(cat (list ship) (map (# (get :n %0)) (filter (# (and (= (get :ship %0) ship) (/= (get :n %0) n))) isles))))))
				(when (. shoves :find n)
					(bind '(vel spin) (. isle :going))
					(. shoves :place n (elem-get wreck_frames n) vel spin)))
			adrift)
		(setq adrift (filter (# (. shoves :find (get :n %0))) adrift))
		(each (lambda (n)
				(bind '(vel spin &ignore) (vessel-going n))
				(. shoves :place n (elem-get wreck_frames n) vel spin))
			under_way)
		(when (nempty? (defq met (. shoves :meet dt)))
			(each (lambda (isle)
					(bind '(vel spin) (. shoves :going (get :n isle)))
					(. isle :knocked vel spin))
				adrift)
			(each (# (each! (lambda (n) (if (< -1 n (length fleet_ships)) (shove-knocked n))) (list %0) 0 2)) met)
			(bind '(& & at closing) (reduce (# (if (> (last %1) (last %0)) %1 %0)) met))
			(when (and (> closing +knock_least) (>= seconds knock_next))
				(setq knock_next (+ seconds +knock_apart))
				(bind '(heard pan) (heard-at at +crunch_heard))
				(if (nempty? crunch_sounds) (sfx-play (elem-get crunch_sounds (random (length crunch_sounds)))
					:volume (* heard (min +double_1 (/ closing +knock_full))) :pan pan :pitch +knock_low))
				(sparks-throw sparks at seconds +hit_shards +hit_streaks +double_2)))))

(defun holds-lend ()
	; (holds-lend)
	;each vessel in the world of what is loose where it is now, its walls
	;never hit with it, and one that may be knocked there, a ship that is
	;at no berth, its shield down, or a part come away, so heavy, (. shoves
	;:lend); before that world's step. None while the bomb is out: what it draws against
	;a hull would take that with it, all of a ship gone to it in a moment
	(defq mover (. (get :world loose) :mover))
	(. holds :each (lambda (n hold)
		(bind '(at spin thing was &ignore) hold)
		(defq moves (vessel-adrift? n))
		(when (or moves was)
			(bind '(to turn) (elem-get wreck_frames n))
			(nums-add to +zero_way at)
			(nums-add to +zero_way (. mover :place thing))
			(nums-add (first (vessel-going n)) +zero_way (. mover :velocity thing))
			(each (# (elem-set spin (+ 3 (!)) %0)) turn))
		(when (nql moves was)
			(elem-set hold 3 moves)
			(if (< n (length vessels)) (times (length (elem-get (get :skins hulls) n)) (. loose :walls_move (skin-key n (!)) moves))))
		(elem-set hold 4 (defq lent (and shoves (not hole) (or (>= n (length vessels)) (not (vessel-shielded? n))) (. shoves :lend n mover thing))))
		(unless lent (. mover :set thing :kinematic :t)))))

(defun holds-felt ()
	; (holds-felt)
	;each that something loose has knocked, (. shoves :felt), goes so
	(defq mover (. (get :world loose) :mover))
	(. holds :each (lambda (n (& & thing & lent))
		(and lent (. shoves :felt n mover thing) (cond
			((< n (length vessels)) (shove-knocked n))
			(:t (bind '(vel spin) (. shoves :going n))
				(. (elem-get isles (- n (length vessels))) :knocked vel spin)))))))

(defun wrecks-step (dt seconds)
	; (wrecks-step dt seconds)
	;what was hit moved on, and the turrets of a vessel whose bays have
	;gone since let go of; then all that is loose, with what has just come
	;loose, each hull a wall to it where it is now
	(isles-step dt)
	(shoves-step dt seconds)
	(defq step (lambda (n)
		(defq wreck (elem-get wrecks n))
		(setq look_frame (elem-get wreck_frames n))
		(if (get :beside wreck) (. wreck :stand_moved look_frame (vessel-adrift? n)))
		(.-> wreck (:looked (# (loose-look (frame-out %0 look_frame) %1))) (:step dt seconds))
		(and (< n (length vessels)) (nempty? (elem-get sections_open n)) (turrets-loose n))
		(if (vessel-turns? n) (spoke-step n wreck))
		(. wreck :batches)))
	(each (# (if (/= %0 craft_n) (step %0))) wrecks_hit)
	(loose-take)
	(if (station?) (turning-take))
	(holds-lend)
	(step craft_n)
	(holds-felt)
	(parts-off seconds)
	(cells-collect dt)
	(pods-collect dt)
	(wrecks-dust seconds))

(defun ring-dust (seconds)
	; (ring-dust seconds)
	;what of the ring was blasted to dust this frame, (. ring :dusted), a
	;puff each where it was in the world, the more specks the bigger it
	;was, +debris_specks, but no more than +debris_frame a frame, going on
	;as it went: along the ring as fast as the ring turns it there and its
	;own way in the ring's frame, (section-world), the frame's ways round,
	;in and along the axis there
	(defq frame station_frame angle (* seconds_now +ring_turn) left +debris_frame pieces (list))
	(each (lambda ((at size (vx vy vz) &ignore))
			(when (> left 0)
				(defq n (dust-specks size left)
					r (- +section_out (second at))
					vel (section-way (doubles (+ (* vx (/ r +section_out)) (* +ring_turn r)) vy vz) at frame angle)
					mid (section-world at frame angle))
				(setq left (- left n))
				(each (# (push pieces %0)) (dust-puff mid vel size n seconds))))
		(. ring :dusted))
	(. debris :add 0 seconds pieces))

(defun ring-new ()
	; (ring-new)
	;the ring's sections whole again, a wreck of them made, (Section-wreck),
	;the last's meshes let go of
	(if ring (. ring :unmesh))
	(. hulls :whole)
	(setq ring (. (. (Section-wreck render +section_files (ids-new) +mesh_hull ring_bases) :shots +bolt_reach) :build) ring_hit (list)))

(defun station-hit (from to &optional show)
	; (station-hit from to [show]) -> :nil | at
	;where a shot flown from from to to this frame first meets the stalk,
	;the station or a ship docked, (. hulls :meet), what is left of a
	;section of the ring hit before, (ring-hit), or of a ship's hull
	;or a turret, (wrecks-hit), the nearest: off the face
	;it met by +flash_off and not in it, as what goes off there lights the
	;face. :nil if it meets none, or has not moved
	(defq way (nums-sub to from) far (vec-length way))
	(when (> far +double_0)
		(defq met (. hulls :meet (quat-vec3-rot station_back from) (quat-vec3-rot station_back way) (* seconds_now +ring_turn))
			left (ring-hit from to) ship (wrecks-hit from (nums-scale way (/ +double_1 far)) (if met (* far met) far) show))
		(if ship (setq met (/ ship far)))
		(cond
			((and left (or (not met) (< (first left) met))) (second left))
			(met (nums-add from (nums-scale way (- met (/ +flash_off far))))))))

(defun fly-vel (dt asked &optional brake)
	; (fly-vel dt asked [brake])
	;the fighter's speed its own ways, right, up and forward, each brought
	;to what is asked of it, at +speed_change, or eased off at +speed_ease
	;where nothing is, unless it brakes
	(setq vel (apply (const doubles) (map (lambda (v a)
			(defq most (* (if (and (= a +double_0) (not brake)) +speed_ease +speed_change) dt))
			(max (- v most) (min (+ v most) a)))
		vel asked))))

(defun craft-met (from to side)
	; (craft-met from to side) -> :nil | (at fighter)
	;where a shot of a side, +side, flown from from to to first meets a
	;fighter it may hit, and that one
	(defq way (nums-sub to from) far (vec-length way))
	(and fighters (> far +double_0)
		(defq hit (. fighters :aim from (setq way (nums-scale way (/ +double_1 far))) far side))
		(list (nums-add from (nums-scale way (first hit))) (second hit))))

(defun shot-met (from to side)
	; (shot-met from to side) -> :nil | (at fighter)
	;where a shot of a side, +side, flown from from to to first meets
	;anything, (station-hit), or a fighter it may hit, that one, :nil if
	;it is what stands
	(defq at (station-hit from to))
	(ifn (craft-met from (ifn at to) side) (if at (list at :nil))))

(defun show-look (shot t)
	; (show-look shot t) -> :nil | at
	;where a bolt for show, t seconds since it was fired, has met what
	;stands. It breaks nothing, so it looks but once each +show_look, as
	;far ahead as it goes till the next, and goes off there once it has
	;come that far
	(bind '(from vel &ignore) shot)
	(when (>= t (elem-get shot +show_look_at))
		(defq a (nums-add from (nums-scale vel t)) at (station-hit a (nums-add a (nums-scale vel +show_look)) :t))
		(elem-set shot +show_look_at (+ t +show_look))
		(elem-set shot +show_met (if at (list at (+ t (/ (vec-dist at a) (vec-length vel)))))))
	(and (defq met (elem-get shot +show_met)) (>= t (second met)) (first met)))

(defun loose-near (at r)
	; (loose-near at r) -> :nil | (depth out)
	;as (station-near) has what stands, and else the big pieces adrift, but
	;those no further off than +bump_round
	(or (station-near at r)
		(if (defq got (. loose :adrift at (min r +bump_round) +bump_least)) (rest got))))

(defun loose-bump (at vel)
	; (loose-bump at vel) -> :nil | (at vel closing)
	;a fighter at a place, going so, in a big piece adrift: out of it, how
	;it goes then, and how fast they closed, the piece knocked too, (. hull
	;:bumped); :nil if it is in none
	(when (defq got (. loose :adrift at +bump_wide +bump_least))
		(bind '(thing depth out) got)
		(bind '(vel closing) (ifn (. loose :bumped thing (nums-sub at (nums-scale out (- +bump_wide depth))) out vel +bump_mass) (list vel +double_0)))
		(list (nums-add at (nums-scale out depth)) vel closing)))

(defun keep-off ()
	; (keep-off)
	;you knocked by a big piece adrift, (loose-bump), and heard if hard
	(when (defq got (loose-bump eye (fly-way)))
		(bind '(at way closing) got)
		(bind '(right top back) (quat-axes turn))
		(setq eye at vel (doubles (nums-dot way right) (nums-dot way top) (neg (nums-dot way back))))
		(if (> closing +bump_heard) (sfx-play thud_sound :volume (min +double_1 (/ closing +speed_side)) :pitch +knock_low))))

(defun keep-out (dt)
	; (keep-out dt)
	;the fighter kept out of the stalk and the station's parts, as they
	;stand now: anywhere inside one, +keep_clear of it, it is put back out
	;the nearest way, (station-near), and given the speed it was put out
	;at, over the frame of dt seconds: what it had into the face lost, and
	;the face's own as it comes on, a spoke's as it turns, so it is carried
	;off by it; its speed along the face and away from it kept, so its
	;thrust takes it off. Out of what it is deepest in first, +keep_faces
	;times at most, as out of one it may be in another beside it
	(defq was eye left +keep_faces)
	(while (and (> left 0) (defq in (station-near eye +keep_clear)))
		(setq left (dec left) eye (nums-add eye (nums-scale (second in) (first in)))))
	(when (and (/= left +keep_faces) (> dt +double_0))
		(bind '(right top back) (quat-axes turn))
		(defq way (nums-add (fly-way) (nums-scale (nums-sub eye was) (recip dt))))
		(setq vel (doubles (nums-dot way right) (nums-dot way top) (neg (nums-dot way back))))))

(defun keep-near (dt)
	; (keep-near dt)
	;the fighter, in every mode, kept where the battle is, within
	;+field_far of what yet stands, (field-out): its speed out from that no
	;more than it can stop in before the edge at +speed_change, held to that
	;each frame, and past it brought back in as fast as easing off,
	;+speed_ease, stops it there, its speed out taken off at twice
	;+speed_change each second, more than its thrust gives it
	(bind '(far out) (field-out eye))
	(when (> far +double_1)
		(defq way (fly-way) going (nums-dot way out)
			most (if (< far +field_far) (sqrt (* (const (* +double_2 +speed_change)) (- +field_far far)))
				(neg (sqrt (* (const (* +double_2 +speed_ease)) (- far +field_far))))))
		(when (> going most)
			(bind '(right top back) (quat-axes turn))
			(setq way (nums-add way (nums-scale out (- (if (< far +field_far) most (max most (- going (* (const (* +double_2 +speed_change)) dt)))) going)))
				vel (doubles (nums-dot way right) (nums-dot way top) (neg (nums-dot way back)))))))

(defun clear-now ()
	; (clear-now) -> metres
	;how near the fighter may come to the stalk and the station as it looks
	;ahead, (path-clear): +ahead_clear, or if it is nearer than that to any
	;of it now, as near as it is to the nearest less +keep_clear, so where
	;it is never reads as in the way and it may fly out of a corner, never
	;further in
	(defq in (station-near eye +ahead_clear))
	(if in (max +double_1 (min +ahead_clear (- +ahead_clear (first in) +keep_clear))) +ahead_clear))

(defun path-clear (way speed far clear)
	; (path-clear way speed far clear) -> (metres out)
	;how far the fighter flying its way, a unit, at speed, is clear of the
	;stalk and the station, clear, (clear-now), each looked at as it will stand
	;when the fighter is there, (station-near), every so far, +ahead_step
	;at least and +ahead_samples looks at most, out to far, through the
	;holes shot in the ring: more than far if it is clear all of it; and
	;the way out of the face first met, in the world, a unit, or :nil
	(defq step (max +ahead_step (/ far (n2d +ahead_samples))) at +double_0 in :nil)
	(while (and (not in) (<= at far))
		(setq at (+ at step) in (station-near (nums-add eye (nums-scale way at)) clear (/ at speed))))
	(list at (if in (second in))))

(defun keep-clear (asked)
	; (keep-clear asked) -> (asked brake)
	;semi-auto: the thrust asked by hand, its own ways, as the fighter
	;goes, kept clear of the station. Looked ahead the way it flies as far
	;as it takes to stop and half a second more, (path-clear), no nearer
	;anything than it is, (clear-now): clear, the
	;thrust as asked; else the way round, four ways +ahead_feel off it,
	;about it, the one clear furthest, if further than straight on, the
	;nearest the way out of the face met if as far, kept so many frames,
	;+clear_frames, while it is still met: thrust to the side toward it,
	;+speed_side, on each of its own ways the hand does not ask as much
	;that way; no way round, all of it braked to a stop
	(defq way (fly-way) speed (vec-length way) out (list asked :nil) best +double_0 face :nil clear +ahead_clear
		far (+ (/ (* speed speed) (const (* +double_2 +speed_change))) (* speed +double_1/2) +ahead_clear))
	(when (>= speed +double_1)
		(setq clear (clear-now))
		(bind '(best face) (path-clear (setq way (nums-scale way (recip speed))) speed far clear)))
	(cond
		((or (< speed +double_1) (> best far)) (setq clear_way :nil))
		(:t (when (or (not clear_way) (<= (setq clear_for (dec clear_for)) 0))
				(bind '(right top back) (quat-axes turn))
				(defq a (nums-sub right (nums-scale way (nums-dot right way))) lean +double_-1)
				(if (< (vec-length a) +double_1/2) (setq a (nums-sub top (nums-scale way (nums-dot top way)))))
				(setq a (vec-norm a) clear_way :nil clear_for +clear_frames)
				(defq b (vec-cross-3d way a))
				(each (lambda (axis)
						(bind '(run &ignore) (path-clear (vec-norm (nums-add (nums-scale way (const (cos +ahead_feel)))
							(nums-scale axis (const (sin +ahead_feel))))) speed far clear))
						(defq run (min run (+ far +double_1)) by (if face (nums-dot axis face) +double_0))
						(when (or (> run best) (and clear_way (= run best) (> by lean)))
							(setq best run lean by clear_way axis)))
					(list a (nums-scale a +double_-1) b (nums-scale b +double_-1))))
			(setq out (if clear_way
				(progn (bind '(right top back) (quat-axes turn))
					(list (apply (const doubles) (map (lambda (hand side)
							(cond
								((< (abs side) +double_1) hand)
								((and (> (* hand side) +double_0) (>= (abs hand) (abs side))) hand)
								(side)))
						asked (list (* (nums-dot clear_way right) +speed_side) (* (nums-dot clear_way top) +speed_side)
							(neg (* (nums-dot clear_way back) +speed_side))))) :nil))
				(list (const (doubles +double_0 +double_0 +double_0)) :t)))))
	out)

(defun thrust-heard ()
	; (thrust-heard)
	;the roar held as thrust is, louder for the drive forward than the
	;thrusters, from a place at random in its loop each burn, and let go
	;of with it, to die away
	(defq loud (cond
		((or (not flying) (eql mode :auto)) :nil)
		((held? +sc_w) +thrust_loud)
		((held? +sc_s +sc_a +sc_d) +thrusters_loud)))
	(cond
		(loud (setq thrust_voice (sfx-hold (if thrust_on thrust_voice) thrust_sound
			:offset (* (rnd-unit) +thrust_long) :volume loud :adsr +thrust_shape)))
		(thrust_on (sfx-release thrust_voice)))
	(setq thrust_on loud))

(defun fly (dt)
	; (fly dt)
	;the fighter, by hand, turned by the stick and rolled by the keys, each
	;coming to what is asked over +turn_ease; or by the autopilot, turned
	;to its way, (auto-way), level, no faster than the stick turns it, at
	;its speed. Then flown on as fast as it goes its own ways: by hand,
	;its thrust, W forward and S back, A to the left and D the right, each
	;way got up to its most while held and let go easing off to a stop,
	;(fly-vel), and in semi-auto kept clear of the station, (keep-clear),
	;thrust to the side round what is ahead or braked; in every mode kept
	;where the battle is, (keep-near). A turn about its own across is the
	;nose up, about its own up the nose left, about its own back a roll to
	;the left
	(cond
		((nql mode :auto)
			(defq asked (doubles +double_0 +double_0 +double_0))
			(when stick
				(bind '(sx sy) stick)
				(setq asked (doubles (* (stick-at sy) +turn_most) (* (neg (stick-at sx)) +turn_most) +double_0)))
			(cond
				((held? +sc_left) (elem-set asked 2 +roll_most))
				((held? +sc_right) (elem-set asked 2 (neg +roll_most))))
			(setq spin (nums-add spin (nums-scale (nums-sub asked spin) (min +double_1 (/ dt +turn_ease)))))
			(defq angle (* (sqrt (nums-dot spin spin)) dt))
			(if (> angle +double_0)
				(setq turn (quat-unit (quat-mul turn (quat-axis-angle (vec-norm spin) angle)))))
			(setq asked (doubles (cond ((held? +sc_d) +speed_side) ((held? +sc_a) (neg +speed_side)) (+double_0))
				+double_0 (cond ((held? +sc_w) +speed_most) ((held? +sc_s) (neg +speed_side)) (+double_0))))
			(bind '(asked brake) (if (eql mode :semi) (keep-clear asked) (list asked :nil)))
			(fly-vel dt asked brake))
		(:t (setq spin (doubles +double_0 +double_0 +double_0)
				turn (quat-toward turn (quat-frame (auto-way) (const (doubles +double_0 +double_1 +double_0)))
					(* +turn_most dt)))
			(fly-vel dt (const (doubles +double_0 +double_0 +auto_speed)))))
	(keep-near dt)
	(setq eye (nums-add eye (nums-scale (fly-way) dt)))
	(keep-off)
	(keep-out dt))

(defun sight-point ()
	; (sight-point) -> doubles
	;where the shots of all the guns meet: what is under the sight as far
	;as a bolt flies, (station-hit); or if that is nothing, as far off as
	;the nearest thing adrift no more than +sight_near from the line of it;
	;or +sight_far off
	(defq far +sight_far nearer (lambda (to way)
		(defq along (nums-dot to way))
		(and (< +double_1 along far) (< (vec-length (nums-sub to (nums-scale way along))) +sight_near) (setq far along))))
	(cond
		((defq met (shot-met eye (nums-add eye (nums-scale aim_way (const (* +bolt_speed +bolt_life)))) +side_ours)) (first met))
		(:t (each (lambda (n)
					(defq wreck (elem-get wrecks n) frame (elem-get wreck_frames n) p (frame-in eye frame)
						way (quat-vec3-rot (quat-conj (second frame)) aim_way) mover (. (get :world wreck) :mover))
					(each (# (nearer (nums-sub (. mover :place %0) p) way)) (get :moving wreck)))
				wrecks_hit)
			(if fighters (each (# (nearer (nums-sub (. %0 :at) eye) aim_way)) (get :all fighters)))
			(nums-add eye (nums-scale aim_way far)))))

(defun fire (seconds missile)
	; (fire seconds missile)
	;a bolt from the next of the four guns, or a missile from under the
	;cockpit, straight at what is under the sight, (sight-point), with the
	;fighter's own speed as well as its own, so it is not overtaken,
	;(shot-vel); none till its charge has enough
	(defq charge (if missile missile_charge bolt_charge))
	(when (. charge :ready? seconds)
		(. charge :spend seconds)
		(bind '(right up back) (quat-axes turn))
		(defq to (sight-point) own (fly-way))
		(cond
			(missile
				(defq from (nums-sub eye (nums-scale up +missile_down)))
				(push missiles (list from (shot-vel from to own +missile_speed) seconds +double_0))
				(sfx-play launch_sound))
			(:t (bind '(gx gy) (elem-get *guns* gun))
				(defq from (nums-add eye (nums-add (nums-scale right gx) (nums-scale up gy))))
				(setq gun (% (inc gun) (length *guns*)))
				(push bolts (list from (shot-vel from to own +bolt_speed) seconds))
				(sfx-play shot_sound :pan (if (> gx +double_0) +gun_pan (neg +gun_pan)) :volume +shot_loud)))))

(defun hit-heard (at shielded seconds &optional share)
	; (hit-heard at shielded seconds [share])
	;a hit heard, a shield's if what it hits has one, softer, else a
	;thud, at a pitch at random, or only a share as loud, unless the last
	;began less than +hit_apart ago
	(when (>= seconds hit_next)
		(setq hit_next (+ seconds +hit_apart))
		(bind '(heard pan) (heard-at at +hit_heard))
		(sfx-play (if shielded hit_sound thud_sound) :pitch (rnd-between +hit_low +hit_high)
			:volume (* heard (if shielded +shield_loud +hit_loud) (ifn share +double_1)) :pan pan)))

(defun parts-of (kind)
	; (parts-of kind) -> (num ...)
	;how many parts each section of a design is of, (tree-parts)
	(unless (elem-get kind_parts kind)
		(bind '(& (& & & flat &ignore) &ignore) (first (elem-get moulds kind)))
		(elem-set kind_parts kind (map (lambda ((& & & & & & & & & & shown &ignore)) (reduce (const +) shown 0)) flat)))
	(elem-get kind_parts kind))

(defun shield-owed ()
	; (shield-owed) -> num
	;how many parts there are of what has no shield and has not been hit,
	;so (. budget :busy) does not have them: they may all yet come apart
	(defq owed 0 ships (length fleet_ships) spoke (find +ship_spoke vessels))
	(each (lambda (kind)
			(defq n (!))
			(unless (or (= n craft_n) (find n wrecks_hit))
				(each (# (unless (vessel-shielded? n (!)) (setq owed (+ owed %0)))) (parts-of kind))))
		vessels)
	(if (station?) (times +ring_sections (unless (or (find (!) ring_hit) (ring-shielded? (!))) (setq owed (+ owed (. ring :parts (!)))))))
	owed)

(defun shield-over (z owed)
	; (shield-over z owed) -> num
	;how many parts have to go before there is room in the scene for all a
	;zone is round to come apart, with all else that has no shield, owed,
	;(shield-owed); 0 if there is
	(when (= (elem-get shield_parts z) 0)
		(defq parts 0 ships (length fleet_ships))
		(each (lambda (kind)
				(defq n (!))
				(unless (= n craft_n) (each (# (if (eql (zone-of n (!)) z) (setq parts (+ parts %0)))) (parts-of kind))))
			vessels)
		(and (station?) (< (dec ships) z (+ ships +ring_sections)) (setq parts (+ parts (. ring :parts (- z ships)))))
		(elem-set shield_parts z parts))
	(. scene_budget :over (+ (elem-get shield_parts z) owed shield_fell)))

(defun shield-room? (z)
	; (shield-room? z) -> :t | :nil
	;is there room for a zone's shield to fall, (shield-over)
	(= (shield-over z (shield-owed)) 0))

(defun shields-due ()
	; (shields-due) -> ((left from) ...)
	;of the generators nearest you that are up, the nearest first, how many
	;parts have to go before each can fall, shield_overs, and what that is
	;counted from, (count-bars)
	(map (lambda ((z &ignore)) (. shields :due z (elem-get shield_overs z) (elem-get shield_parts z)))
		(domes-near shield_domes eye +dues_most)))

(defun ripple-vals ()
	; (ripple-vals) -> ((name val) ...)
	;the ripples as hole_frame.shader has them: the way to each from the
	;eye and how wide it is seen, fast at first, and how strong, less as it
	;goes
	(defq ways (list) strong (list))
	(each (lambda ((n at size life born))
			(defq u (/ (- seconds_now born) life) to (nums-sub (frame-out at (elem-get wreck_frames n)) eye) far (max +double_1 (vec-length to)))
			(push ways (cat (nums-scale to (/ +double_1 far)) (doubles (min +double_1/2 (/ (* size (sqrt (max +double_0 u))) far)))))
			(push strong (max +double_0 (- +double_1 u))))
		ripples)
	(while (< (length ways) +ripples_most) (push ways +hole_none) (push strong +double_0))
	(cat (map (const list) '(ripple0 ripple1 ripple2 ripple3 ripple4 ripple5 ripple6 ripple7) ways)
		(list (list 'strong_a (apply (const doubles) (slice strong 0 4))) (list 'strong_b (apply (const doubles) (slice strong 4 8))))))

(defun ripples-step (dt seconds)
	; (ripples-step dt seconds)
	;those that are done let go of, and each generator mended a little
	(setq ripples (filter (lambda ((n at size life born)) (< (- seconds born) life)) ripples))
	(. shields :step dt))

(defun shot-lands (at reach harm ripple seconds)
	; (shot-lands at reach harm ripple seconds) -> :nil | vessel
	;a shot of yours gone off at a place, reaching so far: a generator it
	;is at hurt so much, (. shields :hit), which may fall; and what is there
	;that no shield is round blasted, (ring-blast), (wrecks-blast). The
	;vessel whose shield took it, a ripple there on it
	(setq shield_met :nil)
	(defq held :nil)
	(shields-each (lambda (z mid r)
		(when (< (vec-dist at mid) (+ r (* reach +double_1/2)))
			(defq n (elem-get (elem-get shield_sites z) +site_vessel))
			(ship-attacked n)
			(if (eql (. shields :hit z harm (shield-room? z)) :falls) (shield-falls z mid seconds) (setq held n)))))
	(ring-blast at reach)
	(wrecks-blast at reach)
	(if held (setq shield_met held))
	(if shield_met (ripple-new shield_met at ripple seconds))
	shield_met)

(defun shield-site (n place frame lo hi under)
	; (shield-site n place frame lo hi under) -> site
	;where vessel n's generator stands, its place (at turn) and its frame
	;in the station's: on its back, or the side of a spoke that is along
	;the station's axis, or if under the other side of either, as high and as near its middle as there is a flat
	;place big enough with no battery by it, felt for from outside, (. hulls
	;:meet), in a box in its frame, lo to hi, as big as goes with all of it
	(bind '(all_lo all_hi) (elem-get (vessel-design n) +design_box))
	(defq size (nums-sub hi lo) mid (nums-scale (nums-add lo hi) +double_1/2)
		out (quat-vec3-rot (quat-conj (second frame)) (if (< n (length fleet_ships)) (quat-vec3-rot (second place) +battery_y) +station_z))
		out (if under (nums-scale out +double_-1) out)
		;the axes of its box: the one out, the longest of the others, and the last
		axes (const `'(,(doubles +double_1 +double_0 +double_0) ,(doubles +double_0 +double_1 +double_0) ,(doubles +double_0 +double_0 +double_1)))
		by_out (map (# (abs (nums-dot %0 out))) axes) u (find (reduce (const max) by_out) by_out)
		up (nums-scale (elem-get axes u) (if (< (nums-dot (elem-get axes u) out) +double_0) +double_-1 +double_1))
		others (filter (# (/= %0 u)) '(0 1 2)) a (if (> (elem-get size (first others)) (elem-get size (second others))) (first others) (second others))
		along (elem-get axes a) side (elem-get axes (- 3 u a)) deep (+ (elem-get size u) +dome_over +dome_over)
		top (nums-add mid (nums-scale up (+ (* (elem-get size u) +double_1/2) +dome_over)))
		guns (battery-ats (elem-get (elem-get *hosts* (elem-get vessels n)) +host_guns))
		r (min (max +dome_least (min +dome_most (* (reduce (const max) (nums-sub all_hi all_lo)) +dome_share))) (* (elem-get size (- 3 u a)) +dome_wide)) found :nil
		feel (lambda (p)
			(if (defq t (. hulls :meet (frame-out p frame) (quat-vec3-rot (second frame) (nums-scale up (neg deep))) +double_0)) (* t deep))))
	(while (and (not found) (> r +double_1))
		(defq best +double_-10)
		(each (lambda (across)
				(each (lambda (share)
						(defq p (nums-add top (nums-scale along (* share (elem-get size a))) (nums-scale side (* across (elem-get size (- 3 u a)))))
							wide (* r +dome_collar)
							deeps (map (lambda ((x y)) (feel (nums-add p (nums-scale along (* x wide)) (nums-scale side (* y wide)))))
								(const `'((,+double_0 ,+double_0) (,+double_1 ,+double_0) (,+double_-1 ,+double_0) (,+double_0 ,+double_1) (,+double_0 ,+double_-1)))))
						(when (every (# %0) deeps)
							(defq most (reduce (const max) deeps) least (reduce (const min) deeps) at (nums-sub p (nums-scale up (* (+ most least) +double_1/2)))
								;the higher and the nearer its middle the better
								good (- (neg (/ least deep)) (* (abs share) +dome_middle) (* (abs across) +dome_middle)))
							;behind what stands higher, fore or aft, it is not seen
							(each (# (if (defq by (feel (nums-add p (nums-scale along (* r %0))))) (if (< by (- least r)) (-- good +dome_middle)))) (const `'(,(n2d 5) ,(n2d -5))))
							(and (> good best) (< (- most least) (* r +dome_flat)) (every (# (> (vec-dist %0 at) (+ wide +turret_reach))) guns)
								(setq best good found (list n at (quat-frame along up) r)))))
					(const `'(,+double_0 ,(n2d 0.05) ,(n2d -0.05) ,(n2d 0.1) ,(n2d -0.1) ,(n2d 0.15) ,(n2d -0.15) ,(n2d 0.2) ,(n2d -0.2) ,(n2d 0.25) ,(n2d -0.25) ,(n2d 0.3) ,(n2d -0.3) ,(n2d 0.35) ,(n2d -0.35) ,(n2d 0.4) ,(n2d -0.4)))))
			(const `'(,+double_0 ,(n2d 0.1) ,(n2d -0.1) ,(n2d 0.2) ,(n2d -0.2) ,(n2d 0.3) ,(n2d -0.3))))
		(setq r (* r (const (n2d 0.75)))))
	(ifn found (list n (nums-add mid (nums-scale up (* (elem-get size u) +double_1/2))) (quat-frame along up) +dome_least)))

(defun shield-sites-new ()
	; (shield-sites-new) -> (site ...)
	;where each zone's generator stands, (zone-of): each ship's and spoke's
	;own, one felt for of each design; the core's on the flat of its hub; and
	;each solar wing's on its mast, half way out. Not all the one way up:
	;every other spoke's on its far side, and the second wing's, and those of
	;a ship that is split its back and its belly by turns
	(defq places (vessel-places +hulls_frame +double_0) frames (vessel-frames places) sites (list) made (map (lambda (&ignore) :nil) (cat *designs* *designs*))
		ships (length fleet_ships) spoke (find +ship_spoke vessels) wing (find +ship_solar vessels) berth (find +ship_berth vessels))
	;each its sections, by number, of those a design is split into
	(defq groups (lambda (kind)
			(defq cuts (rest (ifn (some (# (if (= (first %0) kind) %0)) *ship_splits*) '(0))) out (map (lambda (&ignore) (list)) (cat '(0) cuts)))
			(each (lambda ((lo hi))
					(defq mid (n2i (* (+ (first lo) (first hi)) +double_1/2)))
					(push (elem-get out (reduce (# (if (>= mid %1) (inc %0) %0)) cuts 0)) (!)))
				(boxes-of kind))
			out)
		of_kind (lambda (n)
			(defq kind (elem-get vessels n) boxes (boxes-of kind) parts (groups kind)
				odd (if (and spoke (>= n spoke)) (logand (- n spoke) 1) 0) key (+ (* kind 2) odd))
			(ifn (elem-get made key) (elem-get (elem-set made key (map (lambda (ks)
					(defq in (map (# (elem-get boxes %0)) ks))
					;the one there is of a ship not split, by all of it
					(bind '(lo hi) (if (= (length parts) 1) (elem-get (elem-get *designs* kind) +design_box)
						(list (reduce (const nums-min) (map (const first) in)) (reduce (const nums-max) (map (const second) in)))))
					(defq site (shield-site n (elem-get places n) (elem-get frames n) lo hi (= (logand (+ (!) odd) 1) 1)) at (second site)
						fars (map (# (box-far at (first %0) (second %0))) in))
					(cat site (list n (elem-get ks (find (reduce (const min) fars) fars)))))
				parts)) key)))
		site_on (lambda (n i) (defq site (cat (elem-get (of_kind n) i))) (elem-set site +site_vessel n) (elem-set site +site_home n) site))
	(each (# (push sites (site_on %0 0))) (cat (map! (const !) '() 0 ships) (if (station?) (map! (# (+ spoke (!))) '() 0 +ring_sections) '())))
	(cond
		((not (station?)))
		;with no stalk, on the roof of a module of the docks
		((not (elem-get world +world_stalk))
			(push sites (list (inc ships) (const (doubles (n2d 55) +port_half +double_0)) (quat-unity) +dome_most (inc ships) 0)))
		(:t (defq on (elem-get frames berth))
		(push sites (list berth (frame-in (doubles (* (+ +spindle_radius +hub_radius) +double_1/2) +double_0 +hub_half) on)
			(quat-mul (quat-conj (second on)) (quat-frame +station_x +station_z)) +dome_most berth 0))))
	(bind '(lo hi) (section-box (first ((elem-get (elem-get *designs* +ship_solar) +design_sections) +ship_solar))))
	(each (lambda (kind)
			(if (= kind +ship_solar) (push sites (list (!) (doubles (* (+ (first lo) (first hi)) +double_1/2) (second (if (= (!) wing) hi lo)) +double_0)
				(if (= (!) wing) (quat-unity) (quat-axis-angle +station_x +double_pi)) (max +dome_least (/ (third hi) +dome_collar)) (!) 0))))
		vessels)
	;with no stalk, each half of the spindle's on its side, in the middle of
	;a section of it, and each wedge of the hub's own
	(each (lambda (kind)
			(cond
				((= kind +ship_core_low) (push sites (list (!) (const (doubles (n2d -224) (n2d 42) +double_0)) (quat-unity) +dome_most (!) 1)))
				((= kind +ship_core_top) (push sites (list (!) (const (doubles (n2d 182) (n2d 42) +double_0)) (quat-unity) +dome_most (!) 2)))
				((= kind +ship_wedge) (push sites (site_on (!) 0)))))
		vessels)
	;then the rest of each ship that is split, its first its own number
	(setq ship_zones (map (lambda (kind)
			(defq n (!) parts (groups kind) zones (map (lambda (&ignore) n) (boxes-of kind)))
			(each! (lambda (ks)
					(each (# (elem-set zones %0 (length sites))) ks)
					(push sites (site_on n (!))))
				(list parts) 1 (length parts))
			(if (> (length parts) 1) zones))
		fleet_ships))
	;each a little smaller than the place there is for it
	(each (# (elem-set %0 +site_dome (* (elem-get %0 +site_dome) +dome_size))) sites)
	sites)

(defun shield-insts ()
	; (shield-insts) -> ((:nil | floats :nil | floats) ...)
	;of each vessel its generator, if it has one that is up, as its
	;batteries' instances are, (battery-insts): its place, how big and its
	;turn, x y z w, those that hold yet and those that can be shot down
	;now; and by zone how many parts have to go before it can be,
	;(shield-over), shield_overs, and each dome, (zone middle radius),
	;shield_domes, for what asks of them till the next frame
	(defq out (map (lambda (&ignore) (list :nil :nil)) vessels) owed (if (nempty? shield_sites) (shield-owed)))
	(setq shield_domes (list))
	;as they were while what one just fell held is counted twice, as fallen
	;and as with no shield, till the next (loose-clear)
	(if (= shield_fell 0) (setq shield_overs (map (lambda (&ignore) (if (. shields :up? (!)) (shield-over (!) owed) 0)) shield_sites)))
	(each (lambda (site over)
			(when (. shields :up? (!))
				(bind '(at (qw qx qy qz) dome) (shield-place (!)))
				(push shield_domes (list (!) (nums-add at (quat-vec3-rot (doubles qw qx qy qz) (doubles +double_0 (* dome +dome_up) +double_0))) (* dome (const (n2d 1.15)))))
				(defq both (elem-get out (elem-get site +site_home)) k (if (= over 0) 1 0))
				(elem-set both k (cat (ifn (elem-get both k) (floats)) (nums-convert (cat at (doubles dome qx qy qz qw)) (floats))))))
		shield_sites shield_overs)
	out)

(defun bolt-hit (at way seconds colour blasts)
	; (bolt-hit at way seconds colour blasts)
	;a bolt of a colour that meets what stands, or what is loose, flying
	;its way: its flash, and heard, (hit-heard); if it blasts, yours, what
	;it meets blasted at the face, (shot-lands), so a piece it hits is near
	;enough the middle of its blast to break; and sparks and shards of it
	;thrown off back the way it came, (sparks-throw). On a shield a few
	;sparks and no shards, and the flash is the shield's own colour
	(defq held (if blasts
		(shot-lands (nums-add at (nums-scale (vec-norm way) +flash_off)) +bolt_reach +bolt_harm +ripple_bolt seconds)
		(shield-at at)))
	(push flashes (list at seconds +spark_life +spark_bright (if held +shield_colour colour)))
	(hit-heard at held seconds)
	(sparks-throw sparks at seconds (if held 0 +hit_shards) (if held +held_streaks +hit_streaks) +double_1 (nums-scale (vec-norm way) +double_-1)))

(defun start-place ()
	; (start-place) -> doubles
	;where you start a battle, by the station, or with none back from the
	;ship in the middle, over it
	(bind '(up out over) (if (station?) (list +start_up +start_out +start_across) (list +alone_up +alone_out +alone_across)))
	(bind '(across side &ignore) station_frame)
	(nums-add (nums-add (nums-scale planet_way (neg up)) (nums-scale side out)) (nums-scale across over)))

(defun craft-loose (parts)
	; (craft-loose parts)
	;what came off a fighter, (. fighter :shed), loose, craft_n's
	(if (nempty? parts) (. loose :craft_loose parts)))

(defun craft-blown (fighter seconds)
	; (craft-blown fighter seconds)
	;a fighter blown up: its fire flung out, its flash, and heard
	(defq at (. fighter :at) pieces (list) vel (. (. (get :world fighter) :mover) :velocity (get :thing fighter)))
	(bind '(heard pan) (heard-at at +missile_heard))
	(push flashes (list at seconds +burst_life +burst_bright +missile_colour))
	(sfx-play (elem-get burst_sounds (n2i (* (rnd-unit) (n2d (length burst_sounds))))) :volume heard :pan pan)
	(times +craft_specks
		(defq way (rnd-way))
		(push pieces (particle-piece at (nums-add (nums-scale vel +double_1/2) (nums-scale way (* +flare_fast (rnd-unit)))) way +double_0
			(* +flare_size (+ +double_1/2 (rnd-unit))) seconds)))
	(. flare :add 0 seconds pieces)
	(. fighters :gone fighter))

(defun craft-hit (fighter at way seconds colour)
	; (craft-hit fighter at way seconds colour)
	;a fighter hit by a bolt of a colour flying a way: on its shield, or a
	;part off it, or all of it, (. fighter :hit)
	(bind '(what parts) (. fighter :hit at))
	(push flashes (list at seconds +spark_life +spark_bright colour))
	(hit-heard at (= what +struck_shield) seconds)
	(unless (= what +struck_shield)
		(sparks-throw sparks at seconds +hit_shards +hit_streaks +double_1 (nums-scale (vec-norm way) +double_-1))
		(craft-loose parts)
		(if (= what +struck_whole) (craft-blown fighter seconds))))

(defun craft-blast (at seconds)
	; (craft-blast at seconds)
	;a missile gone off by the fighters near it: each blown up, one with a
	;shield left losing all of that
	(each (lambda (fighter)
			(cond
				((> (get :shield fighter) 0) (def fighter :shield 0))
				(:t (craft-loose (. fighter :burst)) (craft-blown fighter seconds))))
		(. fighters :near at +craft_blown)))

(defun missile-off (at seconds &optional way)
	; (missile-off at seconds [way])
	;a missile gone off: its fire flung out, its flash, and heard; if it met
	;what stands, flying its way, its blast is at the face it met, as a
	;bolt's is, (bolt-hit), so what it hit is broken however big it is
	(defq blast_at (if way (nums-add at (nums-scale (vec-norm way) +flash_off)) at))
	(bind '(heard pan) (heard-at at +missile_heard))
	(push flashes (list at seconds +burst_life +burst_bright +missile_colour))
	(sfx-play boom_sound :volume heard :pan pan)
	(if (shot-lands blast_at +missile_reach +missile_harm +ripple_missile seconds) (hit-heard at :t seconds))
	(if fighters (craft-blast at seconds))
	(defq pieces (list))
	(times +flare_specks
		(defq way (rnd-way))
		(push pieces (particle-piece (nums-add at (nums-scale way (* +flare_out (rnd-unit))))
			(nums-scale way (* +flare_fast (rnd-unit))) way +double_0 (* +flare_size (+ +double_1/2 (rnd-unit))) seconds)))
	(. flare :add 0 seconds pieces))

(defun ring-pull-box ()
	; (ring-pull-box) -> (lo hi)
	;a section of the ring as the bomb is pulled by it, its box in the
	;frame of the spoke it stands on, which turns with it
	(defq frame (vessel-frame (spoke-place +hulls_frame (spoke-angle 0))) ps (list))
	(each (lambda (x) (each (lambda (y) (each (lambda (z)
			(push ps (frame-in (section-world (doubles x y z) +hulls_frame +double_0) frame)))
			(list +ring_half_wide (neg +ring_half_wide)))) (list +double_0 +section_high))) (list +double_0 (* +section_long +double_1/2) +section_long))
	(list (reduce (const nums-min) ps) (reduce (const nums-max) ps)))

(defun hole-pull-left (pull)
	; (hole-pull-left pull) -> pull
	;how hard a section pulls the bomb by how much of it stands, if it has
	;been hit
	(enum-bind +pull pull ship sect built parts)
	(when (if (= ship -1) (find sect ring_hit) (find ship wrecks_hit))
		(defq wreck (if (= ship -1) ring (elem-get wrecks ship)))
		(if (= parts 0) (elem-set pull +pull_parts (setq parts (max 1 (. wreck :parts sect)))))
		(elem-set pull +pull_big (* built (/ (n2d (. wreck :standing sect)) (n2d parts)))))
	pull)

(defun vessel-home (n)
	; (vessel-home n) -> ship
	;what vessel n is part of to the bomb: a ship itself, else the station, -1
	(if (< n (length fleet_ships)) n -1))

(defun hole-pulls ()
	; (hole-pulls) -> (pull ...)
	;what pulls the bomb, (hole-pull): each section of each ship and of
	;each of the station's vessels, and each of the ring's, its ship -1,
	;and those of what has come away, where they are now: never what is
	;loose, only a section, by what of it stands, (hole-pull-left)
	(defq out (list) boxes (map (lambda (&ignore) :nil) *designs*) spoke (find +ship_spoke vessels) box (ring-pull-box))
	(each (lambda (kind frame)
			(defq n (!))
			(unless (= n craft_n)
				(unless (elem-get boxes kind) (elem-set boxes kind (map (const section-box) ((elem-get (elem-get *designs* kind) +design_sections) kind))))
				(each (# (push out (hole-pull %0 frame n (!) (vessel-home n)))) (elem-get boxes kind))))
		vessels wreck_frames)
	(if (station?) (times +ring_sections (push out (hole-pull box (elem-get wreck_frames (+ spoke (!))) -1 (!)))))
	(each (lambda (isle)
			(defq n (get :n isle))
			(if (find n wrecks_hit)
				(each (# (if (> (. (elem-get wrecks n) :standing (!)) 0) (push out (hole-pull %0 (elem-get wreck_frames n) n (!) (vessel-home (get :ship isle))))))
					(elem-get boxes (vessel-kind n)))))
		isles)
	(map (const hole-pull-left) out))

(defun hole-pulls-move ()
	; (hole-pulls-move)
	;those of the station where they are now, as the ring turns
	(defq ships (length fleet_ships) fixed (length vessels) spoke (find +ship_spoke vessels))
	(each (lambda (pull)
			(defq n (elem-get pull +pull_ship))
			(if (= n -1) (setq n (+ spoke (elem-get pull +pull_sect))))
			(and (<= ships n) (< n fixed) (hole-pull-moved pull (elem-get wreck_frames n))))
		hole_pulls))

(defun bomb-lock (to)
	; (bomb-lock to)
	;the bomb given what it goes for, (. hole :locks), what is under the
	;sight at a place: on a shield, (shield-at), any, and it goes to nothing
	;there; else only what no shield is round, and if it is a ship's, only
	;of that ship, the very section if there is none of it whole, never one
	;by it that is shielded
	(defq far (nums-add eye (nums-scale (vec-norm (nums-sub to eye)) +sight_far))
		open (filter (# (not (pull-shielded? %0))) hole_pulls) near +double_5 under :nil)
	(cond
		((shield-at to) (. hole :locks hole_pulls eye far))
		(:t (each (lambda (pull)
					(enum-bind +pull pull ship sect)
					(when (/= ship -1)
						(bind '(lo hi) (elem-get (boxes-of (vessel-kind ship)) sect))
						(if (< (defq off (box-far (frame-in to (elem-get wreck_frames ship)) lo hi)) near) (setq near off under pull))))
				(filter (# (> (elem-get %0 +pull_big) +double_0)) open))
			(if under (setq open (filter (# (= (elem-get %0 +pull_ship) (elem-get under +pull_ship))) open)))
			(unless (. hole :locks open eye far)
				(if under (. hole :for under))))))

(defun bomb-charge (seconds)
	; (bomb-charge seconds)
	;asked for, the bomb begun if it has all its charge, heard as it
	;charges, and one that is out done with, going off where it is, long
	;gone by the time this one goes, (. hole :ends); and once it has, +bomb_wait, gone from under
	;the cockpit straight at what is under the sight then
	(when (and bomb_asked (not bomb_since) (>= bomb_charge +double_1))
		(if hole (. hole :ends))
		(setq bomb_since seconds hole_pulls (hole-pulls) hole_look 0)
		(sfx-play charge_sound))
	(setq bomb_asked :nil)
	(when bomb_since
		(setq bomb_charge (max +double_0 (- +double_1 (/ (- seconds bomb_since) +bomb_wait))))
		(when (= bomb_charge +double_0)
			(defq from (nums-sub eye (nums-scale (second (quat-axes turn)) +missile_down)))
			(hole-pulls-move)
			(defq to (sight-point))
			(setq bomb_since :nil hole_broke 0 crunch_next seconds hole (Hole from (shot-vel from to (fly-way) +hole_speed)))
			;at the first there is along the sight's line
			(bomb-lock to))))

(defun hole-bite (at reach seconds)
	; (hole-bite at reach seconds)
	;what of the ships, the ring and the fighters is by the bomb broken by
	;how far from it it is, so what is loose is few and big till it is near:
	;in its parts, as a bolt breaks it, only what is at its edge, by
	;+hole_skin; past that torn off whole, patches of the storeys, as far as
	;the bite reaches and a little more, then a storey, (. wreck :tear),
	;each torn finer as it comes, (. wreck :swallow). A ship's section that
	;far off is hit from then on, or its skin is met where it was torn
	(defq near (+ (get :size hole) +hole_skin) mid (* reach +hole_patches) far (* reach +hole_storeys))
	(each (# (. (elem-get wrecks %0) :shots near)) wrecks_hit)
	(wrecks-blast at near :t)
	(each (# (. (elem-get wrecks %0) :shots +bolt_reach)) wrecks_hit)
	(. ring :shots near)
	(ring-blast at near)
	(. ring :shots +bolt_reach)
	(each (lambda (n)
			(defq wreck (elem-get wrecks n) p (frame-in at (elem-get wreck_frames n)))
			(if (< n (length vessels)) (each (# (unless (vessel-shielded? n %0) (section-open n %0))) (. wreck :reached p far)))
			(. wreck :tear p near mid far +hole_slabs))
		wrecks_hit)
	(loose-take)
	(if (nempty? ring_hit) (. ring :tear (section-frame at station_frame (* seconds_now +ring_turn)) near mid far +hole_slabs))
	(if fighters (craft-blast at seconds)))

(defun hole-crush (at)
	; (hole-crush at)
	;what is left of the sections the bomb has gone through for the last
	;time, hole_crush, each as it pulled it, falling in to it, a few parts
	;a frame, (. wreck :crush)
	(setq hole_crush (filter (lambda (pull)
			(enum-bind +pull pull ship sect)
			(defq fixed (length vessels) wreck (cond
				((= ship -1) (ring-open sect) ring)
				((< ship fixed) (ship-attacked ship) (section-open ship sect) (wreck-hit ship))
				((elem-get wrecks ship))))
			(when (defq parts (. wreck :crush sect (if (= ship -1) (section-frame at station_frame (* seconds_now +ring_turn)) (frame-in at (elem-get wreck_frames ship)))
					+crush_fast +crush_few +crush_room))
				(. hole :eaten parts)
				:t))
		hole_crush))
	(loose-take))

(defun hole-crunch (at seconds)
	; (hole-crunch at seconds)
	;what the bomb has broken and eaten since it was last heard, there at a
	;place, as crunches, +crunch_files
	(when (and (>= hole_broke +crunch_parts) (>= seconds crunch_next) (nempty? crunch_sounds))
		(bind '(heard pan) (heard-at at +crunch_heard))
		(defq loud (* heard (+ +crunch_soft (* (- +crunch_loud +crunch_soft) (min +double_1 (/ (n2d hole_broke) +crunch_full))))))
		(times 2 (sfx-play (elem-get crunch_sounds (random (length crunch_sounds)))
			:volume loud :pan pan :pitch (rnd-between +crunch_low +crunch_high) :delay (* (n2d (!)) (rnd-unit) +crunch_least)))
		(setq hole_broke 0 crunch_next (+ seconds (rnd-between +crunch_least +crunch_most)))))

(defun shield-by (at far)
	; (shield-by at far) -> :nil | (n out)
	;the vessel, or the part come away from one, whose shield a place is
	;within so far of, and the way out of it, in the world
	(cond
		((and (defq skin (. hulls :skin_at (quat-vec3-rot station_back at) far (* seconds_now +ring_turn)))
				(if (= (first skin) -1) (ring-shielded? (second skin)) (vessel-shielded? (first skin) (second skin))))
			(bind '(n k out) skin)
			(list (if (= n -1) (+ (find +ship_spoke vessels) k) n) (quat-vec3-rot (quat-conj station_back) out)))
		;a part come away has no skin, but the boxes of its sections
		((some (lambda (isle)
				(defq n (get :n isle) frame (elem-get wreck_frames n))
				(when (find n wrecks_hit)
					(bind '(k off) (section-near n (defq p (frame-in at frame))))
					(when (and (< off far) (vessel-shielded? n k))
						(bind '(lo hi) (elem-get (boxes-of (vessel-kind n)) k))
						(list n (quat-vec3-rot (second frame) (box-out p lo hi))))))
			isles))))

(defun hole-thrown (at seconds)
	; (hole-thrown at seconds)
	;the bomb thrown back off a shield it meets, (shield-by),
	;(shield-throws), on its way through or past what is open by it, a
	;ripple there; not if what it goes for is in one, when it goes to
	;nothing on it, (hole-step)
	(when (and (defq pull (get :pull hole)) (not (pull-shielded? pull)) (defq by (shield-by at (+ (get :size hole) +shield_touch))))
		(bind '(n out) by)
		(defq vel (get :vel hole) now (shield-throws vel out))
		(def hole :vel now)
		(when (and (nql now vel) (>= (abs (- seconds shield_rang)) +shield_rings))
			(setq shield_rang seconds)
			(ripple-new n at +ripple_missile seconds))))

(defun hole-step (dt seconds)
	; (hole-step dt seconds)
	;the bomb that is out moved on, (. hole :step), biting where it is, and
	;all that is loose drawn in, (. wreck :swallow), and thrown back off the
	;station's spindle and hub, (station-throws), and off a shield,
	;(hole-thrown); how much is left of
	;two of the sections that pull it looked at; and gone off once it has
	;burnt away
	(times 2
		(hole-pull-left (elem-get hole_pulls (setq hole_look (% (inc hole_look) (length hole_pulls))))))
	(hole-pulls-move)
	(defq state (. hole :step dt (filter (# (or (eql %0 (get :pull hole)) (not (pull-shielded? %0)))) hole_pulls)) at (get :at hole)
		;how near what comes is torn into its leaves
		torn (* (get :size hole) +hole_torn)
		;what is loose near it, as it was last drawn in
		near (reduce (# (+ %0 (get :drawn (elem-get wrecks %1)))) wrecks_hit (if (nempty? ring_hit) (get :drawn ring) 0)))
	(if (elem-get world +world_stalk) (def hole :vel (station-throws at (get :vel hole) (get :size hole) (third station_frame))))
	(hole-thrown at seconds)
	(when (eql state :bites)
		(defq was (length (get :moving loose)))
		(hole-bite at (. (. hole :bit near) :reach) seconds)
		(setq hole_broke (+ hole_broke (max 0 (- (length (get :moving loose)) was)))))
	(if (defq pull (. hole :spent)) (push hole_crush pull))
	(hole-crush at)
	(. hole :eaten (defq gone (reduce (# (+ %0 (. (elem-get wrecks %1) :swallow (frame-in at (elem-get wreck_frames %1)) (get :size hole)
		+hole_far +hole_draw dt torn))) wrecks_hit
		;and of the ring's, in its own frame
		(if (nempty? ring_hit) (. ring :draw_in (section-frame at station_frame (* seconds_now +ring_turn)) (get :size hole) +hole_far +hole_draw dt :nil torn) 0))))
	(setq hole_broke (+ hole_broke gone))
	(hole-crunch at seconds)
	;what fizzes off it, off its edge as it is seen, none over its face
	(defq fizz (list) heat (. hole :heat) to (vec-norm (nums-sub at eye)))
	(times +hole_fizz
		(defq way (rnd-way) way (vec-norm (nums-sub way (nums-scale to (nums-dot way to)))))
		(push fizz (particle-piece (nums-add at (nums-scale way (get :size hole))) (nums-add (get :vel hole) (nums-scale way (* +flare_fast (+ +double_1 heat) (rnd-unit))))
			way +double_0 (* +trail_size (+ +double_1/2 (rnd-unit))) seconds)))
	(. trail :add 0 seconds fizz)
	;a shield met: it goes to nothing on it, one wide ripple, and no harm
	(defq pull (get :pull hole) met (if pull (list pull) hole_pulls) met (filter (const pull-shielded?) met))
	(cond
		((and (nempty? met) (or (. hole :within met (get :size hole))
				(and pull (. hulls :near (quat-vec3-rot station_back at) (+ (get :size hole) +shield_out) (* seconds_now +ring_turn)))))
			(defq ship (elem-get (first met) +pull_ship))
			(if (/= ship -1) (ship-attacked ship))
			(ripple-new (if (= ship -1) (+ (find +ship_spoke vessels) (elem-get (first met) +pull_sect)) ship) at +ripple_bomb seconds)
			(push flashes (list at seconds +burst_life +burst_bright +shield_colour))
			(bind '(heard pan) (heard-at at +missile_heard))
			(sfx-play hit_sound :volume heard :pitch +double_1/2 :pan pan)
			(setq hole :nil hole_crush (list)))
		((eql state :gone)
			(missile-off at seconds)
			(setq hole :nil hole_crush (list)))))

(defun shots-bend (dt seconds)
	; (shots-bend dt seconds)
	;the shots by the bomb that is out turned toward it, (. hole :bend), each
	;as if it had come straight the way it now goes, and those in it gone
	(defq bent (lambda (shots)
		(filter (lambda (shot)
				(bind '(from vel born &ignore) shot)
				(defq t (- seconds born) at (nums-add from (nums-scale vel t)) now (. hole :bend at vel dt))
				(cond
					((not now))
					((eql now :in) :nil)
					(:t (elem-set shot 0 (nums-sub at (nums-scale now t))) (elem-set shot 1 now) :t)))
			shots)))
	(setq bolts (bent bolts) foe_bolts (bent foe_bolts) missiles (bent missiles)))

(defun hole-lens ()
	; (hole-lens) -> doubles
	;the bomb as the sky's shader has it, hole_bend.shader: the way to it
	;and how wide its ring is seen, 0 with none out
	(if hole
		(progn (defq to (nums-sub (get :at hole) eye) far (max +double_1 (vec-length to)))
			(cat (nums-scale to (/ +double_1 far)) (doubles (min +double_1/2 (/ (* +hole_ring (get :size hole)) far)))))
		+hole_none))

(defun hole-draws (view pixel seconds &optional over)
	; (hole-draws view pixel seconds [over]) -> draws
	;the bomb that is out, hole.shader, a square facing the eye, no smaller
	;than +hole_pixels across; or over the frame bent round it, hidden by
	;what is in front, hole_over.shader
	(if hole
		(progn (defq at (get :at hole) wide (max (get :size hole) (* (vec-dist at eye) pixel +hole_pixels +double_1/2)) half (* wide +hole_half))
			(bind '(right up back) (quat-axes turn))
			(defq to (vec-norm (nums-sub at eye)) side (vec-norm (vec-cross-3d to up)) over (vec-cross-3d side to))
			(list (list +mesh_glow (list (list 'model (mat4x4-axes (nums-scale side half) (nums-scale to half) (nums-scale over (* half +double_2)) (nums-add at (nums-scale over half)))) (list 'lens view))
				(cat (if over (list (list 'frame_pixels (doubles (n2d (first size)) (n2d (second size))))) '()) (list (list 'half +hole_half) (list 'heat (. hole :heat)) (list 'clock (- seconds (* +thousand (floor (/ seconds +thousand))))) (list 'bent +hole_ring)))
				(if over '("p front") '()) (if over +hole_over_files +hole_files))))
		'()))

(defun craft-from (wing)
	; (craft-from wing) -> :nil | (at way up speed)
	;where the next of a squadron comes from: the enemy's out of a bay of
	;a carrier, or from over a ship if there is none, yours by where you
	;start, away from the station
	(cond
		((= (elem-get (elem-get +wings wing) +wing_side) +side_ours)
			(bind '(across side &ignore) station_frame)
			(list (nums-add (start-place) (nums-add (nums-scale side (* +wing_apart (rnd-between +double_-3 +double_-1))) (nums-scale across (* +wing_apart (rnd-between +double_-3 +double_3)))))
				(nums-scale side +double_-1) (third station_frame) +bay_speed))
		((defq n (find +ship_carrier fleet_ships))
			(bind '(at way) (elem-get *carrier_bays* (n2i (* (rnd-unit) (n2d (length *carrier_bays*))))))
			(defq frame (elem-get wreck_frames n))
			(list (frame-out (nums-add at (nums-scale way +bay_clear)) frame) (quat-vec3-rot (second frame) way)
				(quat-vec3-rot (second frame) (const (doubles +double_0 +double_1 +double_0))) +bay_speed))
		(:t ;no carrier, from over the first ship that stands off
			(bind '(at turn) (elem-get fleet_at (first fleet)))
			(enum-bind +design (elem-get *designs* (elem-get fleet_ships (first fleet))) mid reach)
			(defq up (quat-vec3-rot turn +battery_y) way (quat-vec3-rot turn +battery_ahead))
			(list (nums-add (nums-add at (quat-vec3-rot turn mid)) (nums-add (nums-scale up (+ (* reach +double_1/2) (* +wing_apart (rnd-unit))))
					(nums-scale way (* +wing_apart (rnd-between +double_-3 +double_3)))))
				way up +bay_speed))))

(defun fighters-new ()
	; (fighters-new)
	;no fighters yet but your own squadron, by where you start, the
	;enemy's to come
	(setq fighters (Fighters) craft_insts (list) flyby_next +double_0)
	(each (lambda ((& & & count &ignore))
			(defq wing (!))
			(if (= (elem-get (elem-get +wings wing) +wing_side) +side_ours)
				(times count (progn (bind (quote (at way up speed)) (craft-from wing)) (. fighters :launch wing at way up speed seconds_now)))))
		+wings))

(defun fighters-step (dt seconds)
	; (fighters-step dt seconds)
	;the fighters flown on, those lost made up, their bolts, yours yellow
	;and theirs green, heard; the smoke of one that has been hit; one heard
	;as it passes; and their instances as they are now
	(. fighters :squadrons seconds craft-from)
	(each (lambda ((from vel fighter))
			(defq side (get :side fighter))
			(push foe_bolts (list from vel seconds +craft_bolt (if (= side +side_ours) +mates_colour +raiders_colour) side +double_0 :nil))
			(bind '(heard pan) (heard-at from +foe_heard))
			(sfx-play foe_sound :volume (* heard +foe_loud +double_1/2) :pan pan))
		(. fighters :step dt seconds eye (fly-way) loose-near))
	;knocked by the big pieces adrift
	(defq mover (. (get :world fighters) :mover))
	(each (lambda (fighter)
			(when (defq got (loose-bump (. fighter :at) (. mover :velocity (get :thing fighter))))
				(. fighter :knocked (first got) (second got))))
		(get :all fighters))
	(defq puffs (list) near :nil)
	(each (lambda (fighter)
			(defq at (. fighter :at) far (vec-dist at eye))
			(if (or (not near) (< far (first near))) (setq near (list far at)))
			(and (> (get :hits fighter) 0) (= (% (+ frames (!)) +smoke_every) 0)
				(push puffs (particle-piece at +no_pull (rnd-way) +double_0 (* +smoke_size (+ +double_1/2 (rnd-unit))) seconds))))
		(get :all fighters))
	(if (nempty? puffs) (. debris :add 0 seconds puffs))
	(when (and near (< (first near) +flyby_near) (>= seconds flyby_next))
		(setq flyby_next (+ seconds +flyby_apart))
		(bind '(heard pan) (heard-at (second near) +foe_heard))
		(sfx-play (elem-get flyby_sounds (n2i (* (rnd-unit) (n2d (length flyby_sounds))))) :volume (* heard +flyby_loud) :pan pan))
	(setq craft_insts (. fighters :insts)))

(defun fighters-draws (vvals pvals pics files)
	; (fighters-draws vvals pvals pics files) -> draws
	;the fighters as last flown, a draw a shape
	(defq vals (cat vvals (list (list 'model craft_model))))
	(map (lambda ((key insts)) (list (list (+ +mesh_hull (find key +hull_keys)) insts) vals pvals pics files)) craft_insts))

(defun shots-fly (seconds dt)
	; (shots-fly seconds dt)
	;the bolts gone once they have flown +bolt_life, the batteries' once
	;they have flown +foe_life, or met your shield, or the station clear of
	;their ship; the missiles flown on,
	;straight, each leaving its trail behind its tail, (arc-trail), and
	;going off once it has flown +missile_life; each going off where it
	;first meets the station, (station-hit); the flashes gone once they
	;have died away
	(setq bolts (filter (lambda ((from vel born))
				(defq t (- seconds born))
				(cond
					((>= t +bolt_life) :nil)
					((defq met (shot-met (nums-add from (nums-scale vel (max +double_0 (- t dt)))) (nums-add from (nums-scale vel t)) +side_ours))
						(bind '(at fighter) met)
						(if fighter (craft-hit fighter at vel seconds +bolt_colour) (bolt-hit at vel seconds +bolt_colour :t)) :nil)
					(:t)))
			bolts)
		foe_bolts (filter (lambda (shot)
				(bind '(from vel born & colour side &ignore) shot)
				(defq t (- seconds born) clear_at (if side +double_0 +foe_clear) was (nums-add from (nums-scale vel (max clear_at (- t dt)))) to (nums-add from (nums-scale vel t)))
				(cond
					((>= t (if side +craft_bolt_life +foe_life)) :nil)
					((< t clear_at))
					;on your shield, so far round you, from the way it came
					((and (nql side +side_ours) (< (vec-dist-to-line eye was to) +fighter_shield))
						(push flashes (list (nums-add eye (nums-scale (vec-norm (nums-sub was eye)) +fighter_shield)) seconds +spark_life
							+spark_bright colour))
						(hit-heard eye :t seconds +own_loud) :nil)
					((and side (defq met (craft-met was to side)))
						(bind '(at fighter) met)
						(craft-hit fighter at vel seconds colour) :nil)
					((defq at (show-look shot t)) (bolt-hit at vel seconds colour :nil) :nil)
					(:t)))
			foe_bolts)
		flashes (filter (# (< (- seconds (elem-get %0 +flash_born)) (elem-get %0 +flash_life))) flashes)
		missiles (filter (lambda (m)
				(bind '(from vel born trail_gone) m)
				(defq t (- seconds born))
				(cond
					((>= t +missile_life)
						(missile-off (arc-at from vel :nil +missile_life) seconds)
						:nil)
					((defq met (shot-met (arc-at from vel :nil (max +double_0 (- t dt))) (arc-at from vel :nil t) +side_ours))
						(missile-off (first met) seconds (unless (second met) vel))
						:nil)
					(:t (defq puffs (list))
						(elem-set m +missile_trail (arc-trail puffs from vel :nil t dt trail_gone seconds +missile_long +trail_apart +trail_specks +trail_size))
						(if (nempty? puffs) (. trail :add 0 seconds puffs))
						:t)))
			missiles)))

(defun shots-now (eye pixel seconds)
	; (shots-now eye pixel seconds) -> ((mesh at way wide long colour [angle tip]) ...)
	;the bolts and missiles in flight as (bolt-draw) takes them, a bolt
	;white hot at its head, no longer than it has come, a missile at its
	;motor, spinning, and the batteries' bolts, red, as wide as their
	;guns', (guns-step)
	(cat (map (lambda ((from vel born))
				(defq at (arc-at from vel :nil (- seconds born)))
				(list +mesh_bolt at (vec-norm vel) (max +bolt_wide (* (vec-dist at eye) pixel +bolt_pixels))
					(max +double_1/10 (min +bolt_long (vec-dist at from))) +bolt_colour))
			bolts)
		(map (lambda ((from vel born &ignore))
				(defq t (- seconds born))
				(list +mesh_missile (arc-at from vel :nil t) (vec-norm vel) +missile_wide +missile_long +missile_colour
					(* t +missile_spin) +double_-1))
			missiles)
		(map (lambda ((from vel born size colour &ignore))
				(defq at (nums-add from (nums-scale vel (- seconds born))))
				(list +mesh_bolt at (vec-norm vel) (max size (* (vec-dist at eye) pixel +foe_pixels))
					(max +double_1/10 (min +foe_long (vec-dist at from))) colour))
			foe_bolts)))

(defun shots-draws (view eye shots)
	; (shots-draws view eye shots) -> (draws going coming)
	;the shots of (shots-now), and the glow about each, (bolt-glow), seen
	;through, so drawn after, those going away from the eye drawn before the
	;trails, which are then nearer, and those coming toward it after,
	;(bolt-coming?)
	(defq draws (list) going (list) coming (list))
	(each (lambda ((mesh at way wide long colour &optional angle tip))
			(push draws (bolt-draw mesh view eye at way wide long colour +bolt_reversed_files angle tip))
			(push (if (bolt-coming? eye at way) coming going)
				(bolt-glow +mesh_glow view eye at way wide long colour +glow_reversed_files)))
		shots)
	(list draws going coming))

(defun shots-mask (lens eye way reach shots)
	; (shots-mask lens eye way reach shots) -> draws
	;where the shots are seen, those within reach, of how far off they are,
	;of the line from the eye along the unit way, for the map (front-draws)
	;is of: +shot_mask as wide as they are, for some of their glow,
	;hole_shot.shader
	(defq out (list))
	(each (lambda ((mesh at along wide long colour &optional angle tip))
			(defq to (nums-sub at eye) deep (nums-dot to way))
			(when (and (> deep +double_0) (< (vec-length (nums-sub to (nums-scale way deep))) (+ long (* reach deep))))
				(bind '(mesh vvals &ignore) (bolt-draw mesh lens eye at along (* wide +shot_mask) long colour :nil angle tip))
				(push out (list mesh vvals '() '() +hole_shot_files))))
		shots)
	out)

(defun engine-burn (seconds)
	; (engine-burn seconds) -> double
	;how hard a ship's engines burn now, idling, flickering
	(* +engine_idle (+ +double_1 (* +engine_flicker (+ (sin (* seconds (const (n2d 19))))
		(* +double_1/2 (sin (* seconds (const (n2d 47))))))))))

(defun engine-glows (view eye seconds)
	; (engine-glows view eye seconds) -> draws
	;the plume of glow out of each of the ships' engines' bells that is
	;there yet, as
	;long and wide as they burn, glows one in another from the mouth, each
	;longer and narrower, so it is brightest and widest there and fades
	;thinner aft, (bolt-glow); a ship that slows as it leaves its berth
	;burns them hard, its mooring
	(defq idle (engine-burn seconds) out (list))
	(each (lambda ((at turn) ship wreck moor)
			(defq burn (if moor (+ idle (* (- +double_1 idle) (get :burn moor))) idle)
				long (+ +plume_least (* +plume_more burn burn)) wide (* +bell_mouth +plume_wide (+ +double_1/2 burn)) way (quat-vec3-rot turn (const (doubles +double_0 +double_0 +double_1))))
			(each (lambda ((mouth size) (d p))
					(when (or (not wreck) (. wreck :there? d p))
						(defq from (nums-add at (quat-vec3-rot turn mouth)))
						(times +plume_glows
							(defq k (n2d (inc (!))) far (* long size (/ k (const (n2d +plume_glows)))))
							(push out (bolt-glow +mesh_glow view eye (nums-add from (nums-scale way far)) way
								(* wide size (- +double_1 (* +plume_narrower (n2d (!))))) far +plume_colour +glow_reversed_files +plume_bright)))))
				((elem-get (elem-get *designs* ship) +design_mouths)) (elem-get mouth_feet ship)))
		fleet_at fleet_ships (slice wrecks 0 (length fleet_ships)) moorings)
	out)

(defun shots-lights (seconds)
	; (shots-lights seconds) -> ((name val) ...)
	;the light of the shots, lib/gpu/lights.inc: the nearest bolts, missiles
	;at their motors and flashes, dying away, eight of them in all
	(defq near (lambda (lights) (lights-near lights (min 4 (length lights)))))
	(lights-vals (lights-near (cat
		(near (map (lambda ((from vel born))
			(light-of eye (arc-at from vel :nil (- seconds born)) +bolt_bright +bolt_colour)) bolts))
		(near (map (lambda ((from vel born &ignore))
			(light-of eye (nums-sub (arc-at from vel :nil (- seconds born)) (nums-scale (vec-norm vel) +missile_long))
				+missile_bright +missile_colour)) missiles))
		(near (map (lambda ((at born life bright colour))
			(light-of eye at (* bright (- +double_1 (/ (- seconds born) life))) colour)) flashes))
		(if hole (list (light-of eye (get :at hole) +hole_bright +hole_light)) '())) 8)))

(defun day-now (seconds)
	; (day-now seconds)
	;the time as it is, so many seconds on from where it started, and the
	;way to the sun of it
	(setq sun_way (quat-vec3-rot (quat-axis-angle sun_axis (* +double_2pi (. day :tick seconds))) sun_at))
	;the station's two wings, if there is one, turned to it
	(and hulls (station?) (each (# (. hulls :moved (+ (- (length vessels) 2) (!)) %0)) (solar-places +hulls_frame))))

(defun planet-face-vals ()
	; (planet-face-vals) -> ((name val) ...)
	;the planet's face as a shader has it, the sky's and the stalk's that
	;mirrors it: its pole, and the way out at its longitude 0, turned as far
	;as the time has turned it, the clock of its weather, 0 to 1, its
	;storms, and the sizes of its maps and the sky's
	(defq base (vec-norm (vec-cross-3d pole planet_way)) clock (* (. day :at) +cloud_cycles))
	(list (list 'pole pole) (list 'cloud_clock (- clock (floor clock))) (first storm_vals) (second storm_vals) (third storm_vals)
		(list 'meridian (quat-vec3-rot (quat-axis-angle pole (+ meridian_at (* +double_2pi +planet_turns (. day :at)))) base))
		(list 'air_blue (elem-get world +world_air_high)) (list 'air_red (elem-get world +world_air_low))
		(list 'sky_pixels sky_pixels) (list 'planet_pixels planet_pixels) (list 'cloud_pixels cloud_pixels)))

(defun planet-vals ()
	; (planet-vals) -> ((name val) ...)
	;the planet as the sky shader has it: its middle from the eye in its
	;radii, and its face, (planet-face-vals); and its beanstalk, from the
	;station's top down to the ground, how wide, how wide a pixel is at a
	;distance of 1, the clock of its lights, the elevator's, seconds,
	;how fast a climber gets faster and slower at each end, the stretch of
	;it its mesh draws, and its timetable, ./lift.inc, in radii
	(defq to_radii (/ +double_1 +planet_radius))
	(cat (list (list 'planet (nums-sub (nums-scale planet_way planet_far) (nums-scale eye to_radii)))
		(list 'stalk_at (nums-scale eye (neg to_radii))) (list 'stalk_way (nums-scale planet_way +double_-1))
		(list 'stalk_span (doubles (- +double_1 planet_far) (* +spindle_half to_radii)))
		(list 'stalk_size (doubles (* (stalk-wide) to_radii) (/ (* +double_2 +spread_y) (n2d (second size)))))
		(list 'stalk_clock (if (> (fleet-lifts fleet) 0) (get :clock (lift-of (dec (length fleet_ships)))) seconds_now))
		(list 'stalk_move (doubles (* +climber_ground to_radii) (* +lift_slow to_radii)))
		(list 'stalk_lifts (doubles (* (neg +lift_dock) to_radii) +lift_apart +lift_stay (* +lift_sight to_radii)))
		(list 'stalk_hole (nums-scale (apply (const doubles) (stalk-reach)) to_radii))
		(list 'ring_pixel (/ (* +double_2 +spread_y) (n2d (second size)))))
		(map (const list) '(ring ring_light ring_dark) (ifn (elem-get world +world_rings) *rings_none*))
		(planet-face-vals)))



(defun ship-lens (n)
	; (ship-lens n) -> (lens size deep)
	;ship n's own sun's map as it is now, its view, (sun-lens), and how
	;wide and deep it is, about its middle
	(bind '(at turn) (elem-get fleet_at n))
	(enum-bind +design (elem-get *designs* (elem-get fleet_ships n)) mid reach)
	(defq size (* reach +ship_more))
	(list (sun-lens (nums-add at (quat-vec3-rot turn mid)) sun_way size size :nil) size size))

(defun lift-in? (n)
	; (lift-in? n) -> :t | :nil
	;is vessel n a car of the elevator that is in the station, out of sight,
	;or further down the stalk than one is drawn
	(and (defq lift (lift-of n)) (find (get :state lift) '(:riding :waiting :gone))
		(not (< +double_0 (get :below lift) +lift_sight))))

(defun ship-maps (sides far)
	; (ship-maps sides far) -> (n ...)
	;the ships whose own sun's maps are to be drawn this frame, each one's
	;of ship_maps made as it is now: of those in view, its sides,
	;(view-sides), the ones near, on their way out or just come into it,
	;and one of the rest in turn, if far; the others are read as they were last
	;drawn. One not in view has its let go of, but for what it is read by
	(defq ships (length fleet_ships) draw (list) wait (list))
	(while (< (length ship_maps) ships) (push ship_maps (list :nil :nil)))
	(times ships
		(defq n (!) kept (elem-get ship_maps n))
		(bind '(at turn) (elem-get fleet_at n))
		(enum-bind +design (elem-get *designs* (elem-get fleet_ships n)) mid reach)
		(defq to (nums-sub (nums-add at (quat-vec3-rot turn mid)) eye) round (* reach +ship_round))
		(cond
			((or (lift-in? n) (notevery (# (> (nums-dot %0 to) (neg round))) sides)) (elem-set kept 1 :nil))
			;a car going straight along the stalk takes its map with it
			((and (second kept) (lift-of n) (ship-leaving? n) (not (find n wrecks_hit)))
				(elem-set kept 0 (ship-lens n))
				(push wait n))
			((or (not (second kept)) (ship-under-way? n) (< (- (vec-length to) round) +ship_near)) (push draw n))
			(:t (push wait n))))
	(when (and far (nempty? wait))
		(setq ship_turn (ifn (some (# (if (> %0 ship_turn) %0)) wait) (first wait)))
		(push draw ship_turn))
	(each (# (elem-set ship_maps %0 (list (ship-lens %0) :t))) draw)
	(each (# (unless (first %0) (elem-set %0 0 (ship-lens (!))))) ship_maps)
	draw)

(defun sun-vals (texels size deep &optional close)
	; (sun-vals texels size deep [close]) -> ((name val) ...)
	;the inputs of a pixel shader that reads a sun's map, so many pixels
	;across, so wide and deep, (sun-lit), or the close map, close
	(defq bias (/ size (* (n2d texels) deep)))
	(if close
		(list (list 'close_texels (n2d texels)) (list 'close_bias bias))
		(list (list 'sun_texels (n2d texels)) (list 'sun_bias bias))))

(defun sun-push (texels size &optional close)
	; (sun-push texels size [close]) -> (name val)
	;how far out from a face a place is looked up in a sun's map, so many
	;pixels across, so wide, +sun_push of its pixels, or in the close map,
	;close
	(list (if close 'close_push 'sun_push) (/ (* +sun_push size) (n2d texels))))

(defun guns-draws (insts vvals pvals pics files)
	; (guns-draws insts vvals pvals pics files) -> draws
	;a ship's batteries' houses and guns as last posed, insts of
	;guns_insts, (guns-step), a draw of each of (turret-meshes) of all
	;their instances
	(defq out (list))
	(each (lambda (inst)
			(if inst (push out (list (list (+ +mesh_battery (!)) inst) vvals
				pvals pics files))))
		insts)
	out)

(defun guns-put (host gun table)
	; (guns-put host gun table)
	;the battery of row gun of a host's table, *hosts*, the ways it may
	;face its table, (battery-table), put on everything of the host,
	;vessels, each its own, (battery-twin)
	(defq b (battery-of (elem-get (elem-get (elem-get *hosts* host) +host_guns) gun) table))
	(each (lambda (guns at) (if (= at host) (elem-set guns gun (battery-twin b)))) armed_guns vessels))

(defun guns-come (host gun table)
	; (guns-come host gun table)
	;a battery's table, the farm's answer, put in place, and kept,
	;gun_tables, for the fleet of the next battle
	(push gun_tables (list host gun table))
	(guns-put host gun table))

(defun guns-new ()
	; (guns-new)
	;the batteries of everything armed, vessels, those whose tables have
	;come, the rest :nil till theirs do, (guns-come)
	(setq armed_guns (map (lambda (host) (map (const (lambda (&ignore) :nil)) (elem-get (elem-get *hosts* host) +host_guns))) vessels))
	(each (lambda (row) (apply (const guns-put) row)) gun_tables))

(defun guns-step (dt seconds)
	; (guns-step dt seconds)
	;the batteries of everything armed, vessels, each turned toward
	;its aim, scanning or tracking the fighter, (battery-step), its host
	;where it is now, (vessel-places), its shots by you, in
	;front of you the way you look, Armour's foes'; one firing, whatever
	;is in the way, the station or a ship, hit as it is, a bolt out of each
	;muzzle, a ship's red, the station's green, heard; and each host's
	;instances as posed, (battery-insts), those shot off, turrets_off, none
	;of it, live in its wreck, wreck_frames where that is now; and its
	;shield's generator, (shield-insts)
	(defq places (setq host_places (vessel-places station_frame (* seconds_now +ring_turn))) looks (nums-scale (third (quat-axes turn)) +double_-1) going (fly-way) ships (length fleet_ships))
	(setq wreck_frames (cat (vessel-frames places) (map (# (. %0 :frame)) isles)))
	(each (lambda ((at host) guns off)
			(defq own (!) colour (if (< own ships) +foe_colour +station_colour))
			(each (lambda (b)
				(when (and b (not (find (!) off)))
					(battery-step b at host dt seconds eye looks going +foe_speed)
					(when (elem-get b +battery_firing)
						(defq muzzles (battery-muzzles b at host) wide (battery-bolt b))
						(each (lambda ((from way)) (push foe_bolts (list from (nums-scale way +foe_speed) seconds wide colour :nil +foe_clear :nil))) muzzles)
						(bind '(heard pan) (heard-at (first (first muzzles)) +foe_heard))
						(if foe_sound (sfx-play foe_sound :volume (* heard +foe_loud) :pan pan)))))
				guns))
		places armed_guns turrets_off)
	(setq guns_insts (map (lambda (guns (at host) off dome)
			(cat (battery-insts (if (empty? off) guns (map (# (if (find (!) off) :nil %0)) guns)) at host) dome))
		armed_guns places turrets_off (shield-insts))))

(defun vessel-draws (n vvals pvals pics files turret_files vessel_seen)
	; (vessel-draws n vvals pvals pics files turret_files seen) -> (draws turret_draws)
	;vessel n as it is now: its wreck, (. hull :hull_draws), or if it has
	;none yet its design's look where it is, (mould-look); only what of it
	;(seen lo hi) says is seen, a box in the vessel's frame, and what has
	;come loose of it, (loose-take); and those of its turrets, by their own
	;shaders, apart
	(defq wreck (elem-get wrecks n) vals (cat vvals (list (list 'model (frame-model (elem-get wreck_frames n)))))
		box (elem-get (vessel-design n) +design_box))
	(defq draws (cond
		(wreck (. wreck :hull_draws vals pvals pics files turret_files vessel_seen))
		((vessel_seen (first box) (second box))
			(list (map (# (list %0 vals pvals pics files)) (second (elem-get moulds (elem-get vessels n)))) '()))
		(:t (list '() '()))))
	(if (and loose (. (get :batches_from loose) :find n))
		(map (const cat) draws (. loose :hull_draws (cat vvals (list (list 'model craft_model))) pvals pics files turret_files vessel_seen n))
		draws))

(defun vessel-viewed (n vvals pvals pics)
	; (vessel-viewed n vvals pvals pics) -> (draws turret_draws)
	;vessel n for the view, (vessel-draws), what of it is in it, by the
	;view's sides, view_sides, and the eye, brought into the vessel's frame
	(defq frame (elem-get wreck_frames n) back (quat-conj (second frame)) own_eye (frame-in eye frame)
		own_sides (map (# (quat-vec3-rot back %0)) view_sides))
	(vessel-draws n vvals pvals pics +hull_files +turret_files (# (view-box? own_sides own_eye %0 %1))))

(defun vessels-together (all)
	; (vessels-together ((draws turret_draws) ...)) -> draws
	;the draws of many vessels, (vessel-draws), all by the hulls' shaders
	;then all by the turrets'; none of none
	(if (empty? all) '()
		(cat (apply (const cat) (map (const first) all)) (apply (const cat) (map (const second) all)))))

(defun station-vessels (vvals paints pics)
	; (station-vessels vvals paints pics) -> draws
	;the station's own vessels, painted or not, by its list of (paint-vals),
	;and what has come away from any of them
	(defq ships (length fleet_ships))
	(vessels-together (cat
		(map! (lambda (kind)
				(vessel-viewed (!) vvals (elem-get paints (if (elem-get (elem-get *designs* kind) +design_white) 1 0)) pics))
			(list vessels) ships -1)
		(map (# (vessel-viewed (get :n %0) vvals (first paints) pics))
			(filter (# (and (>= (get :ship %0) ships) (find (get :n %0) wrecks_hit))) isles)))))

(defun station-insts ()
	; (station-insts) -> insts
	;the station's batteries' instances as last posed, all its hosts' of
	;guns_insts after the ships', one floats for each of (turret-meshes),
	;or :nil if none
	(defq hosts (slice guns_insts (length fleet_ships) -1) out (list))
	(times (const (+ +battery_meshes +shield_meshes))
		(defq k (!) all (list))
		(each (lambda (insts) (if (defq one (elem-get insts k)) (push all one))) hosts)
		(push out (if (nempty? all) (apply (const cat) all))))
	out)

(defun ring-vals ()
	; (ring-vals) -> ((name val) ...)
	;where the ring is now, ./section_bend.shader's
	(bind '(x y z) station_frame)
	(list (list 'ring_x x) (list 'ring_y y) (list 'ring_z z) (list 'ring_angle (* seconds_now +ring_turn)) (list 'ring_out +section_out)))

(defun ring-parted (vals pvals pics files)
	; (ring-parted vals pvals pics files) -> draws
	;what has left the ring, (turning-take), by the ring's own shaders, in
	;the world's frame and not bent, so it looks as it did
	(if (and loose (. (get :batches_from loose) :find +taken_ring))
		(first (. loose :hull_draws (cat vals (list (list 'ring_x +station_x) (list 'ring_y +station_y) (list 'ring_z +station_z)
			(list 'ring_angle (neg +double_hpi)) (list 'ring_out +section_out) (list 'ring_flat +double_1))) pvals pics files files :nil +taken_ring))
		'()))

(defun ring-draws (vvals pvals pics)
	; (ring-draws vvals pvals pics) -> draws
	;the sections of the ring, whole or as the wreck has them, and what is
	;thrown out of them, bent round onto the ring as it turns,
	;./section_vertex.shader, lit as the station is, vvals its view and
	;sun's maps
	(defq vals (cat vvals (list (list 'ring_mid +ring_radius) (list 'ring_arc (const (/ +double_2pi (n2d +ring_sections))))
			(list 'hull_mid +ring_half_deep) (list 'hull_cut +ring_chamfer) (list 'hull_step +hull_round))))
	(if (station?) (cat (. ring :draws (cat vals (ring-vals)) pvals pics +section_files +section_files)
		(ring-parted vals pvals pics +section_files)) '()))

(defun ring-sun-draws (vvals near)
	; (ring-sun-draws vvals near) -> draws
	;the ring drawn from the sun into a map, near its lens as (sun-box?)
	;takes it: the sections whose box as they stand reach it, all of those
	;hit, and what is thrown out of them
	(defq turn (* seconds_now +ring_turn) arc (const (/ +double_2pi (n2d +ring_sections))))
	(bind '(box_lo box_hi) ring_box)
	(if (station?) (cat (ring-parted vvals '() '() +section_sun_files) (. ring :draws (cat vvals (ring-vals)) '() '() +section_sun_files +section_sun_files
		(lambda (lo hi)
			(defq k (num-wrap (n2i (floor (/ (* (+ (first lo) (first hi)) +double_1/2) +section_long))) +ring_sections))
			(or (find k ring_hit) (sun-box? (mat4x4-mul near (station-turned station_frame (+ turn (* (n2d k) arc)))) box_lo box_hi))))) '()))

(defun paint-vals (pvals)
	; (paint-vals pvals) -> (bare gloss)
	;a pixel shader's inputs for what is bare metal and what is painted
	;gloss, a design's +design_white, each the one list for all the draws of it, so
	;the render packs it the once, not again for each
	(map (# (cat pvals (list (list 'painted %0)))) (list +double_0 +double_1)))

(defun parts-draws (parts vvals pvals pics)
	; (parts-draws parts vvals pvals pics) -> draws
	;parts, ((mesh model) ...), lit as the stalk is
	(map (lambda ((mesh model))
			(list (+ +mesh_part mesh) (cat (list (list 'model model)) vvals) pvals pics +station_files))
		parts))

(defun station-draws (parts insts lights view sun_lens close_lens ship_lenses gpu pixel)
	; (station-draws parts insts lights view sun_lens close_lens ship_lenses gpu pixel) -> draws
	;the station's parts as they stand now, (station-parts), its batteries,
	;insts, (station-insts), the ring, the ships docked at it,
	;and their batteries, lit by the shots, (shots-lights), in the shade of the
	;sun's maps if the GPU draws the frame, the station's, sun_lens, and
	;the close one round the eye, close_lens, or each ship its own,
	;ship_lenses, (ship-maps), finer than the close one
	(defq pvals (cat (list (list 'sun sun_way) (list 'planet_mid (nums-scale planet_way planet_far)) (list 'eye eye)
			(list 'planet_size +planet_radius) (list 'pixel pixel)
			(list 'sun_on (if gpu +double_1 +double_0)) (list 'engine (engine-burn seconds_now)) (list 'ready_pulse (+ +double_1/2 (* +double_1/2 (sin (* seconds_now +ready_beat))))))
			(planet-face-vals) lights)
		paints (paint-vals (cat pvals (sun-vals +sun_texels +sun_size +sun_deep) (sun-vals +close_texels +close_size +close_deep :t)))
		pics (list sky_map planet_map planet_info planet_cloud (if gpu "p sun" sun_blank) (if gpu "p close" sun_blank) hull_bump name_sheet)
		station_vvals (list (list 'lens view) (list 'sun_lens sun_lens) (sun-push +sun_texels +sun_size)
			(list 'close_lens close_lens) (sun-push +close_texels +close_size :t)))
	(cat (parts-draws parts station_vvals (first paints) pics)
		(guns-draws insts station_vvals (first paints) pics +battery_files)
		(ring-draws station_vvals (first paints) pics)
		(station-vessels station_vvals paints pics)
		(fighters-draws station_vvals (first paints) pics +hull_files)
		(apply (const cat) (map (lambda ((lens size deep) insts named)
				(defq vvals (list (list 'lens view) (list 'sun_lens lens) (sun-push +ship_texels size))
					ship_paints (paint-vals (cat pvals (sun-vals +ship_texels size deep) (list (list 'close_texels +double_0)) named))
					ship_pics (list sky_map planet_map planet_info planet_cloud (if gpu (cat "p sun " (str (!))) sun_blank) sun_blank
						hull_bump name_sheet))
				(bind '(hulls turrets) (if (lift-in? (!)) '(() ()) (vessel-viewed (!) vvals (first ship_paints) ship_pics)))
				;what has come away from it, in the same light
				(defq ship (!) isle_draws (vessels-together (map (# (vessel-viewed (get :n %0) vvals (first ship_paints) ship_pics))
					(filter (# (and (= (get :ship %0) ship) (find (get :n %0) wrecks_hit))) isles))))
				(cat hulls isle_draws turrets (guns-draws insts vvals (first ship_paints) ship_pics +battery_files)))
			ship_lenses (slice guns_insts 0 (length fleet_ships)) name_vals))))

(defun sun-casters (parts)
	; (sun-casters parts) -> ((mesh model box n) ...)
	;what throws the sun's shade as it stands now, but the ring: the
	;station's parts, (station-parts), each its mesh, its model and its
	;box, (lo hi), and the vessels, each of no mesh but its number n, a
	;ship's box out +guns_reach more each way for its batteries, and the
	;parts come away
	(cat (map (lambda ((mesh model)) (list mesh model (elem-get mesh_boxes mesh) :nil)) parts)
		(map (lambda (kind frame)
				(defq n (!) box (elem-get (elem-get *designs* kind) +design_box))
				(if (< n (length fleet_ships))
					(setq box (list (nums-sub (first box) (const (doubles +guns_reach +guns_reach +guns_reach)))
						(nums-add (second box) (const (doubles +guns_reach +guns_reach +guns_reach))))))
				(list :nil (frame-model frame) box n))
			vessels wreck_frames)
		(map (# (list :nil (frame-model (elem-get wreck_frames (get :n %0))) (elem-get (vessel-design (get :n %0)) +design_box) (get :n %0)))
			(filter (# (find (get :n %0) wrecks_hit)) isles))))

(defun sun-draws (sun_lens casters &optional insts box_near)
	; (sun-draws sun_lens casters [insts box_near]) -> draws
	;what throws the sun's shade into a map, drawn from the sun into it, of
	;casters, (sun-casters), those whose boxes as they stand reach it,
	;(sun-box?): the station's parts, the ring, the vessels and the ships' batteries, any
	;nearer the sun, flattened onto it, ./station_sun.shader,
	;(sun-near-lens); and in the station's maps its own batteries, insts,
	;(station-insts), and all of what of its own was hit, wherever it is.
	;box_near, the lens the boxes are to reach, if not that of the map
	(defq vvals (list (list 'sun_lens sun_lens)) near (ifn box_near (sun-near-lens sun_lens)) ships (length fleet_ships) box_lens :nil hulls (list)
		out (cat (if insts (guns-draws insts vvals '() '() +battery_sun_files) '()) (ring-sun-draws vvals near)))
	(each (lambda ((mesh model box n))
			(when (or (and insts n (>= n ships) (find n wrecks_hit)) (sun-box? (setq box_lens (mat4x4-mul near model)) (first box) (second box)))
				(unless box_lens (setq box_lens (mat4x4-mul near model)))
				(cond
					(mesh (push out (list (+ +mesh_part mesh) (cat (list (list 'model model)) vvals) '() '() +station_sun_files)))
					(:t (if (< n ships) (setq out (cat out (guns-draws (elem-get guns_insts n) vvals '() '() +battery_sun_files))))
						(push hulls (vessel-draws n vvals '() '() +hull_sun_files +turret_sun_files (# (sun-box? box_lens %0 %1)))))))
			(setq box_lens :nil))
		casters)
	(cat out (vessels-together hulls)))

(defun front-draws (look spread_x casters shots)
	; (front-draws look spread_x casters shots) -> draws
	;what is not bent round the bomb: in its alpha what is nearer than that
	;and near the line to it, as the view has it, drawn as a map of the sun
	;is but for how well in front it is, hole_front.shader: all by
	;+hole_front or more, which hides the bomb too, to none by
	;+hole_behind, which is as what is behind it; and in its red the shots
	;about it, (shots-mask), of (shots-now), but those behind what is
	;there, so it is as deep as +hole_past further than the bomb
	(defq to (nums-sub (get :at hole) eye) far (max +double_1 (vec-length to)) way (nums-scale to (/ +double_1 far)) deep (+ far +hole_past)
		wide (* +hole_bends +hole_ring (get :size hole)) lens (view-matrix (view-lens spread_x +spread_y +near deep) look eye)
		vals (list (list 'whole_front (- far +hole_front)) (list 'whole_bent (- far +hole_behind))))
	(cat (map (lambda ((mesh vvals & pics files)) (list mesh vvals vals pics (list (first files) +hole_front_file)))
			(sun-draws lens casters :nil
				(sun-lens (nums-add eye (nums-scale way (* deep +double_1/2))) (nums-scale way +double_-1) (* +double_2 wide) deep :nil)))
		(shots-mask lens eye way (/ wide far) shots)))

(defun stalk-draws (lights view sun_lens close_lens gpu)
	; (stalk-draws lights view sun_lens close_lens gpu) -> draws
	;the stalk near the eye, six sided, as far as (stalk-reach), its
	;mirrors seeing the planet and the sky, lit by the shots near it, in
	;the station's shade by the sun's maps if the GPU draws the frame, the
	;station's and the close one; the sky draws the rest
	(bind '(across side up) station_frame)
	(bind '(bottom top) (stalk-reach))
	(if (and (elem-get world +world_stalk) (> top bottom))
		(list (list +mesh_stalk (list (list 'model (mat4x4-axes (nums-scale across (* +double_1/2 +stalk_wide))
					(nums-scale side (* +double_1/2 +stalk_wide)) (nums-scale up (- top bottom)) (nums-scale up top)))
				(list 'lens view) (list 'sun_lens sun_lens) (sun-push +sun_texels +sun_size)
				(list 'close_lens close_lens) (sun-push +close_texels +close_size :t))
			(cat (list (list 'sun sun_way) (list 'stalk_way up) (list 'planet_mid (nums-scale planet_way planet_far))
				(list 'eye eye) (list 'planet_size +planet_radius) (list 'clock seconds_now)) (planet-face-vals) lights
				(list (list 'sun_on (if gpu +double_1 +double_0)))
				(sun-vals +sun_texels +sun_size +sun_deep) (sun-vals +close_texels +close_size +close_deep :t))
			(list sky_map planet_map planet_info planet_cloud (if gpu "p sun" sun_blank) (if gpu "p close" sun_blank)
				stalk_bump stalk_paint) +stalk_files))
		'()))

(defun draw-frame ()
	;the sky as the fighter sees it, and what it fires
	(defq now (pii-time) dt (min +double_1/10 (/ (n2d (- now frame_last)) +second)))
	;held, nothing moves and the clock waits
	(unless flying (setq began (+ began (- now frame_last)) dt +double_0))
	(setq frame_last now)
	(defq seconds (/ (n2d (- now began)) +second))
	(setq seconds_now seconds)
	(if flying (fly dt))
	(thrust-heard)
	(ships-step dt)
	(guns-step dt seconds)
	(if (> dt +double_0) (fighters-step dt seconds))
	(day-now seconds)
	(bind '(right up back) (quat-axes turn))
	(defq forward (nums-scale back +double_-1) spread_x (view-spread +spread_y (first size) (second size))
		look (view-look right up forward)
		lens (view-lens spread_x +spread_y +near +far :reversed)
		view (view-matrix lens look eye)
		;the view from the eye as if it were where the world starts, for what
		;is held to the view: the gauges and the sight, a centimetre thick a
		;metre ahead, which the GPU's floats, a few millimetres a step tens of
		;kilometres out, would have flicker at their edges as the eye moves
		here (view-matrix lens look +zero_way)
		pixel (/ (* +double_2 +spread_y) (n2d (second size)))
		;the sun's map, if the GPU draws the frame, about the station
		gpu (. render :gpu?) view_sides (view-sides forward right up spread_x +spread_y)
		sun_fresh (or (not sun_kept) (bits? frames 1) (view-ball? view_sides eye +zero_way +station_round))
		sun_lens (if sun_fresh (setq sun_kept (sun-lens +zero_way sun_way +sun_size +sun_deep :nil)) sun_kept)
		;and the close one round the eye, a little ahead of it, its middle
		;a pixel of it at a time, so the shade of what is still stays still
		close_lens (sun-lens (nums-add eye (nums-scale forward (* +close_size +close_ahead))) sun_way
			+close_size +close_deep +close_texels)
		;and each ship's, its own, and what throws shade into them
		ships_drawn (ship-maps view_sides (not (bits? frames 1))) ship_lenses (map (const first) ship_maps) parts (if (station?) (station-parts station_frame seconds (elem-get world +world_stalk)) '()) insts (station-insts)
		casters (if gpu (sun-casters parts))
		;the sight where the pointer is, when you aim, a way one long ahead
		sight (and (nql mode :auto) stick
			(nums-add forward (nums-add (nums-scale right (* (first stick) spread_x)) (nums-scale up (* (second stick) +spread_y))))))
	(setq aim_way (if sight (vec-norm sight) forward))
	;none fired while held, nor by the autopilot, which has nothing to fire
	;at yet: the left button or space held fires on, the right button or M
	;a missile a press
	(when (and flying (nql mode :auto))
		(if (or firing (held? +sc_space)) (fire seconds :nil))
		(if missile_asked (fire seconds :t)))
	(setq missile_asked :nil)
	(. bolt_charge :step seconds dt)
	(. missile_charge :step seconds dt)
	(and flying (nql mode :auto) (bomb-charge seconds))
	(when (and hole (> dt +double_0))
		(shots-bend dt seconds)
		(hole-step dt seconds))
	(shots-fly seconds dt)
	;the ring's sections as they are wrecked, what is thrown out falling
	;outward as the turn pulls it, (section-pull), what is blasted to dust
	;a puff, (ring-dust)
	(when (> dt +double_0)
		(views-keep view_sides seconds)
		(.-> ring (:looked (# (loose-look (section-world %0 station_frame (* seconds_now +ring_turn)) %1))) (:step dt seconds) (:batches))
		(wrecks-step dt seconds)
		(loose-clear)
		(ripples-step dt seconds)
		(ring-dust seconds))
	(defq in_flight (shots-now eye pixel seconds))
	(bind '(shots going coming) (shots-draws view eye in_flight))
	;the gauges, the bolts' from the left, the missiles' the right, and the
	;sight
	(defq lights (shots-lights seconds)
		draws (cat shots (station-draws parts insts lights view sun_lens close_lens ship_lenses gpu pixel) (stalk-draws lights view sun_lens close_lens gpu))
		held (cat (charge-bars (list (get :level bolt_charge) (get :level missile_charge) bomb_charge) +mesh_bar +bar_reversed_files
				here +zero_way right up forward pixel spread_x +spread_y +bar_at
				(list (get :scale bolt_charge) (get :scale missile_charge) +double_1))
			(count-bars (shields-due) +dues_colours +mesh_bar +bar_reversed_files here +zero_way right up forward pixel spread_x +spread_y +bar_at)
			(if sight (gun-sight sight +mesh_bolt +bolt_reversed_files here +zero_way right up forward pixel +bar_at) '()))
		;with the bomb out the GPU draws the frame bent round it, and it, the
		;gauges and the sight over that
		over (and gpu (or hole (nempty? ripples)) (list +hole_frame_files
			(cat (ripple-vals) (list (list 'forward forward) (list 'right right) (list 'up up) (list 'spread (doubles spread_x +spread_y)) (list 'hole (hole-lens))
				(list 'front_pixel (doubles (/ +double_1 (n2d (first size))) (/ +double_1 (n2d (second size)))))))
			'("p front") (cat (hole-draws view pixel seconds :t) held)))
		spot (list (list 'lens view) (list 'eye eye) (list 'right right) (list 'up up) (list 'pixel pixel)
			(list 'pixels +puff_pixels) (list 'gravity +no_pull)))
	;the sky after all that hides it, then what is seen through; and the
	;sun's maps first, the station's, the close one and each ship's, each
	;of the faces turned from the sun only, so a face lit is never in its
	;own shade in patches that flicker as a battery turns
	(sub-frames-frame render
		(cat draws (if over '() held)
			(list (list +mesh_sky '()
				(cat (list (list 'forward forward) (list 'right right) (list 'up up)
					(list 'spread (doubles spread_x +spread_y)) (list 'sun sun_way) (list 'hole (if over +hole_none (hole-lens))))
					(planet-vals))
				(list sky_map planet_map planet_info planet_cloud) sky_files))
			going
			(engine-glows view eye seconds)
			(if over '() (hole-draws view pixel seconds))
			(. flare :draws seconds spot (list (list 'colour +missile_colour) (list 'most +flare_hide)) '() +puff_reversed_files :none)
			(. trail :draws seconds spot (list (list 'colour +trail_colour) (list 'most +trail_hide)) '() +puff_reversed_files :none)
			(. debris :draws seconds spot (list (list 'colour +debris_grey) (list 'light +debris_light) (list 'lit +double_1)
				(list 'most +debris_hide) (list 'soft +debris_soft)) '() +puff_reversed_files :none)
			(. sparks :draws seconds (cat spot (list (list 'long +spark_long)))
				(list (list 'sun sun_way) (list 'daylight +spark_daylight) (list 'above +spark_above) (list 'eye eye)
					(list 'tone +shard_tone) (list 'hot +spark_colour)) '() +sparks_files)
			coming)
		(if gpu (cat (if sun_fresh (list (list "sun" +sun_texels +sun_texels :front (sun-draws sun_lens casters insts))) '())
				(list (list "close" +close_texels +close_texels :front (cat (sun-draws close_lens casters insts)
						(fighters-draws (list (list 'sun_lens close_lens)) '() '() +hull_sun_files))))
				(map (lambda (n) (list (cat "sun " (str n)) +ship_texels +ship_texels :front (sun-draws (first (elem-get ship_lenses n)) casters)))
					ships_drawn)
				(if over (list (list "front" (first size) (second size) :back (if hole (front-draws look spread_x casters in_flight) '()))) '()))
			'()) sub_frames frames +mesh_sky over)
	(++ frames))

(defun fly-show ()
	;the flight's button a filled circle while it flies, to hold it, a
	;circle while it is held
	(defq button (first (. *fly* :children)))
	(. button :set_text (num-to-utf8 (if flying +sym_run_hold +sym_run_go)))
	(def button :tip_text (if flying "hold the flight, Esc" "fly on, Esc"))
	(.-> *window* :layout :dirty_all))

(defun planet-bake (w h vals)
	; (planet-bake w h ((name val) ...)) -> str
	;the planet's map, w by h pixels, 4 bytes each, of its inputs: the bake
	;made a kernel and run over the map, on the GPU if this machine has one
	;and builds it in a while, else on the CPU
	;the CPU's made only if it is to be run
	(defq program (shader-pixel-kernel +planet_bake) out (str-alloc (* w h +int_size)) kernel (shader-gpu-kernel-tried program))
	(shader-run program (unless kernel (shader-vp-kernel program)) kernel
		(cat vals (list (list 'map_pixels (doubles (n2d w) (n2d h)))
			(list 'tile_x 0) (list 'tile_y 0) (list 'tile_w w) (list 'tile_top h)))
		0 (* w h) (list (third (shader-texture (getf (canvas-load +moon_map +load_flag_noswap) +canvas_pixmap 0))) out) w)
	out)

(defun planet-map (key layer vals)
	; (planet-map key layer ((name val) ...)) -> canvas
	;the planet's map of a name's key and its inputs, its colours, layer 0,
	;what it is, layer 1, or its clouds, layer 2, made the once and kept,
	;cache/fleet/, a picture for its texture, its pixels in shared memory if
	;the host has it, so the GPU's task and the nodes that draw a strip each
	;can read them, as (picture) has the sky's
	(bind '(w h) (elem-get +planet_map_sizes layer))
	(defq pixels (cache-made "fleet" (cat "planet " (str layer) " " (str w) " " (str h) " " key) *planet_sources*
			(# (hold-say "the planet") (planet-bake w h (cat vals (list (list 'layer (n2d layer)))))) +cache_most)
		canvas (ifn (canvas-shared w h 1) (Canvas w h 1)))
	(pixmap-read (getf canvas +canvas_pixmap 0) (string-stream pixels) 32)
	(. canvas :swap +swap_write))

(defun name-vals (word ship)
	; (name-vals word ship) -> ((name val) ...)
	;a ship's name, word, as the inputs of the pixel shader of its draw,
	;./station_lit.shader, laid on the name plates of its design,
	;*designs*, (name-layout): its letters' cells of the sheet, -1 past
	;its end, where their middles are, how big a cell, and the name's
	;length and middle, metres
	(enum-bind +design (elem-get *designs* ship) plate)
	;none on what has no plate, a car of the elevator
	(bind '(mid long high) (ifn plate (const `'(,+double_0 ,+double_1 ,+double_1))))
	(bind '(cells middles cell len) (if plate (name-layout word name_widths name_high long high) (list '() '() +double_1 +double_0)))
	(defq ks (doubles) ats (doubles))
	(times 12
		(push ks (if (< (!) (length cells)) (n2d (elem-get cells (!))) +double_-1))
		(push ats (if (< (!) (length cells)) (elem-get middles (!)) +double_0)))
	(list (list 'name0 (slice ks 0 4)) (list 'name1 (slice ks 4 8)) (list 'name2 (slice ks 8 12))
		(list 'name_at0 (slice ats 0 4)) (list 'name_at1 (slice ats 4 8)) (list 'name_at2 (slice ats 8 12))
		(list 'name_cell cell) (list 'name_long len) (list 'name_mid mid)))

(defun hulls-set ()
	; (hulls-set)
	;what is made of vessels as they are at their berths: the designs of
	;those not seen yet, (moulds-new), what may be met, (hulls-new), and
	;where their shields' generators stand, (shield-sites-new)
	(moulds-new)
	(setq hulls :nil)
	(ships-berth)
	(setq hulls (hulls-new (if (station?) part_meshes '()) ring_solids) shield_sites (shield-sites-new)))

(defun fleet-set (new_name)
	; (fleet-set new_name)
	;the world of a battle's name, (world-of), and its ships, (fleet-of), and
	;all that goes by which vessel is which, or by the stalk, made again, if
	;they are not those there are
	(defq new_world (world-of new_name) new_fleet (fleet-of new_name (not (elem-get new_world +world_station)) (elem-get new_world +world_stalk))
		same (and (eql (str new_fleet) (str fleet)) (eql (elem-get new_world +world_stalk) (elem-get world +world_stalk))))
	(setq world new_world)
	(unless same
		(setq fleet new_fleet fleet_ships (fleet-kinds fleet) vessels (cat fleet_ships (cond ((not (station?)) (list +ship_craft)) ((elem-get world +world_stalk) station_vessels) ((cat station_vessels core_vessels)))) craft_n (find +ship_craft vessels)
			ship_maps (list) ship_turn 0 armed_guns :nil wreck_frames (list) moorings (list) knocked (list))
		(if hulls (hulls-set))))

(defun name-set (new_name)
	;the battle of a name, from its start: its planet, how high over it,
	;how its pole leans and how far round it is turned, of its seed; the
	;fleet of it, (fleet-set); you start by the station, facing the planet
	;its pole leaning only about the way to it, so the station's foot is on
	;its equator
	(bind '(high lean & round wx wy wz sea red &rest storms) (rnd-picks (rnd-name-seed new_name) 15))
	(fleet-set new_name)
	(setq planet_far (+ +double_1 +orbit_low (* high (- +orbit_high +orbit_low)))
		pole (quat-vec3-rot (quat-axis-angle planet_way (* (- (* lean +double_2) +double_1) +tilt_most)) sun_axis)
		meridian_at (* round +double_2pi))
	;rings are about its equator, and no stalk is there to have a foot on it
	(when (elem-get world +world_rings)
		(defq off (* (- lean +double_1/2) +double_2))
		(setq planet_far (+ +double_1 +ringed_low (* high (- +ringed_high +ringed_low)))
			pole (quat-vec3-rot (quat-axis-angle (vec-norm (vec-cross-3d pole planet_way))
				(* (if (< off +double_0) +double_-1 +double_1) (+ +ringed_least (* (abs off) (- +ringed_most +ringed_least))))) pole)))
	;its maps: where in the noise, its sea from 50 to 55 hundredths of it,
	;how red its deserts, and its three great storms, each 10 to 30 degrees
	;north or south, a third of the way round from the last, give or take,
	;so none is in another
	(defq vals (list (list 'world_at (nums-scale (doubles wx wy wz) (const (n2d 200))))
			(list 'sea_level (+ +double_1/2 (* sea +double_1/20))) (list 'desert_red red) (list 'planet_kind (n2d (elem-get world +world_planet)))
			;one with rings the calmer
			(list 'wild (if (elem-get world +world_rings) +double_1/5 +double_1))))
	(each (# (push vals (list %0 %1))) '(tint0 tint1 tint2 tint3) (elem-get world +world_tints))
	(setq storm_vals (list))
	(each (lambda (name sky_name radius)
			(defq at (* (!) 2) lat (* (+ (const (n2d 0.17)) (* (const (n2d 0.35)) (elem-get storms at)))
					(if (< (elem-get storms (inc at)) +double_1/2) +double_1 +double_-1))
				lon (* +double_2pi (+ (second storms) (* (n2d (!)) (const (/ +double_1 (n2d 3))))
					(* (const (n2d 0.15)) (elem-get storms (inc at))))))
			(defq way (doubles (* (cos lat) (sin lon)) (sin lat) (* +double_-1 (cos lat) (cos lon))))
			;it does not turn: a giant's greatest storm, or the canyon of a world
			;of rock, is on the side that is seen, half a radian of its middle
			(and (= (!) 0) (find (elem-get world +world_planet) (list +planet_giant +planet_ringed +planet_rocky))
				(setq meridian_at (+ lon +double_hpi (- round +double_1/2))))
			(push vals (list name way))
			(push storm_vals (list sky_name (cat way (doubles radius)))))
		'(storm0 storm1 storm2) '(storm0 storm1 storm2) *storm_radii*)
	(setq planet_map (planet-map (rnd-name-key new_name) 0 vals)
		planet_info (planet-map (rnd-name-key new_name) 1 vals)
		planet_cloud (planet-map (rnd-name-key new_name) 2 vals)
		planet_pixels (apply (const doubles) (map (const n2d) (first +planet_map_sizes)))
		cloud_pixels (apply (const doubles) (map (const n2d) (last +planet_map_sizes))))
	(bind '(across side &ignore) station_frame)
	;nothing of the last battle in flight
	(setq bolts (list) foe_bolts (list) missiles (list) flashes (list) clear_way :nil bomb_charge +charge_start bomb_since :nil hole :nil)
	(setq name new_name eye (start-place)
		turn (quat-frame (vec-norm (nums-sub (nums-scale planet_way
			(if (station?) (const (neg (+ +core_top +berth_tall (* +corvette_long +double_1/2)))) +double_0)) eye)) (const (doubles +double_0 +double_1 +double_0)))
		spin (doubles +double_0 +double_0 +double_0) vel (doubles +double_0 +double_0 +double_0))
	(ships-berth)
	(when render (ring-new) (wrecks-new))
	(unless armed_guns (guns-new))
	;each ship's name, of the battle's name
	(defq named (- (length fleet_ships) (fleet-lifts fleet)))
	(setq name_vals (map (const name-vals) (cat (split (cache-made "fleet" (cat "names " (str named) " " new_name)
			(cat (cache-imports "apps/demos/fleet/names.inc") (list +name_words))
			(# (join (ship-names (rnd-name-seed (cat new_name " ships")) named) " ")) +cache_most) " ") (map! (const (lambda () "")) '() named (length fleet_ships))) fleet_ships))
	(guns-step +double_0 seconds_now)
	(shoves-new)
	(fighters-new)
	(. *name* :set_text name))

(defun config-default ()
	(scatter (Emap) :version +config_version :name name :mode mode :flying :t :music :t :day 0
		:gpu_rung +sub_frames_rungs :place :nil))

(defun config-load ()
	;the defaults with what was kept laid over them,
	;docs/ai_digest/app_configuration.md
	(setq *config* (config-kept +config_file +config_version (config-default))))

(defun thousandths (ns)
	; (thousandths ns) -> (num ...)
	;numbers in thousandths, as a config keeps them
	(map (# (n2i (* %0 +thousand))) ns))

(defun place-now ()
	; (place-now) -> (speed x y z w qx qy qz)
	;where the fighter is, its turn and how fast it flies forward, in
	;thousandths
	(thousandths (cat (doubles (third vel)) eye turn)))

(defun seen-now ()
	; (seen-now) -> (key val ...)
	;what was on the screen as the config was kept, for one to see it again
	;from the file alone, what the user quit to point out: when, and when
	;this code was written; the frame's size and how high it is at a
	;distance of 1, the clock, the eye's ways, forward right and up, and
	;the pointer's last place over the picture, across and up, -1 to 1,
	;and the way it points in the world, each in thousandths; and how the
	;frames went, a second's, how long the CPU and the GPU took over the
	;last, us, how and how many sub-frames
	(bind '(right up back) (quat-axes turn))
	(defq forward (nums-scale back +double_-1) spread_x (view-spread +spread_y (first size) (second size)))
	(list :seen_when (encode-date) :seen_code (encode-date (date (age (cat *app_root* "app_impl.lisp"))))
		:seen_size size :seen_spread (thousandths (doubles spread_x +spread_y))
		:seen_clock (n2i (* (/ (n2d (- frame_last began)) +second) +thousand))
		:seen_forward (thousandths forward) :seen_right (thousandths right) :seen_up (thousandths up)
		:seen_pointed (if pointed (thousandths (apply (const doubles) pointed)))
		:seen_pointed_way (if pointed (thousandths (vec-norm (nums-add (nums-add forward
			(nums-scale right (* (first pointed) spread_x))) (nums-scale up (* (second pointed) +spread_y))))))
		:seen_rate seen_rate :seen_cpu frame_took :seen_gpu (get :took render) :seen_how (. render :how)
		:seen_sub_frames sub_frames :seen_sun (thousandths sun_way)))

(defun config-save ()
	;the place, so it goes on from there, and what was seen
	(apply (const scatter) (cat (list *config*) (seen-now)))
	(scatter *config* :name name :mode mode :flying flying :day (n2i (* (. day :at) +thousand)) :zoom zoom :music music_on :gpu_rung (. (. ladder :gpu) :rung)
		:place (defq place (place-now)))
	(setq kept (str place) kept_at (pii-time))
	(config-keep +config_file *config*))

(defun place-keep ()
	;the config kept every +keep_every the place has changed, so where the
	;fighter is and the way it faces are kept as it goes, not only as it
	;quits
	(when (> (- (pii-time) kept_at) +keep_every)
		(if (eql (str (place-now)) kept) (setq kept_at (pii-time)) (config-save))))

(defun next-frame ()
	;the next frame, if the last is whole
	(unless (. render :busy)
		(defq start (pii-time))
		(if shown (show-canvas))
		;a name typed, the battle of it, what is made for it said
		(when name_next
			(hold-again)
			(name-set name_next)
			(hold-done)
			(setq name_next :nil start (pii-time)))
		(new-canvas)
		(draw-frame)
		(setq given start frame_took (- (pii-time) start))
		(place-keep)))

(defun main ()
	;one of it on this system, ./app.lisp: what is sent to it is not read
	(defq service (mail-declare (mail-mbox) "@Fleet" "Fleet 1.0"))
	;the size it was left at, fitted to the room the screen has, the
	;smallest too, (view-room), and open while the rest is made
	(config-load)
	(hold-open "Fleet" "By Chris and Claude" +sizes (ifn (. *config* :find :zoom) 0))
	(setq select (task-mboxes +select_size)
		render (Render-tris *canvas* (first sky_files) (second sky_files))
		sky_map (picture "lib/gpu/data/space_sky.cpm")
		stalk_bump (picture (cat *app_root* "data/stalk_bump.cpm")) stalk_paint (picture (cat *app_root* "data/stalk_paint.cpm"))
		hull_bump (picture (cat *app_root* "data/hull_bump.cpm"))
		name_sheet (name-sheet) name_widths (second name_sheet) name_high (third name_sheet)
		name_sheet (. (shader-strip-picture (first name_sheet)) :swap +swap_write)
		sky_pixels (apply (const doubles) (map (const n2d) (. sky_map :pref_size)))
		sun_blank (sun-picture 1))
	(def render :clear +argb_black)
	(.-> render
		(:mesh +mesh_sky (sky-verts) (first sky_files))
		(:mesh +mesh_dust (particle-puff-mesh) +particle_reversed_vertex)
		(:mesh +mesh_exhaust (particle-disc-mesh) +particle_reversed_vertex)
		(:mesh +mesh_bolt (bolt-verts) (first +bolt_reversed_files))
		(:mesh +mesh_missile (missile-verts) (first +bolt_reversed_files))
		(:mesh +mesh_glow (glow-verts) (first +glow_reversed_files))
		(:mesh +mesh_bar (bolt-verts) (first +bar_reversed_files))
		(:mesh +mesh_stalk (bolt-verts 6) (first +stalk_files)))
	(each (lambda (verts) (. render :mesh (+ +mesh_part (!)) verts (first +station_files))) (setq part_meshes (station-meshes)))
	(each (lambda (verts) (. render :mesh (+ +mesh_hull (!)) verts (first +hull_files))) (hull-meshes))
	(each (lambda (verts) (. render :mesh (+ +mesh_turret (!)) verts (first +turret_files))) *turret_meshes*)
	(each (lambda (verts) (. render :mesh (+ +mesh_battery (!)) verts (first +battery_files))) (defq battery_meshes (slice *turret_meshes* 0 +battery_meshes)))
	(each (lambda (kind) (. render :mesh (+ +mesh_shield (!)) (shield-mesh kind) (first +battery_files))) (list +kind_shield +kind_ready))
	(defq look (section-look))
	(setq ring_solids (section-solids look))
	(setq ring_bases (kept-made "ring" "the ring" '("apps/demos/fleet/section.inc") (# (section-bases look))))
	(setq ring_box (vec-bounds-box (apply (const cat) ring_solids) 3))
	;the fleet of the battle it was left in, and all that is made of it
	(fleet-set (. *config* :find :name))
	(hulls-set)
	(setq mesh_boxes (map (# (vec-bounds-box (nums-convert %0 (doubles)) (const (+ +station_vert_size 3))))
		(cat part_meshes battery_meshes)))
	(. render :mesh +mesh_shard (particle-shard-mesh) +particle_reversed_vertex)
	(. render :mesh +mesh_streak (particle-streak-mesh) +particle_reversed_vertex)
	(setq trail (Particles (list +mesh_exhaust) +trail_life) flare (Particles (list +mesh_dust) +flare_life)
		debris (Particles (list +mesh_dust) +debris_life)
		sparks (Particles (list +mesh_shard +mesh_streak) +sparks_life)
		shot_sound (sfx-load +shot_file) launch_sound (sfx-load +launch_file) boom_sound (sfx-load +boom_file) hit_sound (sfx-load +hit_file) cell_sound (sfx-load +cell_file) charge_sound (sfx-load +charge_file) foe_sound (sfx-load +foe_file) thud_sound (sfx-load +thud_file)
		thrust_sound (sfx-load +thrust_file) flyby_sounds (map (const sfx-load) +flyby_files) burst_sounds (map (const sfx-load) +burst_files) crunch_sounds (map (const sfx-load) +crunch_files))
	;the ladders, from where they were left: the GPU's of the sub-frames
	(setq ladder (Details 0 +sub_frames_rungs 0 (. *config* :find :gpu_rung) +rate_least +rate_most)
		sub_frames (sub-frames-rung (. (. ladder :gpu) :rung))
		mode (if (find (. *config* :find :mode) modes) (. *config* :find :mode) :manual)
		flying (. *config* :find :flying) day (Day *day* (/ (n2d (. *config* :find :day)) +thousand) +day_slow +double_1))
	(. *mode* :set_selected (find mode modes))
	(fly-show)
	(name-set (. *config* :find :name))
	;where it was left, unless that is out of the field, when you start by
	;the station again
	(when (defq place (. *config* :find :place))
		(bind '(th x y z w qx qy qz) (map (# (/ (n2d %0) +thousand)) place))
		(when (< (first (field-out (doubles x y z))) +field_far)
			(setq vel (doubles +double_0 +double_0 th) eye (doubles x y z) turn (quat-unit (doubles w qx qy qz)))))
	;the user's Jukebox favourites behind it, if it had them on
	(setq music (Music select +select_music) music_on (. *config* :find :music))
	(if music_on (. music :start))
	(music-show)
	(def *window* :tip_mbox (elem-get select +select_tip))
	;the ways the batteries of each host may face, made by a farm of
	;children on this machine's nodes, off this one, ./child.lisp, each put
	;in place as it comes, (guns-come)
	(setq jobs (Jobs (cat *app_root* "child.lisp") (elem-get select +select_task) (elem-get select +select_reply) '(4 2) :t))
	(each (lambda (host)
			(defq at (!))
			(. jobs :add (map (lambda (&ignore) (setf-> (str-alloc +lof_size) (+lof_host at) (+lof_gun (!))))
				(elem-get host +host_guns))))
		*hosts*)
	(hold-done)
	(setq due (+ (pii-time) +timer_rate) frame_last (pii-time))
	(mail-timeout (elem-get select +select_timer) +timer_rate 0)
	(while id
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx)
				;a frame that was out is whole: the next at once if it took a
				;tick or more
				(if (frame-due? frame_took +pace) (next-frame)))
			((. music :mail idx msg))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_task)
				;a child of the farm has started, unless the farm has gone
				(if jobs (. jobs :launched msg)))
			((= idx +select_reply)
				;a battery's ways come, put in place; when all have come the
				;farm goes, and what its children send after that is for no one
				(when (and jobs (defq out (. jobs :answered msg)))
					(guns-come (getf msg +lof_reply_host) (getf msg +lof_reply_gun) (push (doubles) (slice msg +lof_reply_data -1)))
					(cond
						((> out 0) (. *status* :set_text (cat "calculating line of fire tables, " (str out) " to go")))
						(:t (. jobs :close) (setq jobs :nil)))))
			((= idx +select_main)
				(cond
					((= (setq id (view-event msg +event_fly)) +event_close)
						(setq id :nil))
					((= id +event_max) (set-zoom +sizes (inc zoom)))
					((= id +event_min) (set-zoom +sizes (dec zoom)))
					;the GUI resized, the size it is set to fitted again, (view-room)
					((= id +event_layout) (set-zoom +sizes zoom))
					((= id +event_name)
						;a name, the battle of it from its start, at the next frame
						(defq typed (get :clear_text *name*))
						(if (nempty? (rnd-name-key typed)) (setq name_next typed)))
					((= id +event_fly)
						;held or let go, and the place kept at once
						(setq flying (not flying))
						(fly-show)
						(config-save))
					((= id +event_day) (. day :drag))
					((= id +event_mode)
						(setq mode (elem-get modes (. *mode* :get_selected))))
					((= id +event_prev) (. music :move -1))
					((= id +event_next) (. music :move 1))
					((= id +event_music)
						(music-flip))
					;what is typed in the name is the name's alone
					((. *window* :typing msg)
						(. *window* :event msg))
					;the keys held, for the roll, the thrust and firing
					((= (defq type (getf msg +ev_msg_type)) +ev_type_key_down)
						(defq key (getf msg +ev_msg_key_scode))
						(unless (find key held)
							(push held key)
							(case key
								(+sc_m (setq missile_asked :t))
								(+sc_b (setq bomb_asked :t))))
						(. *window* :event msg))
					((= type +ev_type_key_up)
						(defq key (getf msg +ev_msg_key_scode))
						(if (defq at (find key held)) (setq held (erase held at (inc at))))
						(. *window* :event msg))
					;the pointer over the picture is the stick, and off it, none
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id))
							(= type +ev_type_mouse))
						(setq stick (view-stick msg) pointed stick)
						;the left fires the guns, a press of the right a missile
						(defq buttons (getf msg +ev_msg_mouse_buttons))
						(and (= pressed 0) (/= buttons 0)
							(setq buttons (case buttons (2 2) (3 +right_button) (:t +left_button))))
						(and (bits? buttons +right_button) (not (bits? pressed +right_button)) (setq missile_asked :t))
						(setq pressed buttons firing (bits? buttons +left_button))
						(. *window* :event msg))
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id))
							(= type +ev_type_exit))
						(setq stick :nil firing :nil pressed 0)
						(. *window* :event msg))
					((. *window* :event msg))))
			(:t ;the timer, a frame a tick, if the last frame is not still out
				(defq start (pii-time))
				(next-frame)
				(defq took (- (pii-time) start))
				(frame-tick took +pace ladder (elem-get select +select_timer))
				;a child of the farm that has died or is too slow is
				;started again, its job given out again
				(if jobs (. jobs :refresh 30000000))
				(when (>= (- (defq now (pii-time)) since) 1000000)
					(defq rate (/ (* frames 1000000) (- now since)))
					(setq seen_rate rate)
					(if (eql (. ladder :fit rate) :gpu)
						(setq sub_frames (sub-frames-rung (. (. ladder :gpu) :rung))))
					;what the farm is at is said till it is done
					(unless jobs (. *status* :set_text (cat (str rate) " frames a second, "
							(str (n2i (vec-length vel))) " m/s, day " (str (n2i (* (. day :at) (const (n2d 100))))) "%, orbit "
							(str (n2i (/ (* (- planet_far +double_1) +planet_radius) +thousand))) " km, " (. render :how)
							(sub-frames-status render sub_frames)
							(if (defq song (. music :title)) (cat ", " song) ""))))
					(setq frames 0 since now)))))
	(config-save)
	(if jobs (. jobs :close))
	(. music :stop)
	(sfx-stop thrust_voice)
	(each (const sfx-free) (cat flyby_sounds burst_sounds crunch_sounds))
	(each (const sfx-free) (list shot_sound launch_sound boom_sound hit_sound thrust_sound foe_sound thud_sound cell_sound charge_sound))
	(. render :close)
	(setq service :nil)
	(. *window* :close))
