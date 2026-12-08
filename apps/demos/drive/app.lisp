(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "lib/crypto/random.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/math/matrix.inc")
(import "lib/math/view.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/vp.inc")
(import "lib/gpu/shapes.inc")
(import "lib/gpu/day.inc")
(import "lib/gpu/detail.inc")
(import "lib/gpu/sun.inc")
(import "lib/gpu/sub_frames.inc")
(import "./chunk.inc")
(import "./line.inc")
(import "./race.inc")
(import "./car.inc")
(import "lib/files/cache.inc")
(import "./plan.inc")
(import "lib/race/plan.inc")
(import "lib/task/watch.inc")
(import "lib/streams/lz4.inc")
(import "./cast.inc")
(import "./handling.inc")
(import "apps/media/jukebox/music.inc")
(import "service/audio/app.inc")
(import "lib/audio/wav.inc")

;The race car's sounds, media/sounds/engines/race_*.wav, are of "Race Car" by
;u_xg7ssi08yr, and the crowd's, media/sounds/crowds/, of "Crowd Cheering" by
;VoiceBosch, both on Pixabay under the Pixabay Content License.

;Race circuits in a land made as it is seen. A circuit is made of a name,
;circuit.inc, any name the user types or one of those the app names, and
;the land round it and the road of it are chunks, chunk.inc, made by a
;farm of children on this machine's nodes as they come into view, the
;nearest ahead first, and kept. The land is a tree of chunks, fine near
;the eye and coarser each time further out, to the horizon: a chunk is
;drawn finer once all four of its finer ones have come, so there is never
;a hole. Only what is in view is drawn, lib/math/view.inc. The eye rides
;round the circuit; the sky and the light are of the time of day,
;lib/gpu/day.inc, which goes on and is dragged to another, the moon
;opposite the sun.

(enums +event +event_user
	(enum name prev music next day ride mode))

;the timer is last, what is first in the list is what is read first, and
;a frame can take longer than a tick
(enums +select 0
	(enum main tip task reply music music_song music_tick timer))

;the frame's two sizes, the min and max buttons
(defq +small ''(640 480) +large ''(1024 768))

(defq +timer_rate (/ 1000000 60)
	;how many times what this task took over a frame till the next, so it
	;has a quarter of its node at most, the apps beside it the rest; half its
	;node when the GPU draws the frames, what it takes is then all its own,
	;building them, and under an emulator, all of it slower, the rate is not
	;held down by it
	+pace 4 +pace_gpu 2
	;how high the frame is at a distance of 1, its width of its shape, and
	;how near and far it sees
	+spread_y (n2d 0.42) +near +double_1 +far (n2d 9000)
	land_files (list (cat *app_root* "land_vertex.shader") (cat *app_root* "land_lit.shader"))
	road_files (list (cat *app_root* "road_vertex.shader") (cat *app_root* "road_lit.shader"))
	tree_files (list (cat *app_root* "tree_vertex.shader") (cat *app_root* "tree_lit.shader"))
	car_files (list (cat *app_root* "car_vertex.shader") (cat *app_root* "car_lit.shader"))
	car_sun_files (list (cat *app_root* "car_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	;each kind of thing in the sun's map, lib/gpu/sun.inc
	land_sun_files (list (cat *app_root* "land_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	road_sun_files (list (cat *app_root* "road_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	tree_sun_files (list (cat *app_root* "tree_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	sky_files (list "lib/gpu/shaders/sky_vertex.shader" "lib/gpu/shaders/day_sky.shader")
	moon_files (list "lib/gpu/shaders/moon_vertex.shader" "lib/gpu/shaders/moon_lit.shader")
	;the sky's mesh, the moon's, a car's body and its front and rear wheels,
	;each three levels, car.inc, and the chunks' from the next on
	+mesh_sky 1 +mesh_moon 2 +mesh_body 10 +mesh_front 13 +mesh_rear 16 +mesh_chunks 100 mesh_next +mesh_chunks
	;the moon, opposite the sun, lib/gpu/day.inc: how far, in front of the
	;sky, whose depth is a step short of the far plane's, which a moon much
	;further than this is behind, and behind the land near by, how big,
	;how it leans and how fast it turns, a second, its map, and the sky's
	;brightness it is seen through
	+moon_far (n2d 4000) +moon_size (n2d 306) +moon_lean (n2d 0.12) +moon_turn (n2d 0.02) moon_map :nil
	;the height the land is eased to past the trees, the track's mean,
	;(land-flat), and how far past where it starts it is flat, of that;
	;and past it the sky's far hills round the horizon, how high they
	;reach, of up, and their green, and the line of far trees before them,
	;how high, and its green, lib/gpu/shaders/day_sky.shader
	flat_y +double_0 +flat_past (n2d 1.5) +sky_hills (n2d 0.035) +hill_green (doubles (n2d 0.16) (n2d 0.24) (n2d 0.10))
	+sky_trees (n2d 0.008) +tree_line_green (doubles (n2d 0.09) (n2d 0.17) (n2d 0.08))
	+sky_bright (n2d 0.7)
	;the land's tree: the level of its roots, the four of them round the
	;middle; how near a chunk is split, its nearest edge across the land,
	;of its size; the level from which a chunk with children still to come
	;is asked for too, to cover them; and from how far a chunk is brought
	;to the level up, and is all of it, of how near that one is split: so
	;its four are its own shape by when they are let go of for it
	+root_level (dec +chunk_levels) +roots ''((-1 -1) (0 -1) (-1 0) (0 0)) +quads ''((0 0) (1 0) (0 1) (1 1))
	+cover_level 1 +morph_from (n2d 0.6) +morph_to (n2d 0.95) +morph_never (n2d 1000000000)
	;how far a job behind the eye counts, past any ahead; and how many
	;bytes of meshes are kept at most, the furthest not drawn let go of
	+behind (n2d 100000) +cache_most 160000000
	;how far ahead of any land the pieces of the road are
	+road_first (n2d 1000000)
	;the view, behind this car: how far behind it the eye is and how high,
	;how far ahead of it it looks and how high, along the way it goes, and
	;how fast the view eases to that way
	+chase_back (n2d 6.5) +chase_over (n2d 2.1) +chase_ahead (n2d 20) +chase_look (n2d 0.9) +look_ease (n2d 10)
	;driven by hand: the pointer across the picture is the steering wheel,
	;its middle straight, a little either side of it still, gentle near the
	;middle and more towards the edges, of the cube of how far out, as far
	;as the front wheels turn so far out from the middle, of the way to the
	;picture's edge, so a small hand steers, less the faster the car goes,
	;so the hand that takes a hairpin only eases it round a fast bend, and
	;as fast as they turn; the left button the throttle and the right the brake,
	;each all the way down or up in a fifth of a second, and neither the speed
	;it had held, so much more throttle a m/s under it; how long after the
	;pointer leaves the picture it is let go of; the short steps the car
	;moves on in, handling.inc; how far its middle keeps from the road's
	;edge, half its width, and scraping along it, how much of its speed it
	;loses a second and how fast it turns to run with the road; how near
	;across another car it is not passing it; half its width, the car's
	;width and length to another, race.inc
	+dead (n2d 0.06) +wheel_reach (n2d 0.3) +steer_expo (n2d 0.8) +steer_lock (n2d 0.25) +steer_least (n2d 0.04) +steer_fade (n2d 18)
	+steer_rate (n2d 0.7)
	+left_button 1 +right_button 4 +pedal_rate +double_5 +hold_gain (n2d 0.3) +pointer_gone 150000 +handle_step (n2d 0.004)
	+wall_scrub (n2d 0.8) +wall_turn +double_4
	;how fast a button held swings the foot, of its -1 to 1 a second: at
	;first, how much faster each second it is held, and at most, race.inc's
	;+foot_most, so a tap is a nudge and a hold a stamp
	+swing_least +double_1/2 +swing_grow (n2d 3.5)
	;the auto pilot steering, the hand on its pedals, race.inc,
	;(race-drive): the pointer over the picture across, x, -1 to 1, where
	;across the road the car keeps, all the way to an edge so far out
	;either side of the middle, the road's middle in the middle, the buttons
	;the throttle and the brake, (point-pedals)
	+point_reach (n2d 0.8)
	;this car's paint and second colour
	+my_livery (floats (n2f 0.04) (n2f 0.04) (n2f 0.045) (n2f 0.9) (n2f 0.08) (n2f 0.06))
	;the rungs of detail, lib/gpu/detail.inc, (Details), the least of it
	;first, till a config saved says where it was.
	;The CPU's, what building a frame takes: the coarsest level of land,
	;(land-size), whose chunks draw their trees, and how near a chunk is
	;split, of its size. The GPU's, what a pixel takes: how far the road's
	;grain reaches, how much sheen, how far the grass's dapple reaches, of
	;all the way, whether the sun's map shades it, and how many sub-frames
	;a frame is the mean of, lib/gpu/sub_frames.inc: the sun's shade, the cars' too,
	;kept till the last, the sub-frames before it, two of them kept after
	;the road's grain and sheen and the grass's dapple go. How much less
	;each is is shown, and the rungs it ended on kept, drive.tre. The frames
	;a second it keeps to, nearer the 60 the GUI shows than the band of
	;lib/gpu/detail.inc
	+detail_under 55 +detail_over 60
	+cpu_rungs ''((2 1.7) (2 1.4) (1 1.4) (1 1.15) (0 1.15))
	+gpu_rungs ''((1.0 1.0 1.0 1 4) (1.0 1.0 1.0 1 3) (1.0 1.0 1.0 1 2) (0.5 1.0 0.5 1 2) (0.5 0.0 0.5 1 2) (0.5 0.0 0.5 1 1)
		(0.0 0.0 0.0 1 1) (0.0 0.0 0.0 0 1))
	detail :nil grain_reach +double_1 sheen_on +double_1 dapple_reach +double_1 sun_on :t sub_frames 1
	trees_to 2 split_at (n2d 1.7)
	;how far below the eye the headlights are, how much of night it is when
	;they come on, and how quickly they come on full
	+lamp_under (n2d 0.9) +lamps_from (n2d 0.15) +lamps_rise (n2d 3)
	;the sun's map, lib/gpu/sun.inc: how high the sun is, of the way to it,
	;under which it casts no shade; how many pixels across, how far across
	;the land, how deep along the sun's way, and how far ahead of the eye
	;its middle is, of its size; it is drawn again once its middle has
	;moved so far, the sun has turned, the cos of it, or so long has gone;
	;the map, and where its middle was, the sun's way, and when, as it was
	;last drawn
	;how far out from a face the map is looked up, in its pixels, so a face
	;slanted along the light is not in its own shade, (sun_push)
	+sun_push (n2d 1.5)
	;its pixels across: 4096, the most a Raspberry Pi 4's GPU draws into
	+sun_low (n2d 0.08) +sun_texels 4096 +sun_size (n2d 610) +sun_deep (n2d 1500) +sun_ahead (n2d 0.48)
	+sun_moved (n2d 90) +sun_turned (n2d 0.99996) +sun_every 3000000 +sun_looked (n2d 0.866)
	;the cars' sun map, near.shader, the cars alone, drawn each frame as they
	;move by the GPU as a pass when it draws the sun's: how many pixels
	;across, how far across and deep, and how far ahead of the eye of its
	;size its middle is; and a picture of nothing for frames not drawn so
	+near_texels 2048 +near_size (n2d 40) +near_deep (n2d 120) +near_ahead (n2d 0.45) near_blank :nil
	;the fine map, near.shader, a box of the near one as tight round the car
	;nearest the eye as it can be, (car-nearest), drawn as it is: its pixels
	;across, how far across, the most the car is across seen from the sun,
	;5.8, in the box's fine middle, its inner 0.8, and how deep, its shade
	;thrown by the lowest sun in it; its middle how far up from the car's
	;foot, and it moves with the car, not a pixel at a time, so the car
	;stays still in it and the steps of its shade's edge do not crawl
	+fine_texels 2048 +fine_size (n2d 8) +fine_deep (n2d 40) +fine_up (n2d 0.5)
	sun_map :nil sun_drawn_at (doubles +double_0 +double_0 +double_0)
	sun_drawn_way (doubles +double_0 +double_0 +double_0) sun_drawn_time 0
	sun_drawn_look (doubles +double_0 +double_0)
	;when the GPU draws the frames, the sun's map is a pass of the frame
	;that wants it, drawn on the GPU and kept there, nothing read back,
	;(:frame): the pass to give, (lens pass), the view the one drawn was
	;drawn with, and was the GPU drawing them when it was
	sun_pass :nil sun_gpu_lens :nil sun_gpu_was :nil
	;each of the last few maps' views and the eye each was drawn from
	sun_eyes (list)
	;how long the car's clutch is out as it changes up; its top speed, grip,
	;braking and pulling away, and its line, are line.inc's. From a start in
	;the middle of the road, its line is taken up over +line_merge, race.inc
	+clutch_time (n2d 0.1)
	;the engine's pitch, of its loop's own, under which it changes down,
	;and at its idle; how fast the pitch follows the revs, and with the
	;clutch out, quicker, a swift change
	+pitch_down (n2d 0.9) +pitch_idle (n2d 0.62) +pitch_follow (n2d 14) +pitch_shift (n2d 40)
	;braking for a bend it changes down to the gear of the slowest of the
	;bend ahead, how far ahead it looks, in samples: the highest gear with
	;the revs there no more than this much of where it changes up, room to
	;pull out; a change down at a time, this long apart, once it has slowed
	;to this much of the top of the gear below, so it never screams, its
	;clutch out as briefly, and the engine on the overrun this much as loud
	+bend_ahead 100 +bend_room (n2d 0.85) +down_gap (n2d 0.25) +down_room (n2d 0.95)
	+down_clutch (n2d 0.06) +engine_overrun (n2d 0.75)
	;how sharp the line bends, 1 over its radius, that no gear is changed
	;in, the car held in its gear round the bend
	+shift_k (n2d 0.005)
	;the other cars: how many on the grid in front, race.inc's grid, this
	;car the last; how long a car is, the least and most of the gap each keeps to
	;the one in front, more by a time's worth of speed, how much it breathes
	;in and out, how fast at the least and the most, the gap it never comes
	;inside, past which its own breathes, and how hard a car closes up to
	;it; this car's eye from the middle of the one in front, its gap past
	;the nearest it ever comes, its time's worth, how much it breathes and
	;how fast, that nearest; how far
	;off one is drawn at all, how far past a side of the view, and how near
	;for its finest mesh and its next; how far apart its axles are, and how
	;far along its path either side of a car its way along it is taken,
	;how many times the angle its front wheels steer to is shown, as the
	;true one is too small to see, and the most a wheel is shown to turn
	;in a frame, under half a spoke's turn, so its ten spokes are seen to
	;turn on and not jump about at speed as they would
	+cars 7
	+gap_least (n2d 0.5) +gap_most (n2d 3.5) +breath_slow (n2d 0.25) +breath_fast (n2d 0.7)
	+eye_gap (n2d 1.5) +eye_rate (n2d 0.2)
	+cars_reach (n2d 1500) +car_seen (n2d -3.5) +car_fine (n2d 40) +car_coarse (n2d 160)
	;from where to where a car is brought to the level coarser's shape, of
	;the way to where that takes its place, car_vertex.shader
	car_morphs (list (doubles (* +morph_from +car_fine) (* +morph_to +car_fine))
		(doubles (* +morph_from +car_coarse) (* +morph_to +car_coarse))
		(doubles +morph_never (+ +morph_never +double_1)))
	;how much of its speed this car driven by hand loses a second touching
	;one side by side
	+touch_scrub +double_1/2
	+wheelbase (n2d 3.6) +steer_show +double_3
	;the colours of the cars, each its paint and its second colour
	+liveries ''(((0.72 0.02 0.02) (0.95 0.95 0.95)) ((0.02 0.07 0.40) (0.95 0.75 0.05))
		((1.0 0.42 0.02) (0.03 0.35 0.85)) ((0.0 0.52 0.48) (0.04 0.04 0.05))
		((0.74 0.75 0.78) (0.0 0.55 0.55)) ((0.95 0.78 0.02) (0.05 0.05 0.06))
		((0.0 0.28 0.14) (0.85 0.85 0.85)))
	;km/h in a m/s, for the line of status
	+kmh (n2d 3.6)
	;the sounds, media/sounds/engines/race_*.wav and media/sounds/crowds/: their rate,
	;the least ahead of what is heard their stream is written, more as the
	;frames are slower, (audio-stream-lead), how loud the
	;engine's loop is made as it loads; the engine going, how much quieter
	;with the clutch out, how much louder in a tunnel, its echo off the
	;walls there, how much and how many samples late; how fast its loudness
	;follows; its wobble, how much and how fast, and how fast its two heads
	;in the loop fade from one to the other; a sound at a place, a spot: how
	;far from it it is half as loud, how much as loud while the eye is in a
	;tunnel, how often its loudness and side are made those of where the eye
	;is, and the pan of a side all of it; the crowds, one on each stand, a
	;cheer loud as the car comes to it: how loud, how far out past the road's
	;edge and how high up its steps its crowd is heard from, how many
	;samples long a stand with the longest cheer is, as long as the start's,
	;and how many seconds the quick cheers take to rise to half as loud
	+sfx_rate 22050 +sfx_ahead 1100 +sfx_peak (n2d 14000)
	+engine_loud (n2d 0.45) +engine_clutch (n2d 0.55) +engine_tunnel (n2d 1.6)
	+echo_loud (n2d 0.45) +echo_late (n2d 1300) +sfx_follow (n2d 6)
	+wobble (n2d 0.012) +wobble_rate (n2d 4.4) +heads_rate (n2d 1.4)
	+spot_half (n2d 120) +spot_tunnel (n2d 0.6) +spot_every 100000 +pan_most (n2d 255)
	+cheer_loud (n2d 0.7) +cheer_aside (n2d 14) +cheer_up (n2d 2) +cheer_longest (n2d 80) +cheer_quick (n2d 0.7)
	;a second, of (pii-time)
	+second (n2d 1000000) +channel_most (n2d 255)
	;the map, the circuit's plan, ./plan.inc, drawn by lib/race/plan.inc:
	;how big, of the picture's height, how far in from the corner, the
	;margin round the plan, pixels, its back, as many faint layers as it is
	;feathered over at its edge, the colour of each, and of the eye and the
	;cone of its look, how long and how wide; how many frames between
	;redrawing the eye
	+map_part 3 +map_in 10 +map_margin 10.0 +map_feather 10 +map_back 0x0c000000
	+map_cone 20.0 +map_cone_wide 0.45 +map_eye 0xff101010 +map_look 0x70ffd040
	+map_eye_rim 0xfff4f4f4 +map_car_rim 0xff202020 +map_every 6
	;the circuit's plan as it is fitted to the map, (plan-fit), its corner
	;in the world, and how big the map is
	map_plan :nil map_fit '(1.0 0.0 0.0) map_lo (list +double_0 +double_0) map_px (/ (second +small) +map_part)
	;the circuit, :nil while a child makes it, its seed, and how far round
	;it the ride is; and where round the first the ride was when the app
	;closed, and was it held, to be there again as it comes
	circuit :nil seed 0 ride +double_0 ride_was -1 riding_was :t
	;the chunks known, by key: (state mid kind level x z box bytes trees),
	;its trees' mesh the number after its own, :t if it has trees; state
	;:out while a child makes it, :mesh once it is the render's; the
	;keys of those asked by their mesh numbers; the bytes of the meshes
	chunks (Fmap 101) outs (Fmap 101) mesh_bytes 0
	;the eye, its ways, and the view's sides
	eye (doubles +double_0 +double_0 +double_0) forward (doubles +double_0 +double_0 +double_1)
	right (doubles +double_1 +double_0 +double_0) up (doubles +double_0 +double_1 +double_0)
	;the day: how many times slower it goes than lib/gpu/day.inc's, so the
	;light is much the same for a lap; where in it it started, where it is,
	;when a hand last had its slider, and what it is, (day-state)
	+day_slow (n2d 8)
	day_start +double_0 day_at +double_0 day_dragged 0
	sun_at (doubles +double_0 +double_1 +double_0) moon_way (doubles +double_0 +double_1 +double_0)
	sun sun_at haze (doubles +double_1 +double_1 +double_1) above haze daylight haze shine haze night +double_0
	select :nil id :t render :nil jobs :nil frames 0 since (pii-time) began (pii-time) moved (pii-time)
	given 0 frame_took 0 due 0
	want +small size +small shown :nil
	music :nil music_on :t
	;is the ride held still
	riding :t
	;who drives this car: the auto pilot, :auto, the hand steering and the
	;auto pilot's pedals, :steer, or the hand all of it, :drive; where the
	;pointer is on the picture, across and up, -1 to 1, :nil off it, the buttons held,
	;and when it left; how far across the road the car is, its way from
	;the world's x, how fast it slides to its right, how fast it turns,
	;how far its front wheels are steered, its throttle and its brake; how
	;far off its line it was as the auto pilot took it again, and where
	;round; how far its wheels have turned, and where it is, its ways; and,
	;with the hand on the auto pilot, how sharp a bend it is steering and
	;the speed it keeps in the middle band, how far it pulls its line to
	;the right, -1 to 1, how far across the road it goes a metre round it,
	;and the path it planned last
	mode :auto stick :nil pressed 0 left_at 0 held +double_0
	;where the buttons have put this car's foot, -1 to 1, (point-pedals),
	;and how long one has been held, so the longer the faster it swings
	foot_want +double_0 foot_held +double_0
	;this car driven by hand touching another, so a touch held is one
	hand_touching :nil
	;the modes, in the order of their buttons
	+modes ''(:auto :steer :drive :train)
	;watching the drivers trained race, :train, the race the training kept,
	;train.lisp, played back, the training started and stopped from the
	;Telemetry app: ms in a second; the race's cars, their
	;names and colours, the seed of its circuit, its last two frames and
	;when the last came; the car followed, the name of the one that won it;
	;this car's colours
	+live_ms (n2d 1000)
	;a race's way, 1000ths of a turn, in radians
	+live_turn (/ +double_2pi (n2d 1000))
	;the race kept: the file, the race read whole, what it said in order,
	;where it is played to, (next t0), when it plays again, and when the
	;file was last written, so a new one is read and played from its start
	+race_file "apps/demos/drive/race.lz4" +reel_rest 5000000
	live_race (list) live_reel :nil live_reel_at 0 live_reel_made 0
	live_names (list) live_argbs (list) live_seed 0 live_frames (list) live_play :nil live_seen 0
	;the race played this far behind its newest frame, ms, eased toward it
	;so far a second at most, ms, and the frames kept; frames stopped this
	;long, microseconds, and the cars rest
	+live_delay (n2d 500) +live_drift (n2d 2000) +live_kept 12 +live_stale 1500000
	live_follow :nil my_colours +my_livery
	;the colour of this car and of each other, as the race says them, of
	;livery.inc's +livery_argbs
	my_argb (first +livery_argbs) car_argbs (slice +livery_argbs 1 -1)
	;what the game shows said to any that watch it, ./cast.inc, a Telemetry
	;app as a pit's monitor: the run it is, this app's race's cast and its
	;clock
	my_run :nil my_cast :nil my_clock +double_0
	;this game's session, a code none other has, and how many races it has
	;begun, each race's code the two, (cast-start)
	my_session (hex-encode (random-bytes 4)) my_races 0
	;the drivers trained, train.lisp's, read at each grid: the file, each
	;other car's brain, :nil the rule's, and this car's in auto, the best's
	+drivers_file "apps/demos/drive/drivers.tre" car_brains (list) my_brain :nil
	;the step a driver is driven at, the step it learnt at, train.inc's
	;+trial_dt: a frame as many of them as its time takes, so a slow frame
	;drives no car further at a time than its driver knows
	+driver_step (/ +double_1 (n2d 30))
	;the colours of the roster's drivers, each its own, the training's, in
	;the roster's order
	driver_argbs (list)
	across +double_0 angle +double_0 slide +double_0 yaw +double_0 steer +double_0 throttle +double_0 brake +double_0
	my_spin +double_0 me :nil
	me_at (doubles +double_0 +double_0 +double_0)
	;the land's chunks of the last frame, (land-cover), for (config-save)
	land_drawn (list)
	;the car's gears, race.inc's *gear_tops*, the engine's pitch at each's
	;top, where it changes up, low in the low gears and higher in each, the
	;top end held longer the faster it goes
	*gear_pitches* (map (const n2d) '(1.55 1.6 1.63 1.66 1.68 1.7 1.72 1.75))
	;the car: its speed plan round the circuit, its line across the road
	;and how sharp the line bends, at each sample, how far it has gone since the grid, the way the view looks, its speed,
	;its gear, how long its clutch is still out, its engine's pitch now,
	;whether it is braking, and how long since it last changed down
	plan :nil line :nil line_ks :nil ridden +double_0 heading :nil speed +double_0 gear 0 clutch +double_0 pitch +pitch_idle braking :nil shifted +double_0
	;the other cars, in front of this one, the nearest first: each (round
	;speed gone spin skill side colours gap rate breath shift), how far round it
	;is, its speed, how far it has gone since the grid, how far its wheels
	;have turned, how quick it is of the plan, how far it was across the
	;line on the grid, its paint and second colour, floats, the least gap
	;it keeps, how fast it breathes and where in its breath it is, and how
	;far it has moved over off its line to leave this car room; and
	;where in its breath this car's eye is
	cars (list) race :nil my_car :nil
	;the sounds: the stream the engine is written to, its loop and the
	;kernel that plays it at a pitch, where its heads are up to and how
	;loud it is now, the phases of its wobble and of its heads' fade; the
	;cheers, played by the audio service; the crowds, each a place round
	;the circuit and where its crowd is; the spots going, each its voice,
	;its place, how loud it is there, how loud it was last made and its
	;kind, and when they were last changed
	sound_stream :nil sound_fed 0 engine_pcm :nil resampler :nil engine_at +double_0 engine_gain +double_0
	wobble_at +double_0 heads_at +double_0
	cheers (list) crowds (list) spots (list) spots_changed 0
	*config* :nil +config_version 100 +config_file (cat (get :home *env*) "drive.tre")
	;centimetres to the metre, :eye and :look
	+config_cm (n2d 100)
	;the circuit of a drive.tre with none, and of a name of none, a good one
	+circuit_first "boring")

(defun map-canvas (px)
	; (map-canvas px) -> canvas
	;a canvas for the map, px each way, clear, its edges smooth
	(.-> (Canvas px px) (:fill 0) (:set_canvas_flags +canvas_flag_antialias) (:swap +swap_write)))

(defun make-canvas (size)
	; (make-canvas size) -> canvas
	;only ever shown, every frame of it the render's, so it has no pixmap,
	;+canvas_flag_free: the render draws the nodes' frames on its own
	;pixels and gives the canvas the texture. Every pixel of a frame is
	;drawn, so it is opaque; black till the first
	(bind '(w h) size)
	(.-> (Canvas w h 1 +canvas_flag_free)
		(:set_flags +view_flag_opaque +view_flag_opaque)))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Drive" (+sym_close +sym_max +sym_min) +event_close)
	;the circuit, by its name, any name, the music, and how it goes, the
	;song last, cut off where the row ends, so the row is never wider than
	;the frame
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-textfield *name* (:paper +argb_white :font :font_body :hint_text "any name..." :clear_text "" :min_width 110)) :connect +event_name)
		;the ride, held and let go, the music's buttons after; the bars of
		;tools each the other toolbar colour from the last, so each stands
		;out as a tool of its own
		(ui-tool-bar *ride* ()
			(ui-buttons (+sym_filled_circle) +event_ride))
		;who drives: the auto pilot, the hand steering, or the hand all of it
		(. (ui-radio-bar *mode* (+sym_auto +sym_route +sym_select +sym_media_live) (:paper :paper_toolbar2)) :connect +event_mode)
		(ui-tool-bar *music* ()
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_prev))
		(ui-label *status* (:text "..." :font :font_body)))
	;the time of day, which goes on, and is dragged to another
	(. (ui-slider *day* (:value 0 :maximum 1000 :portion 1 :min_height 12)) :connect +event_day)
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first +small) :min_height (second +small))
		(ui-element *canvas* (make-canvas +small))
		;the map in the top right over the picture, see through: the plan
		;of the circuit, and over it where the eye is and the way it looks
		(ui-element *map* (map-canvas (/ (second +small) +map_part)))
		(ui-element *marker* (map-canvas (/ (second +small) +map_part)))))

(ui-tool-tips *mode* '("auto pilot" "point" "drive" "training, live"))
(ui-tool-tips *music* '("prev" "play" "next"))

(defun argb (rgb)
	; (argb rgb) -> argb
	(+ 0xff000000 (reduce (lambda (a c) (+ (<< a 8) (n2i (* c +channel_most)))) rgb 0)))

;;;;;;;;;;;;;;;;
; the map
;;;;;;;;;;;;;;;;

(defun map-point (x z)
	; (map-point x z) -> (x y)
	;a place of the world on the map, fixeds
	(plan-point map_fit (- x (first map_lo)) (- z (second map_lo))))

(defun chunk-unmesh (mid trees)
	; (chunk-unmesh mid trees)
	;a chunk's meshes let go of, its own and each kind of its trees', in
	;the render and the sun's map's
	(each (lambda (id)
			(. render :unmesh id)
			(. (. sun_map :render) :unmesh id))
		(cat (list mid) (map (# (+ mid 1 %0)) (ifn trees '())))))

(defun chunks-forget ()
	; (chunks-forget)
	;every chunk let go of, the render's meshes with them; one a child is
	;making is for no one when it comes
	(. chunks :each (lambda (key (state mid & & & & & & trees))
		(if (eql state :mesh) (chunk-unmesh mid trees))))
	(setq chunks (Fmap 101) outs (Fmap 101) mesh_bytes 0))



;;;;;;;;;;;;;;;;
; the chunks
;;;;;;;;;;;;;;;;

(defun chunk-ask (key kind level x z)
	; (chunk-ask key kind level x z) -> job
	;a chunk known now, its job for the farm, and five numbers of meshes,
	;its own and each kind of its trees', their instances
	(defq mid mesh_next)
	(setq mesh_next (+ mesh_next 5))
	(. outs :insert mid key)
	(. chunks :insert key (list :out mid kind level x z :nil 0 :nil))
	(setf-> (str-alloc +chunk_size)
		(+chunk_id mid) (+chunk_kind kind) (+chunk_level level) (+chunk_seed seed) (+chunk_x x) (+chunk_z z)))

(defun unit-key (kind level)
	(cat "u" (str kind) " " (str level)))

(defun units-ask (asks)
	; (units-ask asks)
	;each kind of tree's mesh at each level of land that has trees asked
	;for, trees.inc, each drawn as every tree of that kind of a chunk
	(times +tree_kinds
		(defq kind (!))
		(times +tree_levels (push asks (chunk-ask (unit-key kind (!)) +chunk_unit (!) kind 0)))))

(defun unit-of (kind level)
	; (unit-of kind level) -> :nil | mid
	;the mesh of a kind of tree at a level, once it has come
	(and (defq known (. chunks :find (unit-key kind level))) (eql (first known) :mesh) (second known)))

(defun farm-new ()
	; (farm-new)
	;the farm of children on this machine's nodes, off this one, that make
	;a circuit's chunks, made the first time; after it the same farm, its
	;jobs dropped and its answers sent to a new mailbox, (:reply_to), so
	;nothing it was making for the last circuit comes in,
	;docs/ai_digest/render_farm.md, and its children started again: a child
	;that went of itself, having had nothing to do, would say so to the
	;mailbox of its last job, let go of, and the farm would not hear it,
	;the jobs it was given lost till its patience ran out. Each child makes
	;the circuit of the new seed as it comes
	(cond
		(jobs
			(elem-set select +select_reply (mail-mbox))
			(. (. jobs :reply_to (elem-get select +select_reply)) :restart))
		((setq jobs (Jobs (cat *app_root* "child.lisp") (elem-get select +select_task)
			(elem-get select +select_reply) (list (max 1 (dec (length (lisp-nodes :t))))) :t)))))

(defun road-mix (vs s)
	; (road-mix vs s) -> double
	;a value of each sample so far round, (race-mix)
	(race-mix race vs s))

(defun road-at (s across)
	; (road-at s across) -> doubles
	;where on the road so far round and across, (race-at)
	(race-at race s across))

(defun grid-side (slot)
	; (grid-side slot) -> double
	;how far across from the road's middle the slot of the grid is, so far
	;back from the first, a side a row
	(if (= (logand slot 1) 0) (race-grid-side race) (neg (race-grid-side race))))

(defun road-angle (s)
	; (road-angle s) -> double
	;the way the road goes so far round, (race-angle)
	(race-angle race s))

(defun road-up (s across)
	; (road-up s across) -> doubles
	;up from the road so far round and across, (race-up)
	(race-up race s across))

(defun marker-draw ()
	; (marker-draw)
	;where the eye is on the map, a black dot, and the way it looks, a cone,
	;seen through, and each other car a dot of its paint, each ringed so it
	;stands out on the road, cleared and drawn again
	(bind '(x y) (map-point (first me_at) (third me_at)))
	(bind '(lo_x lo_z) map_lo)
	(defq fx (n2q (first forward)) fy (n2q (third forward)) l (sqrt (+ (* fx fx) (* fy fy))))
	(if (> l 0.0) (setq fx (/ fx l) fy (/ fy l)))
	(defq tip_x (+ x (* fx +map_cone)) tip_y (+ y (* fy +map_cone))
		sx (* (neg fy) (* +map_cone +map_cone_wide)) sy (* fx (* +map_cone +map_cone_wide)))
	(.-> *marker* (:fill 0)
		(:set_color +map_look)
		(:fpoly 0.0 0.0 +winding_none_zero (list (path x y (+ tip_x sx) (+ tip_y sy) (- tip_x sx) (- tip_y sy)))))
	(when circuit
		(each (lambda (car)
				(defq at (road-at (elem-get car +car_s) (elem-get car +car_across)) colours (elem-get car +car_colours))
				(plan-dot *marker* map_fit (- (first at) lo_x) (- (third at) lo_z)
					(argb (nums-convert (slice colours 0 3) (doubles))) +map_car_rim))
			cars))
	(plan-dot *marker* map_fit (- (first me_at) lo_x) (- (third me_at) lo_z) +map_eye +map_eye_rim)
	(. *marker* :swap +swap_write))

(defun map-back (size)
	; (map-back size)
	;the map's dark back, its edge feathered into the frame behind it, not
	;cut: +map_feather rounded squares, each a pixel inside the one before,
	;and as faint, so it darkens from none at its edge to all of it inside
	;the margin round the plan
	(. *map* :set_color +map_back)
	(each! (lambda ()
			(defq in (n2q (n2d (!))) r (n2q (n2d (- (+ +map_feather 2) (!)))))
			(. *map* :fpoly 0.0 0.0 +winding_none_zero (list (path-gen-rect in in (- size in) (- size in) r r (path)))))
		'() 0 +map_feather))

(defun map-draw ()
	; (map-draw)
	;the plan of the circuit on the map, fitted to it, on a dark back,
	;./plan.inc, drawn the once for a circuit
	(unless (and map_plan (= (elem-get map_plan 5) seed))
		(setq map_plan (cat (circuit-plan circuit) (list seed))))
	(setq map_fit (plan-fit map_plan map_px map_px +map_margin) map_lo (elem-get map_plan 4))
	(. *map* :fill 0)
	(map-back (n2q (n2d map_px)))
	(plan-draw *map* map_plan map_fit)
	(. *map* :swap +swap_write)
	(marker-draw))

(defun map-place ()
	; (map-place)
	;the map's two canvases in the top right of the picture, in front of
	;it, (:add_front): a child added is put at the back, behind the rest.
	;A part of the picture's height: made again of that size when the
	;picture is another size, and the plan drawn again on it
	(bind '(w h) size)
	(defq px (/ h +map_part))
	(when (/= px map_px)
		(. *map* :sub) (. *marker* :sub)
		(setq *map* (map-canvas px) *marker* (map-canvas px) map_px px)
		(if circuit (map-draw)))
	(each (lambda (view)
			(. *backdrop* :add_front view)
			(. view :change (- w px +map_in) +map_in px px))
		(list *map* *marker*)))

;;;;;;;;;;;;;;;;
; the circuit
;;;;;;;;;;;;;;;;

(defun ride-start (c)
	; (ride-start c) -> double
	;where round a circuit the ride starts, the last slot of the grid, the
	;start line seen ahead past the other cars
	(defq round (. c :find :length)
		at (- (* (n2d (. c :find :start)) (. c :find :step)) +grid_front (* (n2d +cars) +grid_gap)))
	(if (< at +double_0) (+ at round) at))

(defun crowds-of (c)
	; (crowds-of c) -> ((sample place share armed) ...)
	;a crowd on each stand, (chunk-stands), or one for the two of a place
	;with a stand each side: the sample of its first end, the place of its
	;middle it is heard from, +cheer_aside out past the road's edge on its
	;side, or the road's middle for the two, and +cheer_up over it; how long
	;it is, a share of +cheer_longest, the longer the longer its cheer; and
	;whether it is to cheer as the car comes to it, (crowds-cheer)
	(bind '(xs zs hs txs tzs) (map (# (. c :find %0)) '(:xs :zs :hs :txs :tzs)))
	(defq n (length xs) runs (list)
		reach (+ (* (. c :find :width) +double_1/2) +cheer_aside))
	(each (lambda (flags side)
			;each run of a stand's samples, from a sample of none, so one
			;round the circuit's end is whole
			(defq none -1 from :nil to :nil)
			(times n (and (< none 0) (<= (elem-get flags (!)) +double_0) (setq none (!))))
			(when (>= none 0)
				(times (inc n)
					(defq k (% (+ none (!)) n))
					(cond
						((> (elem-get flags k) +double_0) (setq to k) (or from (setq from k)))
						(from
							(if (defq twin (some (lambda (run) (and (= (first run) from) (= (second run) to) run)) runs))
								(elem-set twin 2 0)
								(push runs (list from to side)))
							(setq from :nil))))))
		(chunk-stands c) '(1 -1))
	(map (lambda ((i0 i1 side))
			(defq long (% (+ (- i1 i0) n) n) m (% (+ i0 (/ long 2)) n) d (* (n2d side) reach)
				tx (elem-get txs m) tz (elem-get tzs m))
			(list i0 (doubles (- (elem-get xs m) (* tz d)) (+ (elem-get hs m) +cheer_up) (+ (elem-get zs m) (* tx d)))
				(min +double_1 (/ (n2d (inc long)) +cheer_longest)) :t))
		runs))

(defun spot-play (sound place loud kind)
	; (spot-play sound place loud kind)
	;a sound of the audio service played from a place, as loud as loud
	;there, of a kind, :cheer say; its loudness and side made those of
	;where the eye is at once, (spots-move)
	(when (> (ifn (defq voice (audio-play-rpc sound 0 +double_0)) 0) 0)
		(push spots (list voice place loud +double_0 kind))
		(setq spots_changed 0)))

(defun spot-loud? (kind)
	; (spot-loud? kind) -> :nil | spot
	;a spot of the kind going that was last made more than half as loud as
	;it is at its place
	(some (lambda (spot) (and (eql (elem-get spot 4) kind) (> (elem-get spot 3) (* (elem-get spot 2) +double_1/2)) spot))
		spots))

(defun spots-move (inside)
	; (spots-move inside)
	;each spot going, now and then, as loud as the eye is near its place, the
	;fainter the further, every one quieter while the eye is in a tunnel,
	;inside, and from the side of the way the eye looks its place is on; let
	;go of once it has ended
	(and (nempty? spots) (> (- (defq now (pii-time)) spots_changed) +spot_every)
		(defq muffle (if inside +spot_tunnel +double_1))
		(setq spots_changed now spots (filter (lambda (spot)
				(bind '(voice place loud &ignore) spot)
				(defq to (nums-sub place eye) far (/ (sqrt (nums-dot to to)) +spot_half)
					side (/ (nums-dot to right) (max +double_1 (sqrt (nums-dot to to))))
					heard (/ (* loud muffle) (+ +double_1 (* far far))))
				(elem-set spot 3 heard)
				;kept unless it has ended, a reply too slow to come is :nil
				(/= (ifn (audio-change-rpc voice 0 (n2i (* side +pan_most)) heard) 0) -2))
			spots))))

(defun crowds-cheer ()
	; (crowds-cheer)
	;a cheer from each crowd that is to cheer once its stand's first end is
	;so close ahead that the cheer is loud as the car comes to it: of the
	;cheers, shortest first, one as long as its stand is of +cheer_longest,
	;started as long before as that cheer takes to rise at the car's speed;
	;a spot at its crowd, but not while another cheer is still more than
	;half as loud, it waits till that one is quieter. Each is to cheer
	;again once the car is past it
	(defq step (. circuit :find :step) round (. circuit :find :length) many (length cheers))
	(each (lambda (crowd)
			(bind '(i place share armed) crowd)
			(defq ahead (- (* (n2d i) step) ride) ahead (- ahead (* round (floor (/ ahead round)))))
			(cond
				((> ahead (* round +double_1/2)) (elem-set crowd 3 :t))
				((and armed (> many 0))
					(bind '(sound rise) (elem-get cheers (n2i (floor (+ (* share (n2d (dec many))) +double_1/2)))))
					(when (and (<= ahead (* speed rise)) (not (spot-loud? :cheer)))
						(elem-set crowd 3 :nil)
						(spot-play sound place +cheer_loud :cheer)))))
		crowds))

(defun drivers-load ()
	; (drivers-load)
	;the user's roster, drivers.tre, Telemetry's Drivers tab, the first
	;+cars and one, in its order: a car on the grid for each but the last,
	;the first on pole; this car, at the back, in auto by the last
	(defq kept (if (defq f (file-stream +drivers_file)) (tree-load f)) brains (list))
	(setq driver_argbs (list))
	(and (list? kept) (= (length kept) 5)
		(each (lambda ((& & description kind params & & argb &ignore))
				(when (<= (length brains) +cars)
					(push brains (race-brain (nn-model description kind) params))
					(push driver_argbs argb)))
			(elem-get kept 3)))
	(setq my_brain (if (nempty? brains) (last brains))
		car_brains (if (nempty? brains) (slice brains 0 -2) (list))))

(defun argb-name (argb)
	; (argb-name argb) -> str
	;a car named by its colour, livery.inc's +livery_names
	(if (defq i (find argb +livery_argbs)) (elem-get +livery_names i) "Car"))

(defun me-name ()
	; (me-name) -> str
	;the user's name, who drives this app's car, "You" if there is none
	(ifn (get :user *env*) "You"))

(defun cast-begin ()
	; (cast-begin)
	;this app's race said begun, to any that watch it, the others named by
	;their colours and this car by its user's name, a race of no laps; not
	;while it plays the race the training kept, which is said as it plays
	(unless (eql mode :train)
		(setq my_clock +double_0 my_races (inc my_races)
			my_cast (cast-start my_run (. *name* :get_text) 0 race
				(cat (map (const argb-name) car_argbs) (list (me-name)))
				(cat car_argbs (list my_argb)) (length cars) (cat my_session "-" (str my_races))))))

(defun cast-on (dt)
	; (cast-on dt)
	;this app's race on as long as it goes, a frame of it said each quarter
	;second, those come to watch told all
	(cond
		((or (eql mode :train) (not my_cast) (not riding)) (watch-poll my_run))
		(:t (setq my_clock (+ my_clock dt))
			(cast-laps my_cast (elem-get race +race_cars) my_clock)
			(cast-frame my_cast race my_clock (day-clock day_at)))))

(defun live-colours (argb)
	; (live-colours argb) -> floats
	;the livery of a colour a race says, livery.inc's +livery_argbs, black
	;this car's
	(defq j (find argb +livery_argbs))
	(cond
		((or (not j) (= j 0)) +my_livery)
		(:t (bind '(paint second) (elem-get +liveries (% (dec j) (length +liveries))))
			(apply (const floats) (map (const n2f) (cat paint second))))))

(defun hand-mode? ()
	; (hand-mode?) -> :t | :nil
	;this car driven by the user's hand, steered or driven
	(find mode '(:steer :drive)))

(defun grid-argbs (n)
	; (grid-argbs n) -> (mine (argb ...))
	;the colours of a grid of this car and n others: this one black if it
	;is driven by hand, it is the user; else its driver's, the roster's
	;last, black if it has none; each other car its driver's, the roster's
	;in order, (livery-take). A driver's colour is its own wherever it is
	;shown, Telemetry's too, (livery-grid)
	(defq mine (cond
			((hand-mode?) (first +livery_argbs))
			((and (nempty? driver_argbs) (last driver_argbs)))
			((first +livery_argbs)))
		used (list mine))
	(list mine (map! (lambda ()
			(livery-take used (if (< (!) (dec (length driver_argbs))) (elem-get driver_argbs (!)))))
		'() 0 n)))

(defun cars-grid ()
	; (cars-grid)
	;the race's cars on the grid in the roster's order, its first on pole,
	;the last this one at the back, the eye behind it seeing them all: in
	;auto driven by the roster's last, driven by hand in its place; a car
	;ahead of it each of the rest, (drivers-load), each in its slot,
	;+grid_gap ahead of the one behind, the slots counted from the full
	;grid's pole, a side of the road a row, still, each of a quickness, a
	;gap, a breath and colours of its own; this one keeping its eye's gap
	;live, the training's race played, every car it raced, whatever the roster
	(drivers-load)
	(defq n (if (eql mode :train) +cars (length car_brains)))
	;the colours: each car its driver's own, this one black driven by hand,
	;a colour taken already given the first free, (grid-argbs)
	(bind '(mine others) (grid-argbs n))
	(setq cars (map (lambda (argb)
			(defq k (inc (!)) slot (+ (- +cars n) (!)))
			(defq car (car-make (+ ride (* (n2d (- n (!))) +grid_gap))
				(grid-side slot)
				(live-colours argb)
				(+ +gap_least (* (- +gap_most +gap_least) (/ (n2d (% (* k 5) 7)) +double_6)))
				(+ +breath_slow (* (- +breath_fast +breath_slow) (/ (n2d (% (* k 3) 7)) +double_6)))))
			(elem-set car +car_breath (n2d k))
			car)
		others)
		my_car (car-make ride (grid-side +cars) (live-colours mine) +eye_gap +eye_rate))
	(race-field race (cat cars (list my_car)))
	(setq my_colours (live-colours mine) my_argb mine car_argbs others)
	(cast-begin))

(defun grid ()
	; (grid)
	;the car on the grid: still, in first, the engine at its idle, in the
	;middle of the road, the view along it at once; and the others in
	;front of it
	(setq speed +double_0 gear 0 clutch +double_0 braking :nil pitch +pitch_idle ridden +double_0 heading :nil
		angle (road-angle ride) slide +double_0 yaw +double_0 steer +double_0
		throttle +double_0 brake +double_0)
	;its slot across the road the last of the grid's
	(cars-grid)
	(setq across (grid-side +cars)))

(defun bar-show ()
	; (bar-show)
	;the toolbar's row laid out again, a button's symbol and so its width
	;changed
	(.-> *window* :layout :dirty_all))

(defun ride-show ()
	;the ride's button a filled circle while it goes, to hold it, a circle
	;while it is held: not the music's play and pause
	(defq button (first (. *ride* :children)))
	(. button :set_text (num-to-utf8 (if riding +sym_filled_circle +sym_circle)))
	(def button :tip_text (if riding "hold the ride" "ride on"))
	(bar-show))

(defun circuit-set (name)
	; (circuit-set name)
	;the circuit of a name, from its start; every chunk of the last let
	;go of, and its farm's jobs, its answers new, (farm-new), and the
	;circuit asked of a child, made there with its line, as the app goes on,
	;(circuit-came). The circuit it is on again, or is being made, only
	;back to its start, all of it kept
	(cond
		((= (circuit-seed name) seed)
			(when circuit
				(setq ride (ride-start circuit))
				(grid)))
		(:t (setq circuit :nil seed (circuit-seed name))
			(chunks-forget)
			(farm-new)
			;its name in the field, and kept, to start on it next time,
			;drive.tre
			(. *name* :set_text name)
			(scatter *config* :circuit name)
			(. jobs :add (list (chunk-ask "c" +chunk_circuit 0 0 0))))))

(defun circuit-came (sent)
	; (circuit-came sent)
	;the circuit a child made, with its line, as a tree, child.lisp: its
	;land's functions made again here, its map drawn, the ride on it, where
	;it was when the app closed if it is the first, then each kind of
	;tree's meshes and the pieces of the road asked for. A name of no
	;circuit, the first of the app's in its place
	(cond
		((empty? sent)
			(unless (= seed (circuit-seed +circuit_first))
				(circuit-set +circuit_first)))
		(:t (defq c (tree-load (string-stream sent)))
			(bind '(shift hills) (. c :find :land_of))
			(. c :insert :land (circuit-land shift hills))
			(defq hs (. c :find :hs))
			(setq flat_y (/ (reduce (const +) hs +double_0) (n2d (length hs))))
			(setq circuit c race (race-make c) ride (ride-start c) crowds (crowds-of c) line (. c :find :line)
				line_ks (. c :find :line_ks) plan (. c :find :plan))
			(grid)
			(if detail (. detail :hold))
			(map-draw)
			(when (>= ride_was 0)
				(setq ride (n2d ride_was) ridden +line_merge riding riding_was ride_was -1)
				(cars-grid)
				(elem-set my_car +car_gone ridden)
				(elem-set my_car +car_across (setq across +double_0))
				(elem-set my_car +car_angle (setq angle (road-angle ride)))
				(ride-show))
			(defq asks (list))
			(units-ask asks)
			(times (/ (+ (. c :find :n) (dec +road_piece)) +road_piece)
				(push asks (chunk-ask (cat "r" (str (!))) +chunk_road 0 (!) 0)))
			(. jobs :add asks))))

(defun land-size (level)
	(* +chunk_base (n2d (<< 1 level))))

(defun land-key (level cx cz)
	(cat (str level) " " (str cx) " " (str cz)))

(defun land-split? (level cx cz)
	; (land-split? level cx cz) -> :t | :nil
	;is a chunk near enough the eye to be drawn as its four finer ones: its
	;nearest edge across the land, so every place of its four is at least
	;as far, (land-morphs)
	(when (> level 0)
		(bind '(ex & ez) eye)
		(defq size (land-size level) x0 (* (n2d cx) size) z0 (* (n2d cz) size)
			dx (max +double_0 (- x0 ex) (- ex (+ x0 size))) dz (max +double_0 (- z0 ez) (- ez (+ z0 size))))
		(< (sqrt (+ (* dx dx) (* dz dz))) (* split_at size))))

(defun land-morphs ()
	; (land-morphs) -> (doubles ...)
	;for each level, from how far across the land a chunk of it is brought
	;to the level up, and is all of it: of how near that one is split, so
	;by when it is drawn in their place they have its shape. The top level
	;never
	(map! (lambda ()
			(defq near (if (< (!) +root_level) (* split_at (land-size (inc (!)))) +morph_never))
			(doubles (* +morph_from near) (* +morph_to near)))
		'() 0 +chunk_levels))

(defun land-flat ()
	; (land-flat) -> doubles
	;how far across the land it is eased flat, land_vertex.shader: from where
	;the level after the last with trees starts to be brought to the level up
	;to half as far again past where it is, so the horizon is a flat land's,
	;where the sky's line of trees stands, and the hills past it only the
	;haze would see are the sky's
	(defq m (elem-get (land-morphs) (min (inc trees_to) (dec +chunk_levels))))
	(doubles (first m) (* +flat_past (second m))))

(defun land-made (level cx cz)
	; (land-made level cx cz) -> :nil | (key ...)
	;the chunks made already that draw a square whole: itself, else its
	;four, else theirs, two levels down at most; :nil if a part of it has
	;none. A square no longer near enough to split, passed by, has had its
	;finer ones drawn, and itself perhaps never made: they draw it till it
	;comes, with no hole meanwhile
	(defq out (list) todo (list (list level cx cz 0)) whole :t)
	(while (and whole (nempty? todo))
		(bind '(l x z d) (pop todo))
		(defq key (land-key l x z) known (. chunks :find key))
		(cond
			((and known (eql (first known) :mesh)) (push out key))
			((and (> l 0) (< d 2))
				(each (lambda ((a b)) (push todo (list (dec l) (+ (* 2 x) a) (+ (* 2 z) b) (inc d)))) +quads))
			((setq whole :nil))))
	(if whole out))

(defun land-cover (asks)
	; (land-cover asks) -> ((key ...) wanted)
	;the chunks that draw the land: down the tree from its roots, the
	;chunks near enough the eye split into their four finer ones; then up
	;it, finest first, what draws each chunk's square, its four if all of
	;them can, else itself if it has come, else what of it has. A leaf
	;that has not come is asked for, drawn meanwhile by finer ones made
	;already, (land-made), and a chunk that is split and can not be drawn
	;whole, from +cover_level up, to cover the gap meanwhile. And with
	;them, wanted, an Fmap of every chunk of the tree by its key, what it
	;draws each, for (chunks-trim) to keep
	(defq row (map (# (cat (list +root_level) %0)) +roots) rows (list row) splits (Fmap 101) covers (Fmap 101))
	(while (nempty? row)
		(defq next (list))
		(each (lambda ((level cx cz))
				(when (land-split? level cx cz)
					(. splits :insert (land-key level cx cz) :t)
					(each (lambda ((a b)) (push next (list (dec level) (+ (* 2 cx) a) (+ (* 2 cz) b)))) +quads)))
			row)
		(push rows (setq row next)))
	(reach (lambda (row)
			(each (lambda ((level cx cz))
					(defq key (land-key level cx cz) known (. chunks :find key) ready (and known (eql (first known) :mesh)))
					(. covers :insert key (cond
						((. splits :find key)
							(defq kids (map (lambda ((a b)) (. covers :find (land-key (dec level) (+ (* 2 cx) a) (+ (* 2 cz) b)))) +quads)
								keys (reduce (lambda (all (& ks)) (cat all ks)) kids (list)))
							(cond
								((every (const first) kids) (list :t keys))
								(ready (list :t (list key)))
								(:t (and (not known) (>= level +cover_level) (push asks (chunk-ask key +chunk_land level cx cz)))
									(list :nil keys))))
						(ready (list :t (list key)))
						(:t (unless known (push asks (chunk-ask key +chunk_land level cx cz)))
							(if (defq made (land-made level cx cz)) (list :t made) (list :nil (list)))))))
				row))
		rows)
	(list (reduce (lambda (all (level cx cz)) (cat all (second (. covers :find (land-key level cx cz))))) (first rows) (list))
		covers))

(defun job-far (job)
	; (job-far job) -> double
	;how soon a job is wanted, the less the sooner: the pieces of the road
	;before any land, as they are few and the land is asked for afresh as
	;the eye goes on; and of each, all those whose middle is ahead of the
	;eye, nearest first, before all those behind it; the trees' meshes
	;before all
	(defq kind (getf job +chunk_kind) x (getf job +chunk_x))
	(cond
		;the circuit itself first of all, the rest is of it
		((= kind +chunk_circuit) (- +double_0 +road_first +road_first +road_first))
		(:t (defq at (if (= kind +chunk_road)
					(road-at (* (n2d (+ (* x +road_piece) (/ +road_piece 2)))
						(. circuit :find :step)) +double_0)
					(defq size (land-size (getf job +chunk_level))
						at (doubles (* (+ (n2d x) +double_1/2) size) (second eye) (* (+ (n2d (getf job +chunk_z)) +double_1/2) size))))
				d (nums-sub at eye) far (sqrt (nums-dot d d)))
			(if (< (nums-dot d forward) +double_0) (setq far (+ far +behind)))
			(cond ((= kind +chunk_unit) (- +double_0 +road_first +road_first)) ((= kind +chunk_road) (- far +road_first)) (far)))))

(defun chunk-came (msg)
	; (chunk-came msg)
	;a chunk made: its box kept, its mesh given to the render, and its
	;trees', drawn from the next frame, unless it has been let go of
	;meanwhile; the land and the road in the sun's map too
	(defq mid (getf msg +chunk_reply_id) data (slice msg +chunk_reply_data -1)
		at (+ 48 (getf msg +chunk_reply_mesh)))
	(when (defq key (. outs :find mid))
		(. outs :erase mid)
		(when (and (defq known (. chunks :find key)) (= (elem-get known 2) +chunk_circuit))
			(. chunks :erase key)
			(circuit-came (slice data 48 at))
			(setq known :nil))
		(when known
			(defq kind (elem-get known 2) verts (push (floats) (slice data 48 at))
				files (cond ((= kind +chunk_road) (list road_files road_sun_files))
					((= kind +chunk_unit) (list tree_files tree_sun_files))
					((list land_files land_sun_files))))
			(. render :mesh mid verts (first (first files)))
			(. (. sun_map :render) :mesh mid verts (first (second files)))
			;each kind of its trees, their instances, as many as it has
			(defq kinds (list))
			(each (lambda (len)
					(when (> len 0)
						(defq verts (push (floats) (slice data at (+ at len))) tid (+ mid 1 (!)))
						(. render :mesh tid verts (first tree_files))
						(. (. sun_map :render) :mesh tid verts (first tree_sun_files))
						(push kinds (!)))
					(setq at (+ at len)))
				(list (getf msg +chunk_reply_trees_0) (getf msg +chunk_reply_trees_1)
					(getf msg +chunk_reply_trees_2) (getf msg +chunk_reply_trees_3)))
			(if (nempty? kinds) (elem-set known 8 kinds))
			(elem-set known 0 :mesh)
			(elem-set known 6 (push (doubles) (slice data 0 48)))
			(elem-set known 7 (defq bytes (- (length data) 48)))
			(setq mesh_bytes (+ mesh_bytes bytes)))))

(defun chunks-trim (drawn wanted)
	; (chunks-trim drawn wanted)
	;past +cache_most bytes of meshes, the land furthest from the eye that
	;the view does not want let go of, till it is under: not one drawn, nor
	;any of its tree, an Fmap of their keys, a cover too. One it wants and
	;let go of would be asked for again at once, over and over, the farm
	;never done and a hole where it is
	(while (> mesh_bytes +cache_most)
		(defq far +double_-1 furthest :nil)
		(. chunks :each (lambda (key (state & kind & & & box &ignore))
			(when (and (eql state :mesh) (= kind +chunk_land) (not (. wanted :find key)) (not (find key drawn)))
				(defq d (nums-sub (nums-scale (nums-add (slice box 0 3) (slice box 3 6)) +double_1/2) eye))
				(if (> (defq d2 (nums-dot d d)) far) (setq far d2 furthest key)))))
		(unless furthest (setq mesh_bytes 0))
		(when furthest
			(bind '(& mid & & & & & bytes trees) (. chunks :find furthest))
			(chunk-unmesh mid trees)
			(. chunks :erase furthest)
			(setq mesh_bytes (- mesh_bytes bytes)))))

;;;;;;;;;;;;;;;;
; the sun's map
;;;;;;;;;;;;;;;;

(defun sun-near? (box at reach)
	; (sun-near? box at reach) -> :t | :nil
	;is a chunk's box within reach of at, across the land
	(and (< (- (elem-get box 0) reach) (first at) (+ (elem-get box 3) reach))
		(< (- (elem-get box 2) reach) (third at) (+ (elem-get box 5) reach))))

(defun sun-on-gpu? ()
	; (sun-on-gpu?) -> :nil | :t
	;are the frames drawn by the GPU, so the sun's map can be a pass of one
	(and (eql (. render :mode) :gpu) (eql (get :kind render) :gpu)
		(not (get :parked render)) (not (get :no_gpu render)) :t))

(defun sun-update (drawn)
	; (sun-update drawn)
	;the sun's map drawn again, if it is on, the sun is up and the map is
	;not being drawn, once its middle, ahead of the eye, has moved
	;+sun_moved, the view has turned past +sun_looked, the sun has turned,
	;or +sun_every has gone: the land drawn near it, its trees, and the
	;road there, all that can cast a shade on it. Its middle +sun_ahead of
	;it ahead of the eye, its back a little behind, none of the map wasted
	;on what is out of view; a turn of the view draws it again before what
	;the view turns to is off it
	(defq now (pii-time) ahead (* +sun_size +sun_ahead)
		at (doubles (+ (first eye) (* (first forward) ahead)) (second eye) (+ (third eye) (* (third forward) ahead)))
		moved (nums-sub at sun_drawn_at) gpu (sun-on-gpu?)
		look (vec-norm (doubles (first forward) (third forward))))
	;a change of who draws the frames, the map drawn again the other way
	(unless (eql gpu sun_gpu_was)
		(setq sun_gpu_was gpu sun_gpu_lens :nil sun_pass :nil sun_drawn_time 0))
	(when (and sun_on (> (second sun_at) +sun_low) (or gpu (not (. sun_map :busy))) (not sun_pass)
			(or (not (if gpu sun_gpu_lens (. sun_map :lens))) (> (nums-dot moved moved) (* +sun_moved +sun_moved))
				(< (nums-dot look sun_drawn_look) +sun_looked)
				(< (nums-dot sun_at sun_drawn_way) +sun_turned) (> (- now sun_drawn_time) +sun_every)))
		(defq lens (sun-lens at sun_at +sun_size +sun_deep +sun_texels) vals (list (list 'sun_lens lens))
			draws (list) flat (land-flat) morphs (land-morphs))
		(each (lambda (key)
				(bind '(& mid & level & & box & has) (. chunks :find key))
				(when (sun-near? box at +sun_size)
					;the land brought to the level up as the eye sees it now,
					;land_morph.shader, the eye kept with the map's view
					(push draws (list mid (cat vals (list (list 'eye eye) (list 'morph (elem-get morphs level))
						(list 'flat_from (first flat)) (list 'flat_to (second flat)) (list 'flat_y flat_y))) '() '() land_sun_files))
					;each kind of its trees, its mesh drawn as each of them
					(each (lambda (k) (if (defq unit (unit-of k level))
							(push draws (list (list unit (+ mid 1 k)) vals '() '() tree_sun_files))))
						(ifn has '()))))
			drawn)
		(. chunks :each (lambda (key (state mid kind & & & box &ignore))
			(and (eql state :mesh) (= kind +chunk_road) (sun-near? box at +sun_size)
				(push draws (list mid vals '() '() road_sun_files)))))
		(if gpu (setq sun_pass (list lens (list "sun" +sun_texels +sun_texels :t draws)))
			(. sun_map :draw lens draws))
		(setq sun_drawn_at at sun_drawn_way sun_at sun_drawn_time now sun_drawn_look look
			sun_eyes (cat (list (list lens (cat eye))) (slice sun_eyes 0 (min 3 (length sun_eyes)))))))

;;;;;;;;;;;;;;;;
; the frame
;;;;;;;;;;;;;;;;

(defun day-now (seconds)
	; (day-now seconds)
	;the day as it is, so many seconds on from where it started, slowed; the
	;slider where it is, unless a hand has had it in the last second
	(defq at (+ (/ seconds +day_slow) day_start) at (- at (* +day_total (n2d (n2i (/ at +day_total))))))
	(setq day_at at)
	(and (> (- (pii-time) day_dragged) 1000000)
		(/= (get :value *day*) (defq v (n2i (/ (* at +day_steps) +day_total))))
		(def (. *day* :dirty) :value v))
	(bind '(s m l h a d sh n) (day-state at))
	(setq sun_at s moon_way m sun l haze h above a daylight d shine sh night n))

(defun sound-load (file)
	; (sound-load file) -> :nil | doubles
	;a sound of media/sounds/, 16 bit mono at +sfx_rate, its samples as numbers
	;as loud as +sfx_peak at the most; :nil if it is not there or not that
	(when (defq in (file-stream file))
		(bind '(rate channels bits bytes) (WAV-info in))
		(when (and (= rate +sfx_rate) (= channels 1) (= bits 16) (defq data (read-blk in bytes)))
			(defq pcm (nums-convert (push (shorts) data) (doubles) :t)
				most (reduce (lambda (m v) (max m (abs v))) pcm +double_1))
			(nums-scale pcm (/ +sfx_peak most)))))

(defun sounds-open ()
	; (sounds-open)
	;the engine's loop loaded and its kernel made, and the moments given to
	;the audio service, the cheers shortest first, 8.7 s, 14.7 s, 16.8 s,
	;each with how many seconds it takes to rise to half as loud as it gets,
	;so it is started that long before the car comes to its stand
	(defq prog (shader-load (cat *app_root* "resample.shader")))
	(setq engine_pcm (if (defq pcm (sound-load "media/sounds/engines/race_mid.wav")) (nums-convert pcm (floats)))
		resampler (list prog (shader-vp-kernel prog))
		cheers (filter (# (num? (first %0)))
			(map (# (list (audio-add-rpc (cat "media/sounds/crowds/cheer_" (str %0) ".wav")) %1)) '(2 1 3) (list +cheer_quick +double_3 +cheer_quick)))))

(defun sounds-close ()
	; (sounds-close)
	(if sound_stream (audio-stream-close-rpc sound_stream))
	(each (# (audio-remove-rpc (first %0))) cheers))

(defun engine-part (at step gain count)
	; (engine-part at step gain count) -> floats
	;count samples of the engine's loop played from at, step on each, as
	;loud as gain, by its kernel
	(bind '(prog native) resampler)
	(defq out (fill (floats) count +float_0))
	(shader-vp-run prog native (shader-vp-frame prog native
			(list (list 'at (n2f at)) (list 'step (n2f step)) (list 'gain (n2f gain)) (list 'long (length engine_pcm))))
		0 count (list engine_pcm out))
	out)

(defun sound-feed (dt)
	; (sound-feed dt)
	;the engine, written to its stream ahead of what is heard, at the
	;pitch of its revs, quieter with the clutch out, at its idle as the ride
	;is held, louder in a tunnel with its echo off the walls. Read by two
	;heads half the loop apart, fading from one to the other, and its revs
	;wobbling a little, so the loop is never heard come round; kept two
	;frames ahead, of the gap since the last feed, (audio-stream-lead)
	(defq now (pii-time) gap (- now sound_fed))
	(setq sound_fed now)
	(when (and engine_pcm circuit)
		(defq n (. circuit :find :n) i (% (+ (% (n2i (floor (/ ride (. circuit :find :step)))) n) n) n)
			inside (> (elem-get (first (chunk-tunnels circuit)) i) +double_0)
			loud (* (cond ((not riding) +double_0) ((> clutch +double_0) (* +engine_loud +engine_clutch))
					(braking (* +engine_loud +engine_overrun)) (:t +engine_loud))
				(if inside +engine_tunnel +double_1)))
		(setq engine_gain (+ engine_gain (* (min +double_1 (* dt +sfx_follow)) (- loud engine_gain)))
			wobble_at (+ wobble_at (* dt +wobble_rate)) heads_at (+ heads_at (* dt +heads_rate)))
		(spots-move inside)
		(unless sound_stream (setq sound_stream (audio-stream-open-rpc +sfx_rate 1)))
		(when sound_stream
			(cond
				((not (defq left (audio-stream-left-rpc sound_stream)))
					;no answer, or none of it: let go of, so it is not kept for nothing
					(audio-stream-close-rpc sound_stream) (setq sound_stream :nil))
				((< left (defq ahead (audio-stream-lead +sfx_rate +sfx_ahead gap)))
					(defq count (- (* 2 ahead) left) long (n2d (length engine_pcm))
						step (* pitch (+ +double_1 (* +wobble (sin wobble_at))))
						fade (* +double_1/2 (+ +double_1 (sin heads_at)))
						mix (nums-add (engine-part engine_at step (* engine_gain (sqrt fade)) count)
							(engine-part (+ engine_at (* long +double_1/2)) step (* engine_gain (sqrt (- +double_1 fade))) count)))
					;in a tunnel the engine heard again off its walls, a little late
					(if inside (setq mix (nums-add mix (engine-part (- engine_at (* +echo_late step)) step (* engine_gain +echo_loud) count))))
					(setq engine_at (+ engine_at (* (n2d count) step)) engine_at (- engine_at (* long (floor (/ engine_at long)))))
					(defq pcm (nums-convert mix (shorts)) bytes (* (length pcm) 2))
					(audio-stream-write-rpc sound_stream (obj-set (str-alloc bytes) +str_data bytes pcm)))))))

(defun gear-pitch (v g)
	; (gear-pitch v g) -> double
	;the engine's pitch at a speed in a gear
	(max +pitch_idle (/ (* (elem-get *gear_pitches* g) v) (elem-get *gear_tops* g))))

(defun bend-gear (i)
	; (bend-gear i) -> num
	;the gear for the slowest of the road ahead of sample i: the highest
	;with the revs there no more than +bend_room of where it changes up
	(defq n (length plan) slowest (elem-get plan i) g 0)
	(each! (lambda () (setq slowest (min slowest (elem-get plan (% (!) n))))) '() i (+ i +bend_ahead))
	(while (and (< g (dec (length *gear_tops*))) (> slowest (* +bend_room (elem-get *gear_tops* g)))) (setq g (inc g)))
	g)

(defun cars-on (dt)
	; (cars-on dt)
	;each other car driven a step by its driver, (race-nn), as the pointer
	;and buttons would drive it, (race-drive): held back by the car in
	;front, breathing in and out; and none nearer this car than a car's
	;width alongside. Held, they stop
	(cond
		;watching the drivers trained race, each where the race says, (live-place)
		((eql mode :train))
		((and riding race (nempty? cars))
			;in steps of +driver_step, as its driver learnt
			(defq n (max 1 (n2i (ceil (/ dt +driver_step)))) h (/ dt (n2d n)))
			(times n
				(each (lambda (car brain)
						;its driver of the roster
						(defq xy (race-nn brain race car))
						(bind '(x y) xy)
						(race-drive race car x y h))
					cars car_brains))
			(if my_cast (each (lambda (car brain) (cast-asked my_cast (!) (race-nn brain race car))) cars car_brains)))
		((each (lambda (car) (elem-set car +car_v +double_0)) cars))))

(defun my-frame ()
	; (my-frame) -> (at forward up right)
	;this car, so far round and across, pointing its way: where it stands
	;on the road, and its three ways, forward its way laid on the road's
	;bank, up from the road and to its right
	(defq at (road-at ride across) way (doubles (cos angle) +double_0 (sin angle))
		up (road-up ride across) forward (vec-norm (nums-sub way (nums-scale up (nums-dot way up)))))
	(list at forward up (vec-norm (apply (const doubles) (vec-cross-3d forward up)))))

(defun car-piece (groups id a u b spot colours)
	; (car-piece groups id a u b spot colours)
	;an instance of a mesh of a car, its three ways, where it is from the
	;eye and its colours, onto the group of its mesh
	(unless (defq group (. groups :find id)) (. groups :insert id (setq group (list))))
	(push group (nums-convert (cat a u b spot) (floats)) colours))

(defun car-wheels (groups level spot forward up right spin steer colours)
	; (car-wheels groups level spot forward up right spin steer colours)
	;a car's four wheels, each where its axle is either side, turned by how
	;far it has rolled about its axle, the front ones steered, each with
	;its outer face out, the left ones turned round
	(defq c (cos spin) s (sin spin) cs (cos steer) ss (sin steer))
	(each (lambda ((ax track id steered))
			(defq f forward r right)
			(if steered (setq f (nums-add (nums-scale forward cs) (nums-scale right ss))
				r (nums-sub (nums-scale right cs) (nums-scale forward ss))))
			(defq wa (nums-sub (nums-scale f c) (nums-scale up s)) wu (nums-add (nums-scale f s) (nums-scale up c))
				mid (nums-add spot (nums-add (nums-scale forward ax) (nums-scale up +wheel_r))))
			(car-piece groups (+ id level) wa wu r (nums-add mid (nums-scale right track)) colours)
			(car-piece groups (+ id level) (nums-scale wa +double_-1) wu (nums-scale r +double_-1)
				(nums-sub mid (nums-scale right track)) colours))
		(list (list +axle_front +track_front +mesh_front :t) (list +axle_rear +track_rear +mesh_rear :nil))))

(defun cars-draws (sides vvals pvals pics near_lens fine_lens)
	; (cars-draws sides vvals pvals pics near_lens fine_lens) -> (draws near_draws fine_draws)
	;the other cars the frame sees, near enough: each its body and its
	;wheels, of the level for how far off it is, all of a mesh one draw;
	;and this car, near, its front wheels steered as the hand steers them,
	;or as its path bends; and each mesh's draw into the
	;cars' sun map, of its view, and into the fine map, of its
	(defq groups (Fmap 11) out (list) near (list) fine (list) near_vals (list (list 'sun_lens near_lens) (list 'eye eye))
		fine_vals (list (list 'sun_lens fine_lens) (list 'eye eye)))
	(when (and circuit me)
		(each (lambda (car)
				(bind '(at forward up right) (race-frame race car))
				(defq spot (nums-sub at eye) far (sqrt (nums-dot spot spot)) colours (elem-get car +car_colours))
				(when (and (< far +cars_reach) (every (# (> (nums-dot spot %0) +car_seen)) sides))
					(defq level (cond ((< far +car_fine) 0) ((< far +car_coarse) 1) (2)))
					(car-piece groups (+ +mesh_body level) forward up right spot colours)
					(car-wheels groups level spot forward up right (elem-get car +car_spin)
						(* +steer_show +wheelbase (elem-get car +car_k)) colours)))
			cars)
		(bind '(at forward up right) me)
		(defq spot (nums-sub at eye))
		(car-piece groups +mesh_body forward up right spot my_colours)
		(car-wheels groups 0 spot forward up right my_spin steer my_colours)
		;each level's draws told where it is brought to the next
		(defq morphs (map (# (list 'morph %0)) car_morphs))
		(. groups :each (lambda (id group)
			(defq mesh (list id (apply (const cat) group)) morph (elem-get morphs (% (- id +mesh_body) 3)))
			(push out (list mesh (cat vvals (list morph)) pvals pics car_files))
			(push near (list mesh (cat near_vals (list morph)) '() '() car_sun_files))
			(push fine (list mesh (cat fine_vals (list morph)) '() '() car_sun_files)))))
	(list out near fine))

(defun car-nearest ()
	; (car-nearest) -> :nil | (at forward up right)
	;the car nearest the eye, this one or another, its frame, (race-frame)
	(when (and circuit me)
		(defq best me spot (nums-sub (first me) eye) best_far (nums-dot spot spot))
		(each (lambda (car)
				(defq frame (race-frame race car) spot (nums-sub (first frame) eye) far (nums-dot spot spot))
				(if (< far best_far) (setq best frame best_far far)))
			cars)
		best))

(defun gears-on (dt auto i)
	; (gears-on dt auto i)
	;the car's gear: braking, down a change at a time as it slows to where
	;the gear below takes it, each blipped, for the auto pilot no lower
	;than the gear of the bend ahead of sample i, and none in its bend,
	;held in its gear round it; up as it gains speed, the clutch out a
	;moment; and down if the revs fall too low. Its pitch following the
	;revs
	(setq shifted (+ shifted dt))
	(cond
		((and auto (> (abs (elem-get line_ks i)) +shift_k)))
		((> clutch +double_0))
		((and braking (> gear (if auto (bend-gear i) 0)) (> shifted +down_gap)
				(<= speed (* +down_room (elem-get *gear_tops* (dec gear)))))
			(setq gear (dec gear) clutch +down_clutch shifted +double_0))
		((and (not braking) (< gear (dec (length *gear_tops*))) (>= speed (elem-get *gear_tops* gear)))
			(setq gear (inc gear) clutch +clutch_time shifted +double_0))
		((and (> gear 0) (< (gear-pitch speed gear) +pitch_down))
			(setq gear (dec gear) clutch +down_clutch shifted +double_0))))

(defun race-gear-on ()
	; (race-gear-on)
	;this car's gear the race's, as every car's, (gear-next), a change
	;blipping its engine's pitch as the clutch does driven by hand
	(defq g (elem-get my_car +car_gear))
	(unless (= g gear) (setq clutch (if (> g gear) +clutch_time +down_clutch) gear g)))

(defun point-pedals (dt)
	; (point-pedals dt) -> y
	;where the buttons put the foot, as a network asks it, (race-nn): the
	;left held swings it toward the throttle, the right toward the brake,
	;slowly at first, +swing_least, then faster the longer it is held, to
	;+foot_most; neither held it stays where it is, its throttle or brake
	;held; both, it comes off both, 0, rolling
	(defq left (bits? pressed +left_button) right (bits? pressed +right_button))
	(cond
		((and left right) (setq foot_want +double_0 foot_held +double_0))
		((or left right)
			(setq foot_held (+ foot_held dt))
			(defq by (* dt (min +foot_most (+ +swing_least (* +swing_grow foot_held)))))
			(setq foot_want (max +double_-1 (min +double_1 (+ foot_want (if left by (neg by)))))))
		((setq foot_held +double_0)))
	foot_want)

(defun point-across ()
	; (point-across) -> x
	;where across the road the pointer asks the car keep, x, -1 to 1, all
	;of it within +point_reach of the middle, the middle off the picture
	(if stick (max +double_-1 (min +double_1 (/ (first stick) +point_reach))) +double_0))

(defun my-drive (x y dt)
	; (my-drive x y dt)
	;this car driven a step as the race drives any, (race-drive), by x and
	;y, its gears changed in no time, its clutch the engine's sound's alone;
	;what the app knows of it then its race's: so far round, across, its
	;speed, its way, how far it has gone, its wheels steered as its path bends
	(race-drive race my_car x y dt)
	(if (> clutch +double_0) (setq clutch (- clutch dt)))
	(setq ride (elem-get my_car +car_s) across (elem-get my_car +car_across) speed (elem-get my_car +car_v)
		angle (elem-get my_car +car_angle) ridden (elem-get my_car +car_gone) braking (elem-get my_car +car_braking)
		held speed steer (* +steer_show +wheelbase (elem-get my_car +car_k))
		slide +double_0 yaw +double_0))

(defun my-car-is ()
	; (my-car-is)
	;the race's this car, driven by hand: where it is, its speed and way,
	;so the others see it, and the auto pilot takes it from there
	(elem-set my_car +car_s ride)
	(elem-set my_car +car_across across)
	(elem-set my_car +car_v speed)
	(elem-set my_car +car_angle angle)
	(elem-set my_car +car_slope (max +double_-1 (min +double_1 (sin (- angle (road-angle ride))))))
	(elem-set my_car +car_gone ridden)
	(elem-set my_car +car_foot (- throttle brake))
	(elem-set my_car +car_route :nil)
	(elem-set my_car +car_steps (inc (elem-get my_car +car_steps))))

(defun pedal-to (at want dt)
	; (pedal-to at want dt) -> double
	;a pedal on its way down or up to where it is wanted
	(+ at (max (neg (* dt +pedal_rate)) (min (* dt +pedal_rate) (- want at)))))

(defun hand-wheel ()
	; (hand-wheel) -> double
	;where the hand has the steering wheel, -1 to 1, all the way to the
	;right at 1: the pointer across the picture, all of it within
	;+wheel_reach of the middle, still a little either side of it, (+dead),
	;and gentle near it, (+steer_expo); straight with the pointer off the
	;picture
	(defq sx (if stick (max +double_-1 (min +double_1 (/ (first stick) +wheel_reach))) +double_0)
		out (if (> (abs sx) +dead) (/ (- sx (if (> sx +double_0) +dead (neg +dead))) (- +double_1 +dead)) +double_0))
	(+ (* out (- +double_1 +steer_expo)) (* +steer_expo out out out)))

(defun hand-pedals ()
	; (hand-pedals) -> (throttle brake)
	;the pedals wanted, driven by hand: the left button held the throttle,
	;the right the brake; neither, the speed it had as the last was let go
	;held, the throttle the air's drag and the engine's take there, and
	;more or less for how far under or over it is, (+hold_gain)
	(cond
		((bits? pressed +left_button) (setq held speed) (list +double_1 +double_0))
		((bits? pressed +right_button) (setq held speed) (list +double_0 +double_1))
		(:t (defq pull (min +car_traction (/ +car_power (max speed +double_1)))
				off (+ (/ (+ (* +car_drag speed speed) +coast_least) (+ pull +coast_least)) (* (- held speed) +hold_gain)))
			(list (max +double_0 (min +double_1 off)) (max +double_0 (min +double_1 (/ (* (neg off) pull) +car_brake)))))))

(defun hand-on (dt)
	; (hand-on dt)
	;this car driven by hand: its front wheels turned to the pointer, as
	;fast as they turn, as far as its speed lets, its pedals to the buttons,
	;and moved on in short steps by its handling,
	;handling.inc, no power to the wheels with its clutch out. Kept on the
	;road: at its edge it goes no further out, loses speed scraping along
	;it and turns to run with the road. It comes no nearer the back of a
	;car in front that it is not passing than the auto pilot would, braked
	;out of it, and is held off one alongside as the others are,
	;(touch-side)
	(defq from_ride ride from_across across q (/ speed +steer_fade) lock (+ +steer_least (/ (- +steer_lock +steer_least) (+ +double_1 (* q q))))
		want (* lock (hand-wheel)) turn (* dt +steer_rate))
	(setq steer (+ steer (max (neg turn) (min turn (- want steer)))))
	(bind '(gas stop) (hand-pedals))
	(setq throttle (pedal-to throttle gas dt) brake (pedal-to brake stop dt) braking (< throttle +double_1/10))
	(if (> clutch +double_0) (setq clutch (- clutch dt)))
	;the road's way here, unit, how far round a metre along it goes, and
	;how far out from its middle the car's may go
	(defq t3 (nums-sub (road-at (+ ride +double_1) across) (road-at (- ride +double_1) across))
		rate (/ +double_2 (max +double_1/10 (sqrt (nums-dot t3 t3))))
		tl (max +double_1/10 (sqrt (+ (* (first t3) (first t3)) (* (third t3) (third t3)))))
		tx (/ (first t3) tl) tz (/ (third t3) tl) road (atan2 tz tx)
		edge (- (* (. circuit :find :width) +double_1/2) +car_half)
		n (max 1 (n2i (ceil (/ dt +handle_step)))) h (/ dt (n2d n)) gas (if (> clutch +double_0) +double_0 throttle))
	(times n
		(bind '(vx vy r) (car-step speed slide yaw steer gas brake h))
		(setq angle (+ angle (* r h)))
		(defq c (cos angle) sn (sin angle) wx (- (* vx c) (* vy sn)) wz (+ (* vx sn) (* vy c))
			along (+ (* wx tx) (* wz tz)) out (- (* wz tx) (* wx tz)))
		(setq ride (+ ride (* along h rate)) across (+ across (* out h)))
		(when (> (abs across) edge)
			;at the edge, no further out, scraping along it, turning to
			;run with it if pointing out, its turn damped
			(defq side (if (> across +double_0) +double_1 +double_-1) keep (max +double_0 (- +double_1 (* h +wall_scrub)))
				turn (min +double_1 (* h +wall_turn)) rel (- angle road))
			(setq rel (- rel (* +double_2pi (floor (/ (+ rel +double_pi) +double_2pi)))))
			(if (> (* rel side) +double_0) (setq angle (- angle (* rel turn))))
			(setq across (* side edge) r (* r (- +double_1 turn))
				c (cos angle) sn (sin angle) along (* along keep) out (if (> (* out side) +double_0) +double_0 (* out keep))
				wx (- (* along tx) (* out tz)) wz (+ (* along tz) (* out tx))
				vx (max +double_0 (+ (* wx c) (* wz sn))) vy (- (* wz c) (* wx sn))))
		(setq speed vx slide vy yaw r))
	;the other cars: behind one in its way, nearer its back than the auto
	;pilot would come, braked as hard as it brakes while faster than it,
	;never through it nor moved back; alongside one, never further into
	;it, pushed off if in too far, (touch-side), losing a little speed for
	;the touch
	(defq touched :nil)
	(each (lambda (car)
			;where it is at the end of this step, it moved yet or not, (car-s-then)
			(defq at (car-s-then car (elem-get my_car +car_steps) dt) by (- at ride)
				theirs (elem-get car +car_across) least (+ +car_long +gap_floor))
			(when (or (< (abs (- theirs across)) (+ +car_wide +side_room)) (< (abs (- theirs from_across)) (+ +car_wide +side_room)))
				(cond
					;in its lane or touching it and not alongside it, F1's rule,
					;it has the corner
					((> by +alongside_by)
						(when (and (< by least) (< (abs (- theirs across)) (+ +car_wide +touch_near)))
							(defq vc (elem-get car +car_v))
							(if (> speed vc) (setq speed (max vc (- speed (* dt +car_brake))) braking :t))
							(setq ride (max from_ride (min ride (- at +car_long))))))
					((> by (neg +car_long))
						(bind '(to touch) (touch-side from_across across theirs dt hand_touching))
						(setq across to)
						(when touch
							(setq speed (* speed (- +double_1 (* dt +touch_scrub))) slide +double_0 touched :t))))))
		cars)
	(setq hand_touching touched))

;;;;;;;;;;;;;;;;
; the drivers trained, their race the training kept played
;;;;;;;;;;;;;;;;

(defun live-start ()
	; (live-start)
	;the race the training kept to be played, a view only, nothing started,
	;at once from its start
	(setq live_names (list) live_argbs (list) live_frames (list) live_play :nil live_seed 0
		live_reel :nil live_reel_at 0))

(defun live-stop ()
	; (live-stop)
	;the race no longer played, and its cars the app's to drive, each going
	;on from where it is: this car the one the eye rode behind, in its
	;colour, the others in theirs, till the next grid
	(setq live_reel :nil)
	(when my_car
		(my-car-is)
		(each (# (elem-set %0 +car_route :nil)) cars)))

(defun mode-set (to)
	; (mode-set to)
	;who drives this car from now: taken from where it is, the auto pilot
	;planning its path from there back to its line, (race-drive)
	(and (eql to :auto) (not (eql mode :auto)) (setq slide +double_0 yaw +double_0 steer +double_0))
	;the race of the drivers trained watched, or no longer
	(cond
		((and (eql to :train) (not (eql mode :train))) (live-start))
		((and (eql mode :train) (not (eql to :train))) (live-stop)))
	(defq was mode)
	(setq mode to held speed)
	;this car black driven by hand, the user's, else its driver's colour
	(unless (eql (hand-mode?) (find was '(:steer :drive)))
		(setq my_argb (first (grid-argbs 0)) my_colours (live-colours my_argb)))
	;watching, a grid of every car the training's race has, however many
	;the roster gave the last, (cars-grid), so each is placed as it raced
	(and (eql to :train) circuit (/= (length cars) +cars) (cars-grid))
	;back from watching, this app's race said begun again
	(and (eql was :train) (not (eql to :train)) circuit (cast-begin))
	(when my_car
		(elem-set my_car +car_lane +double_0)
		(elem-set my_car +car_route :nil)
		(elem-set my_car +car_gear gear)
		;the buttons take the foot from where it is
		(setq foot_want (elem-get my_car +car_foot) foot_held +double_0)))

(defun live-read ()
	; (live-read) -> (thing ...)
	;the race the training kept, race.lz4, read whole and out of its lz4 in
	;this task, a small file, no task or mail to wait on: what it said, in
	;order
	(defq things (list))
	(when (defq file (file-stream +race_file))
		(defq out (string-stream (cat "")))
		(lz4-decompress file out)
		(defq in (string-stream (str out)))
		(while (defq thing (cast-heard in)) (push things thing)))
	things)

(defun live-heard (thing)
	; (live-heard thing)
	;what the race kept said: a race begun, the app on its circuit, or a
	;frame of it
	(case (first thing)
		(:race_start
			(bind '(& name & & & race_cars) thing)
			(setq live_names (map (const first) race_cars) live_argbs (map (const second) race_cars)
				live_frames (list) live_play :nil live_seed (circuit-seed name))
			(unless (= live_seed seed) (circuit-set name)))
		;a frame kept, at its race time, the last few
		(:race
			(push live_frames (list (n2d (second thing)) (third thing)))
			(if (> (length live_frames) +live_kept)
				(setq live_frames (slice live_frames (- (length live_frames) +live_kept) -1)))
			(setq live_seen (pii-time)))))

(defun live-reel (now)
	; (live-reel now)
	;the race the training kept, the best driver's of its last round,
	;played at the rate it was raced: each thing it said heard as its time
	;comes, (live-heard), and said to any that watch the game; again after
	;a rest
	(cond
		((not live_reel)
			(and (nempty? live_race) (> now live_reel_at) (setq live_reel (list 0 now))))
		(:t (bind '(i t0) live_reel)
			(while (and (< i (length live_race))
					(defq thing (elem-get live_race i))
					(nand (eql (first thing) :race) (> (* (second thing) 1000) (- now t0))))
				(live-heard thing)
				(watch-say my_run thing)
				(setq i (inc i)))
			(if (< i (length live_race))
				(elem-set live_reel 0 i)
				(setq live_reel :nil live_reel_at (+ now +reel_rest))))))

(defun live-poll ()
	; (live-poll)
	;the race the training kept played on, (live-reel); at the start of
	;each play, a new one kept since read whole and played in its place,
	;the eye behind the car that won it, its finish's first; never one cut
	;short
	(defq now (pii-time))
	(and (not live_reel) (> now live_reel_at)
			(defq made (if (defq info (pii-fstat +race_file)) (first info)))
			(/= made live_reel_made)
		(setq live_reel_made made live_race (live-read)
			live_follow (some (lambda (thing) (if (eql (first thing) :race_end) (second (first (second thing))))) live_race)))
	(live-reel now))

(defun live-place (dt)
	; (live-place dt) -> :t | :nil
	;each car of the race where its frames say, played +live_delay behind
	;the newest along the race's own clock, eased between the two either
	;side, so frames that come unevenly move it evenly; its colours the
	;race's: the one followed, the newest driver copied in, or the first,
	;the best, this car the eye rides behind, the rest the others; :nil if
	;there is no race to show, its frames stopped
	(defq n (length live_names) frames live_frames)
	(when (and circuit (> (length frames) 1) (= live_seed seed) (= n (inc (length cars)))
			(< (- (pii-time) live_seen) +live_stale)
			(every (lambda ((& cs)) (= (length cs) n)) frames))
		(defq newest (first (last frames)) want (- newest +live_delay))
		;the race's time played, eased toward where it should be, so far
		;behind it, never past the newest
		(setq live_play (cond
			((or (not live_play) (> (abs (- want live_play)) +live_drift)) want)
			((+ live_play (* dt +live_ms (+ +double_1 (max (neg +double_1/4) (min +double_1/4 (/ (- want live_play) +live_drift)))))))))
		(setq live_play (min live_play newest))
		;the frames either side of it, and how far between
		(defq i (ifn (some (lambda ((t &ignore)) (if (> t live_play) (!))) frames) (dec (length frames))) i (max 1 i)
			f0 (elem-get frames (dec i)) f1 (elem-get frames i)
			u (max +double_0 (min +double_1 (/ (- live_play (first f0)) (max +double_1 (- (first f1) (first f0))))))
			len (. circuit :find :length)
			follow (ifn (and live_follow (find live_follow live_names)) 0) k -1)
		(each (lambda (c0 c1 argb)
				;so far round, across, its way and its speed, the way the
				;shorter way round, the lap's end crossed
				(defq s0 (/ (n2d (elem-get c0 16)) +double_10) s1 (/ (n2d (elem-get c1 16)) +double_10)
					a0 (* (n2d (elem-get c0 5)) +live_turn) a1 (* (n2d (elem-get c1 5)) +live_turn)
					x0 (/ (n2d (elem-get c0 11)) +double_10) x1 (/ (n2d (elem-get c1 11)) +double_10))
				(cond ((< (- s1 s0) (neg (/ len +double_2))) (setq s1 (+ s1 len))) ((> (- s1 s0) (/ len +double_2)) (setq s1 (- s1 len))))
				(cond ((< (- a1 a0) (neg +double_pi)) (setq a1 (+ a1 +double_2pi))) ((> (- a1 a0) +double_pi) (setq a1 (- a1 +double_2pi))))
				(defq at_s (+ s0 (* (- s1 s0) u)) at_x (+ x0 (* (- x1 x0) u)) at_a (+ a0 (* (- a1 a0) u))
					v (/ (+ (n2d (elem-get c0 6)) (* (n2d (- (elem-get c1 6) (elem-get c0 6))) u)) +kmh))
				(cond
					((= (!) follow)
						(setq ride at_s across at_x angle at_a speed v braking (= (elem-get c1 14) 1)
							ridden (n2d (elem-get c1 15)) steer +double_0 slide +double_0 yaw +double_0
							my_colours (live-colours argb) my_argb argb)
						(my-car-is))
					(:t (defq car (elem-get cars (setq k (inc k))))
						(elem-set car_argbs k argb)
						(elem-set car +car_s at_s)
						(elem-set car +car_across at_x)
						(elem-set car +car_angle at_a)
						(elem-set car +car_v v)
						(elem-set car +car_colours (live-colours argb))
						(elem-set car +car_spin (+ (elem-get car +car_spin) (min (/ (* v dt) +race_wheel_r) +spin_step))))))
			(second f0) (second f1) live_argbs)
		:t))

(defun car-on (dt)
	; (car-on dt)
	;the car on after so long. Driven by the roster's last driver, (race-nn),
	;as the others are driven; or with the hand on it, by the pointer, each
	;along its path, (my-drive); or the hand's, (hand-on). Its
	;gears, (gears-on), and its engine's pitch following the revs. Held, it
	;stops
	(defq i (% (+ (% (n2i (floor (/ ride (. circuit :find :step)))) (length plan)) (length plan)) (length plan)))
	;the pointer let go of a moment after it leaves the picture
	(and (> left_at 0) (> (- (pii-time) left_at) +pointer_gone) (setq stick :nil pressed 0 left_at 0))
	(cond
		;watching the drivers trained race: where the race says
		((eql mode :train)
			;no race to show yet, its circuit being made or no frame of it
			;come: the car still, its engine at idle
			(unless (live-place dt)
				(setq speed +double_0 braking :nil gear 0 clutch +double_0 pitch +pitch_idle))
			;the clutch back in after a change, as driving it has it, (my-drive)
			(if (> clutch +double_0) (setq clutch (- clutch dt)))
			(gears-on dt :t i))
		((not riding)
			(setq speed +double_0 gear 0 clutch +double_0 braking :nil slide +double_0 yaw +double_0 throttle +double_0 brake +double_0))
		((eql mode :auto)
			;the roster's last driver, in steps of +driver_step, as it learnt
			(defq n (max 1 (n2i (ceil (/ dt +driver_step)))) h (/ dt (n2d n)) xy :nil)
			(times n
				(bind '(x y) (setq xy (race-nn my_brain race my_car)))
				(my-drive x y h))
			(if my_cast (cast-asked my_cast (length cars) xy))
			(race-gear-on))
		((eql mode :steer)
			(defq x (point-across) y (point-pedals dt))
			(if my_cast (cast-asked my_cast (length cars) (list x y)))
			(my-drive x y dt)
			(race-gear-on))
		(:t (hand-on dt)
			(my-car-is)
			(gears-on dt :nil i)))
	(setq pitch (+ pitch (* (min +double_1 (* dt (if (> clutch +double_0) +pitch_shift +pitch_follow))) (- (gear-pitch speed gear) pitch)))))

(defun moving? ()
	; (moving?) -> :t | :nil
	;the car going on: the ride not held, or the drivers trained watched,
	;who race whether it is held or not, the hold then only the sound's
	(or riding (eql mode :train)))

(defun ride-on (dt)
	; (ride-on dt)
	;how far the car has gone driven by hand, (my-drive) keeping it else,
	;and a cheer for each crowd it has just come near; its wheels turned as far
	;as it rolls. The eye behind it and over it, looking ahead past it the
	;way it goes, eased to it, so a slide is seen as the car turned across
	;the way it goes. Watching the drivers trained race, it goes as the
	;race does, held or not, held only quiet, no crowd cheering
	(when (moving?)
		(defq was ride)
		(unless (find mode '(:auto :steer :train)) (setq ridden (+ ridden (* speed dt))))
		(setq my_spin (+ my_spin (min (/ (* speed dt) +wheel_r) +spin_step)))
		(if riding (crowds-cheer)))
	(setq me (my-frame))
	(bind '(at f u &ignore) me)
	(setq me_at at)
	(defq a (+ angle (if (> speed +double_2) (atan2 slide speed) +double_0)) way (doubles (cos a) +double_0 (sin a))
		way (vec-norm (nums-sub way (nums-scale u (nums-dot way u)))))
	(setq heading (if heading (vec-norm (nums-add heading (nums-scale (nums-sub way heading) (min +double_1 (* dt +look_ease))))) way))
	(defq ahead (nums-add at (nums-add (nums-scale heading +chase_ahead) (nums-scale u +chase_look))))
	(setq eye (nums-add at (nums-sub (nums-scale u +chase_over) (nums-scale heading +chase_back)))
		forward (vec-norm (nums-sub ahead eye))
		right (vec-norm (doubles (neg (third forward)) +double_0 (first forward)))
		up (apply (const doubles) (vec-cross-3d right forward))))

(defun draw-frame ()
	; (draw-frame)
	;the ride on, the chunks it wants asked for, and the frame: those of
	;them in view, and the sky behind them
	(defq now (pii-time) dt (min +double_1/10 (/ (n2d (- now moved)) +second)))
	(setq moved now)
	(car-on dt)
	(cars-on dt)
	(ride-on dt)
	(cast-on dt)
	(sound-feed dt)
	(defq seconds (/ (n2d (- now began)) +second))
	(day-now seconds)
	;the land's tree, its four roots
	(defq asks (list))
	(bind '(drawn wanted) (land-cover asks))
	(setq land_drawn drawn)
	(when (nempty? asks) (. jobs :add asks))
	(. jobs :order (const job-far))
	(chunks-trim drawn wanted)
	(sun-update drawn)
	;the sun's map read by the land, the road and the trees, if it is on and
	;one is whole: its view, the picture of it and the bias, a pixel of it
	;across, of its depth
	(defq pass_now sun_pass
		map_lens (cond (pass_now (first pass_now)) (sun_gpu_was sun_gpu_lens) ((. sun_map :lens)))
		sun_lens (ifn map_lens (mat4x4-unity))
		sun_eye (ifn (some (lambda ((l e)) (if (eql l map_lens) e)) sun_eyes) eye)
		sun_pics (list (if sun_gpu_was "p sun" (. sun_map :picture)))
		;the cars' map, if the GPU draws the sun's and it is on: its view, ahead
		;of the eye, and the pictures of the road and the cars, the two maps.
		;Its light the way the sun's map was drawn, not the sun's now, so it
		;turns only when that is drawn again: turned a little each frame, its
		;pixels across a car's shade were new each frame, and the shade's
		;edge shimmered, the car still
		near_on (and sun_gpu_was sun_on (> (second sun_at) +sun_low))
		near_lens (if near_on (sun-lens (nums-add eye (nums-scale forward (* +near_size +near_ahead)))
			(if map_lens sun_drawn_way sun_at) +near_size +near_deep +near_texels) (mat4x4-unity))
		fine_car (if near_on (car-nearest))
		fine_lens (if fine_car (sun-lens (nums-add (first fine_car) (nums-scale (third fine_car) +fine_up))
			(if map_lens sun_drawn_way sun_at) +fine_size +fine_deep :nil) (mat4x4-unity))
		near_pics (list (first sun_pics) (if near_on "p cars" near_blank) (if near_on "p fine" near_blank))
		sun_vals (list (list 'sun_on (if (and sun_on map_lens (> (second sun_at) +sun_low)) +double_1 +double_0))
			(list 'sun_texels (n2d +sun_texels)) (list 'sun_bias (/ +sun_size (* (n2d +sun_texels) +sun_deep)))
			(list 'near_on (if near_on +double_1 +double_0)) (list 'near_texels (n2d +near_texels))
			(list 'near_bias (/ +near_size (* (n2d +near_texels) +near_deep)))
			(list 'fine_texels (n2d +fine_texels)) (list 'fine_bias (/ +fine_size (* (n2d +fine_texels) +fine_deep)))))
	(defq spread_x (/ (* +spread_y (n2d (first size))) (n2d (second size)))
		look (cat right (const (doubles +double_0)) up (const (doubles +double_0))
			(nums-scale forward +double_-1) (const (doubles +double_0 +double_0 +double_0 +double_0 +double_1)))
		;the frustum's edges are at the near plane, the spreads at 1
		edge_x (* spread_x +near) edge_y (* +spread_y +near)
		lens (mat4x4-frustum (neg edge_x) edge_x edge_y (neg edge_y) +near +far)
		view (mat4x4-mul lens (mat4x4-mul look (mat4x4-translate (neg (first eye)) (neg (second eye)) (neg (third eye)))))
		sides (view-sides forward right up spread_x +spread_y)
		sun_push (/ (* +sun_push +sun_size) (n2d +sun_texels))
		vvals (list (list 'lens view) (list 'eye eye) (list 'sun_lens sun_lens) (list 'sun_push sun_push)
			(list 'near_lens near_lens) (list 'near_push (/ (* +sun_push +near_size) (n2d +near_texels)))
			(list 'fine_lens fine_lens) (list 'fine_push (/ (* +sun_push +fine_size) (n2d +fine_texels))))
		;the land's, of each level, how far off it is brought to the level up
		;past the trees, the land eased flat, (land-flat)
		flat (land-flat)
		land_vals (map (# (list (list 'lens view) (list 'eye eye) (list 'morph %0) (list 'sun_lens sun_lens) (list 'sun_eye sun_eye) (list 'sun_push sun_push)
				(list 'flat_from (first flat)) (list 'flat_to (second flat)) (list 'flat_y flat_y))) (land-morphs))
		;the headlights, below the eye, on through dusk as the light goes
		lit (list (list 'sun sun) (list 'daylight daylight) (list 'above above) (list 'haze haze) (list 'eye eye)
			(list 'lamp (nums-sub eye (nums-scale up +lamp_under))) (list 'lamp_way forward) (list 'lamp_side right)
			(list 'lamp_up up) (list 'lamps (max +double_0 (min +double_1 (* (- night +lamps_from) +lamps_rise))))
			;the land's noise, for the woods far off
			(list 'land_shift (first (. circuit :find :land)))
			;the detail, (detail-set)
			(list 'grain_reach grain_reach) (list 'sheen_on sheen_on) (list 'dapple_reach dapple_reach))
		lit (cat lit sun_vals)
		road_p (cat lit (list (list 'half (* (. circuit :find :width) +double_1/2))
			(list 'start (* (n2d (. circuit :find :start)) (. circuit :find :step))) (list 'round (. circuit :find :length))
			;the grid behind the start, its slots, how far back the first, how
			;far apart, and how far across the first is
			(list 'grid_slots (n2d (inc +cars))) (list 'grid_front +grid_front) (list 'grid_gap +grid_gap)
			(list 'grid_side (race-grid-side race))))
		draws (list))
	;the land and its trees by level, each level's draws together, so its
	;list of inputs is packed the once, (:frame)
	(defq lands (map! (lambda () (list)) '() 0 +chunk_levels) groves (map! (lambda () (list)) '() 0 +chunk_levels))
	(each (lambda (key)
			(bind '(& mid & level & & box & has) (. chunks :find key))
			(when (view-box? sides eye (slice box 0 3) (slice box 3 6))
				(push (elem-get lands level) (list mid (elem-get land_vals level) lit sun_pics))
				;each kind of its trees, its mesh at its level drawn as each of them
				(if (<= level trees_to)
					(each (lambda (k) (if (defq unit (unit-of k level))
							(push (elem-get groves level) (list (list unit (+ mid 1 k)) (elem-get land_vals level) lit sun_pics tree_files))))
						(ifn has '())))))
		drawn)
	(setq draws (reduce cat lands draws))
	(defq trees (reduce cat groves (list)))
	;the trees after the land, so the land hides those behind it first, and
	;the other cars
	(bind '(cars_seen near_draws fine_draws) (cars-draws sides vvals lit near_pics near_lens fine_lens))
	(setq draws (cat draws trees cars_seen))
	(. chunks :each (lambda (key (state mid kind & & & box &ignore))
		(and (eql state :mesh) (= kind +chunk_road) (view-box? sides eye (slice box 0 3) (slice box 3 6))
			(push draws (list mid vvals road_p near_pics road_files)))))
	(def render :clear (argb haze))
	(if (= (% frames +map_every) 0) (marker-draw))
	(defq scene (cat draws
		;the moon, the eye's way to it the same however far the eye goes, as
		;anything in the sky, turning slowly on its leaning axis
		(list (list +mesh_moon (list (list 'model (mat4x4-mul (mat4x4-translate
						(+ (first eye) (* (first moon_way) +moon_far)) (+ (second eye) (* (second moon_way) +moon_far))
						(+ (third eye) (* (third moon_way) +moon_far)))
					(mat4x4-mul (mat4x4-scale +moon_size +moon_size +moon_size) (defq spin (mat4x4-mul (mat4x4-rotz +moon_lean)
						(mat4x4-roty (* seconds +moon_turn)))))))
				(list 'spin spin) (list 'lens view))
			(list (list 'sun sun_at) (list 'haze haze) (list 'above above) (list 'rise (second moon_way))
				(list 'bright (+ +sky_bright (* +double_3 night))))
			(list moon_map) moon_files))
		(list (list +mesh_sky '()
			(list (list 'forward forward) (list 'right right) (list 'up up)
				(list 'spread (doubles spread_x +spread_y)) (list 'sun sun_at) (list 'haze haze) (list 'above above)
				(list 'moon moon_way) (list 'night night) (list 'time seconds) (list 'starry +double_1)
				;the far hills and the line of trees before them
				(list 'hills +sky_hills) (list 'hill_green (apply (const doubles) (map (const *) +hill_green daylight)))
				(list 'trees +sky_trees) (list 'tree_green (apply (const doubles) (map (const *) +tree_line_green daylight))))
			'() sky_files)))
		;the sun's map, if it is to be drawn again, and the cars', passes
		;before the frame
		passes (cat (if pass_now (list (second pass_now)) '())
			(if near_on (list (list "cars" +near_texels +near_texels :t near_draws)
				(list "fine" +fine_texels +fine_texels :t fine_draws)) '())))
	;as many sub-frames as the rung says, each a pass after those, the
	;frame their mean, if the GPU draws it; else the frame as it is
	(sub-frames-frame render scene passes sub_frames frames +mesh_sky)
	(when pass_now (setq sun_gpu_lens (first pass_now) sun_pass :nil))
	(++ frames))

;;;;;;;;;;;;;;;;
; the window
;;;;;;;;;;;;;;;;

(defun set-size (wanted)
	; (set-size wanted)
	;the window the size of the frame wanted, now; the canvas of it is made
	;when the next frame is given, and the one there is shown the size
	;till then
	(bind '(w h) wanted)
	(def *backdrop* :min_width w :min_height h :want_width w :want_height h)
	;the window the frame's width and its edges, known, not asked of its
	;views, so the line of status in it, a long song's name, is cut off
	;where the row ends; its height theirs, where it is, on the screen
	(bind '(x y) (. *window* :get_pos))
	(bind '(& wh) (. *window* :want_size))
	(bind '(x y ww wh) (view-fit x y (+ w (* 2 (+ (abs (get :border *window*)) (get :shadow *window*)))) wh))
	(. *window* :change_dirty x y ww wh)
	(. (ifn shown *canvas*) :change 0 0 w h)
	(. *window* :layout)
	(setq want wanted))

(defun new-canvas ()
	; (new-canvas)
	;a canvas of the size wanted, if that is not the size there is, drawn
	;on from this frame, put on show once a frame of it is whole
	(unless (eql want size)
		(unless shown (setq shown *canvas*))
		(setq *canvas* (make-canvas want) size want)
		(. render :canvas *canvas*)))

(defun show-canvas ()
	; (show-canvas)
	;a frame of the new canvas is whole: it goes on show, and the old one
	;is let go of; the map over it again
	(.-> shown :sub :free)
	(. *backdrop* :add_child *canvas*)
	(bind '(w h) size)
	(. *canvas* :change 0 0 w h)
	(map-place)
	(. *window* :layout)
	(setq shown :nil))

(defun music-show ()
	;the play button a pause while the music is on, to stop it, its tip
	;what it does
	(defq play (second (. *music* :children)) on (. music :title))
	(. play :set_text (num-to-utf8 (if on +sym_media_pause +sym_media_play)))
	(def play :tip_text (if on "pause" "play"))
	(bar-show))

(defun detail-set ()
	; (detail-set)
	;the knobs of the rungs of detail, +cpu_rungs and +gpu_rungs
	(bind '(trees near) (elem-get +cpu_rungs (. (. detail :cpu) :rung)))
	(bind '(grain sheen dapple shades subs) (elem-get +gpu_rungs (. (. detail :gpu) :rung)))
	(setq grain_reach (n2d grain) sheen_on (n2d sheen) dapple_reach (n2d dapple) sun_on (= shades 1) sub_frames subs
		trees_to trees split_at (n2d near)))

(defun config-default ()
	;the first time
	(scatter (Emap) :version +config_version :circuit +circuit_first :large :nil :music :t :day 60 :ride -1 :riding :t :mode :auto
		:detail_cpu (dec (length +cpu_rungs)) :detail_gpu (dec (length +gpu_rungs))))

(defun config-load ()
	;the defaults with what was kept laid over them,
	;docs/ai_digest/app_configuration.md
	(setq *config* (config-kept +config_file +config_version (config-default))))

(defun config-metres (v)
	; (config-metres v) -> str
	;a doubles of places as text, each to the centimetre, for :eye and :look
	(join (map (lambda (x)
			(defq cm (n2i (floor (+ (* (abs x) +config_cm) +double_1/2))) frac (str (% cm 100)))
			(cat (if (and (< x +double_0) (> cm 0)) "-" "") (str (/ cm 100)) "." (if (< (length frac) 2) (cat "0" frac) frac)))
		v) " "))

(defun config-sample (c)
	; (config-sample c) -> num
	;the road's sample the ride is at
	(defq n (. c :find :n))
	(% (+ (% (n2i (floor (/ ride (. c :find :step)))) n) n) n))

(defun config-save ()
	;the name in the field is the circuit's, :circuit, an old :name let go of;
	;and what the last frame was seen from and drew, kept to be read by
	;people only, never loaded: where the eye is, :eye, the way it looks,
	;:look, its up and right, :up :right, how far across and up the view
	;spreads at a metre ahead, :spread, the canvas's pixels, :size, where
	;the car is, :at, and the road's sample it is at, :sample, the land's
	;chunks drawn, :land, each its level and x and z
	(. *config* :erase :name)
	(scatter *config* :eye (config-metres eye) :look (config-metres forward)
		:up (config-metres up) :right (config-metres right)
		:spread (config-metres (doubles (/ (* +spread_y (n2d (first size))) (n2d (second size))) +spread_y))
		:size (cat (str (first size)) " " (str (second size))) :at (config-metres me_at)
		:sample (if circuit (config-sample circuit) -1)
		:land (join land_drawn ",")
		:large (eql want +large) :music music_on :day (n2i day_at)
		:ride (if circuit (n2i (- ride (* (. circuit :find :length) (floor (/ ride (. circuit :find :length)))))) -1)
		:riding riding :mode mode :detail_cpu (. (. detail :cpu) :rung) :detail_gpu (. (. detail :gpu) :rung))
	(config-keep +config_file *config*))

(defun next-frame ()
	;the next frame, if the last is whole; a new canvas goes on show once
	;a frame of it is whole. Watching the drivers trained race, what the run
	;has said heard first: a race begun takes the app to its circuit, none
	;while it is made
	(if (eql mode :train) (live-poll))
	(unless (or (. render :busy) (not circuit))
		(defq start (pii-time))
		(if shown (show-canvas))
		(new-canvas)
		(draw-frame)
		(setq given start frame_took (- (pii-time) start))))

(defun pointer-at (id rx ry)
	; (pointer-at id rx ry) -> :nil | (sx sy)
	;where on the picture the pointer is, -1 to 1 across and up, rx ry on
	;the view it is over, the picture or the map on it, :nil over neither
	(bind '(w h) size)
	(cond
		((= id (. *canvas* :get_id)))
		((or (= id (. *marker* :get_id)) (= id (. *map* :get_id)))
			(setq rx (+ rx (- w map_px +map_in)) ry (+ ry +map_in)))
		((setq w :nil)))
	(if w (list (- (/ (n2d (* 2 rx)) (n2d w)) +double_1) (- +double_1 (/ (n2d (* 2 ry)) (n2d h))))))

(defun pace ()
	; (pace) -> num
	;how many times what this task took over a frame till the next, +pace,
	;or +pace_gpu when the GPU draws the frames
	(if (eql (get :kind render) :gpu) +pace_gpu +pace))

(defun main ()
	(setq select (task-mboxes +select_size)
		render (Render-tris *canvas* (first land_files) (second land_files)))
	(. render :mesh +mesh_sky (sky-verts) (first sky_files))
	(. render :mesh +mesh_moon (globe-verts 48 24) (first moon_files))
	;a car's body and its wheels, each level, morphing to the next, kept,
	;lib/files/cache.inc, so made the once
	(defq sources (cache-imports (cat *app_root* "car.inc")))
	(each (lambda (level)
			(defq up (if (< level 2) (inc level)))
			(. render :mesh (+ +mesh_body level)
				(cache-made "drive" (cat "car body " (str level)) sources
					(# (shader-verts-str (car-morphed (car-body-verts level) (if up (car-body-verts up))))))
				(first car_files))
			(each (lambda (id wide)
					(. render :mesh (+ id level)
						(cache-made "drive" (cat "car wheel " (str level) " " (str wide)) sources
							(# (shader-verts-str (car-morphed (car-wheel-verts level wide) (if up (car-wheel-verts up wide))))))
						(first car_files)))
				(list +mesh_front +mesh_rear) (list +tyre_front +tyre_rear)))
		'(0 1 2))
	(setq sun_map (Sun-map +sun_texels (first land_sun_files)) near_blank (sun-picture 1))
	;the moon's map, its pixels in shared memory if the host has it, so the
	;nodes that draw a strip each all read the one copy of it
	(setq moon_map (. (shader-strip-picture (canvas-load "lib/gpu/data/moon.cpm" (+ +load_flag_noswap +load_flag_nodes))) :swap +swap_write))
	(config-load)
	(setq day_start (n2d (. *config* :find :day))
		detail (Details (dec (length +cpu_rungs)) (dec (length +gpu_rungs))
			(. *config* :find :detail_cpu) (. *config* :find :detail_gpu) +detail_under +detail_over))
	(detail-set)
	;the size it was, its canvas made that size and on show at once, black,
	;before the window opens: a canvas the size before, under a view made
	;bigger, would leave what is past it to be seen through till a frame
	(when (. *config* :find :large)
		(set-size +large)
		(new-canvas)
		(show-canvas))
	(setq music (Music select +select_music) music_on (. *config* :find :music))
	(if music_on (. music :start))
	(music-show)
	(ride-show)
	;never opened watching the drivers trained, which would start their
	;training unasked: the auto pilot then
	(setq mode (. *config* :find :mode))
	(if (eql mode :train) (setq mode :auto))
	(. *mode* :set_selected (find mode +modes))
	(sounds-open)
	(.-> *canvas* (:fill +argb_black) (:swap +swap_write))
	(def *window* :tip_mbox (elem-get select +select_tip))
	(map-place)
	(. *window* :open)
	;the circuit it was on, and what the user had in the name's field back
	;in it, the one time the app puts anything there
	;where round it the car was, still there as it comes, on its line, and
	;held still there if it was, to look at again
	(setq ride_was (ifn (. *config* :find :ride) -1) riding_was (. *config* :find :riding))
	;what the game shows a run to watch, named by its user, no comma in it,
	;a service's info its last field; a second of the user's numbered, so
	;each has a name, and a tab, of its own
	(defq taken (map (const first) (watch-runs)) run_name (cat "Drive race (" (me-name) ")") n 1)
	(while (find run_name taken)
		(setq n (inc n) run_name (cat "Drive race (" (me-name) " " (str n) ")")))
	(setq my_run (watch-open run_name))
	(circuit-set (. *config* :find :circuit))
	(setq due (+ (pii-time) +timer_rate))
	(mail-timeout (elem-get select +select_timer) +timer_rate 0)
	(while id
		;the sun's map's render's mail first, then the app's, the timer last
		(defq sun_boxes (get :mboxes (. sun_map :render)) suns (length sun_boxes))
		(bind '(idx msg) (. render :read (cat sun_boxes select) (+ suns +select_timer)))
		(cond
			((and idx (< idx suns))
				(. (. sun_map :render) :mail idx msg)
				(. sun_map :poll))
			((progn (if idx (setq idx (- idx suns))) :nil))
			((not idx)
				;a frame that was out is whole: the next at once if it took a
				;tick or more, else the timer gives it
				(and (not (. render :busy)) (>= (- (pii-time) given) (max +timer_rate (* frame_took (pace))))
					(next-frame)))
			((. music :mail idx msg))
			((= idx +select_task) (. jobs :launched msg))
			((= idx +select_reply)
				(when (. jobs :answered msg) (chunk-came msg)))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_main)
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close)
						(setq id :nil))
					((= id +event_max) (set-size +large))
					((= id +event_min) (set-size +small))
					;a circuit typed in, driven by the auto pilot from its start,
					;whatever the way of driving was, watching the drivers
					;trained left
					((= id +event_name)
						(defq name (get :clear_text *name*))
						(when (nempty? (circuit-key name))
							(mode-set :auto)
							(. *mode* :set_selected (find :auto +modes))
							(circuit-set name)))
					((= id +event_prev) (. music :move -1))
					((= id +event_next) (. music :move 1))
					((= id +event_day)
						(setq day_dragged (pii-time)
							day_start (- (/ (* (n2d (get :value *day*)) +day_total) +day_steps)
								(/ (n2d (- (pii-time) began)) (* +second +day_slow)))))
					((= id +event_ride)
						(setq riding (not riding))
						;held, the engine halts at once; let go, it pulls away
						(unless riding (setq engine_gain +double_0 pitch +pitch_idle))
						(ride-show))
					((= id +event_music)
						(setq music_on (not (. music :title)))
						(if music_on (. music :start) (. music :stop))
						(music-show))
					((= id +event_mode)
						(mode-set (elem-get +modes (. *mode* :get_selected))))
					;the pointer over the picture, or the map on it, is the
					;steering wheel, and its buttons the pedals. A first press
					;says which button by its number, 3 the right, a move with
					;them down says them as bits. Let go of a moment after it
					;leaves, not as it goes from the picture onto the map
					((and (= (getf msg +ev_msg_type) +ev_type_mouse)
							(defq at (pointer-at id (getf msg +ev_msg_mouse_rx) (getf msg +ev_msg_mouse_ry))))
						(setq stick at left_at 0)
						(defq buttons (getf msg +ev_msg_mouse_buttons))
						(and (= pressed 0) (/= buttons 0)
							(setq buttons (case buttons (2 2) (3 +right_button) (:t +left_button))))
						(setq pressed buttons)
						(. *window* :event msg))
					((and (= (getf msg +ev_msg_type) +ev_type_exit) (pointer-at id 0 0))
						(setq left_at (pii-time))
						(. *window* :event msg))
					((. *window* :event msg))))
			(:t ;the timer, a frame a tick, if the last is not still out
				(defq start (pii-time))
				(next-frame)
				(defq took (- (pii-time) start))
				;what each side took, the CPU's building it, paced, and the
				;GPU's, from given to shown, (Details)
				(. detail :frame (* took (pace)) (get :took render))
				(setq due (max (+ due (max +timer_rate (* took (pace)))) (pii-time)))
				(mail-timeout (elem-get select +select_timer) (max 1 (- due (pii-time))) 0)
				(. render :tick)
				(. (. sun_map :render) :tick)
				(when (>= (- (defq now (pii-time)) since) 1000000)
					(defq rate (/ (* frames 1000000) (- now since)))
					(and circuit (. detail :fit rate) (detail-set))
					;short, so the row is never wider than the small frame, and
					;the window never wider than the picture; the song's title
					;last, the one part that may be cut short
					(. *status* :set_text (ifn circuit "making the circuit" (cat (str rate) " fps, " (str (/ (defq metres (n2i (. circuit :find :length))) 1000))
							"." (str (/ (% metres 1000) 100)) " km, " (str (n2i (* speed +kmh))) " km/h in "
							(str (inc gear))
							(if (> (+ (defq less_cpu (. (. detail :cpu) :rung)) (defq less_gpu (. (. detail :gpu) :rung))) 0)
								(cat ", less " (str less_cpu) "/" (str less_gpu)) "")
							;how many sub-frames a frame is the mean of, on the GPU
							(sub-frames-status render sub_frames)
							(if (defq song (. music :title)) (cat ", " song) ""))))
					(music-show)
					(setq frames 0 since now)
					(. jobs :refresh 20000000)))))
	(config-save)
	(sounds-close)
	(. music :stop)
	(setq jobs (jobs-end jobs select +select_task +select_reply))
	(. sun_map :close)
	(. render :close)
	(. *window* :close))
