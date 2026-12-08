(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "service/lock/app.inc")
(import "lib/math/matrix.inc")
(import "lib/math/quaternion.inc")
(import "lib/nav/nav.inc")
(import "lib/debug/frame_log.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/detail.inc")
(import "lib/gpu/sub_frames.inc")
(import "lib/gpu/shapes.inc")
(import "./sky.inc")
(import "./rock.inc")
(import "./field.inc")
(import "lib/physics/touch.inc")
(import "./visitor.inc")
(import "apps/media/jukebox/music.inc")
(import "service/audio/app.inc")
(import "lib/audio/wav.inc")

;Space, a voyage in deep space, drawn by a (Render-tris),
;lib/gpu/render_farm.inc, which has the GPU draw it, or on a host with
;none the nodes of this machine, a strip of the frame each. A frame is a
;list of draws, each by its own pair of shaders: the rocks of a field of
;them that the ship flies through, each made by a farm of children and
;slotted in as it comes, rock.inc, its face the moon's; and the sky, deep
;space and its stars, the sun, and the Pillars of Creation with their
;nebula round them, data/README.md. The field is a box of rocks that goes
;on the same every way, so the ship never comes to its end, the eye kept
;in the box and the rocks drawn where they are nearest it. The ship goes
;on ahead, turned by the pointer, or for now of itself, slowly. The
;user's Jukebox favourites play behind it
;
;The sounds are of media/sounds/, each credited in its folder's README.md: the
;klaxon of a buoy armed to go nuclear, media/sounds/alarms/klaxon.wav, cut from
;"jsyd_klaxon2" by jbum (Freesound), via freesound_community on Pixabay,
;pixabay.com/sound-effects/film-special-effects-jsyd-klaxon2-108145/; the
;roar of thrust, media/sounds/engines/thrust.wav, from "thrusters_loop.wav" by
;DJT4NN3R (Freesound), via freesound_community on Pixabay,
;pixabay.com/sound-effects/film-special-effects-thrusters-loopwav-14699/;
;a nuke's boom, media/sounds/explosions/boom.wav, from "Explosion SFX" by
;DRAGON-STUDIO,
;pixabay.com/sound-effects/film-special-effects-explosion-sfx-405455/; a
;missile's launch and blast, media/sounds/engines/launch.wav and
;media/sounds/explosions/blast.wav, from "Missile Explosion" by VoiceBosch,
;pixabay.com/sound-effects/film-special-effects-missile-explosion-168600/;
;the crunches of rocks hitting, media/sounds/impacts/crunch_1.wav to
;crunch_7.wav and crunch_far.wav, from "Impacts 01" by aglinder
;(Freesound), via freesound_community on Pixabay,
;pixabay.com/sound-effects/film-special-effects-impacts-01-73737/; and the
;clunk of the ship hitting a rock, Water's bump, media/sounds/impacts/thud.wav,
;from "Dramatic Thud Stinger" by DRAGON-STUDIO,
;pixabay.com/sound-effects/film-special-effects-dramatic-thud-stinger-631487/;
;all under the Pixabay Content License.

(enums +event +event_user
	(enum mode prev music next))

;the timer is last, what is first in the list is what is read first, and
;a frame can take longer than a tick
(enums +select 0
	(enum main tip task reply music music_song music_tick timer))

;the frame's two sizes, the min and max buttons
(defq +small ''(640 480) +large ''(1024 768))

(defq +timer_rate (/ 1000000 60)
	;the benchmark: the field made in the view, the ship still, the frame log
	;kept, and the app gone after +bench_secs, so a run of it is a run of
	;all the field seen, the same each time, to time a change by
	+bench :nil +bench_secs 60 +bench_near (n2d 60) +bench_far (n2d 400) +bench_spread (n2d 0.4)
	;how many times what this task took over a frame till the next, so it
	;has a third of its node at most, the apps beside it the rest; half its
	;node when the GPU draws the frames, what it takes is then all its own,
	;building them, and under an emulator, all of it slower, the rate is not
	;held down by it
	+pace 3 +pace_gpu 2
	;how many frames the time it paces by takes to come round to a change,
	;so one heavy frame, a nuke's, does not hold back the next ones
	+pace_ease 10
	;how high the frame is at a distance of 1, and how near and far it sees
	+spread_y +double_1/2 +near +double_1 +far (n2d 2000)
	;how fast the eye turns round of itself, a second, when the pointer is
	;not over the picture; and with it, the middle of the picture it does
	;nothing in, and the share of the way to what the pointer asks its turn
	;goes, a second
	+drift (n2d 0.04) +dead (n2d 0.04) +point_rate (n2d 1.4)
	;flying: how fast at most it turns, a second, and how far it leans into
	;a turn; the auto pilot, how far off a swarm it visits, how long it
	;keeps to one, and how hard it turns for it
	+turn_most (n2d 0.45) +lean +double_1/2
	;how stiff the spring of the auto pilot's turn, a second, damped just
	;enough not to go past its heading
	+auto_settle (n2d 1.0)
	+visit_far (n2d 480) +visit_long 40000000
	;how far past a cluster a run through it goes on before the next is
	;chosen, and how much of a count the way to two as big may weigh
	+run_past (n2d 60) +tie_most (n2d 0.9)
	;and with none to visit, how long it wanders before it looks again
	+visit_retry 4000000
	;how long before a big rock visited may be again, and how often a
	;cluster out of sight is put in orbit again, and since when
	+revisit 90000000 +refresh_every 1000000 refreshed 0
	;how hard it turns for the heading it has chosen, how many headings it
	;tries a frame, and how far the pointer at an edge turns the way wanted
	+head_turn (n2d 1.4) +choose_count 7 +stick_reach (n2d 0.6)
	sky_files (list "lib/gpu/shaders/sky_vertex.shader" (cat *app_root* "sky_lit.shader"))
	rock_files (list (cat *app_root* "rock_vertex.shader") (cat *app_root* "rock_lit.shader"))
	grain_files (list (cat *app_root* "grain_vertex.shader") (cat *app_root* "grain_lit.shader"))
	buoy_files (list (cat *app_root* "rock_vertex.shader") (cat *app_root* "buoy_lit.shader"))
	missile_files (list (cat *app_root* "rock_vertex.shader") (cat *app_root* "missile_lit.shader"))
	glow_files (list (cat *app_root* "glow_vertex.shader") (cat *app_root* "glow_lit.shader"))
	;the visitor, visitor.inc: Flight's craft's vertex shader and Space's own
	;metal, and Flight's beam
	visitor_files (list "apps/demos/flight/craft_vertex.shader" (cat *app_root* "visitor_lit.shader"))
	beam_files (list (cat *app_root* "beam_vertex.shader") (cat *app_root* "beam_lit.shader"))
	;its parts' meshes from +mesh_visitor on, by their numbers of Flight's,
	;which have come, the beam's, and what its parts are asked of the farm by
	+mesh_visitor 40 visitor_had (list :nil :nil :nil :nil) +mesh_beam 39 +visitor_ask 100
	;the meshes, by their numbers, the rocks' kinds of each level of detail
	;from its number on, the finest first
	+mesh_sky 1 +mesh_glow 6 +mesh_rocks ''(10 20 28)
	;how far off a rock is drawn at each level of detail but the last, of
	;its size, and from where to where of that it is brought to the
	;level coarser's shape, rock-level
	+rock_lods (doubles (n2d 8) (n2d 24)) +morph_from (n2d 0.6) +morph_to (n2d 0.95)
	;the marker buoys: their mesh, after the rocks', whether it has come,
	;how big a buoy is, which is looked at next, how often each flashes at
	;least and at most, a second, how long a flash is, seconds, how
	;bright between, how bright its lamp lights the rocks, and how far a
	;rock looks for one to be lit by
	+mesh_buoy 18 +mesh_missile 19 missile_had :nil +missile_size +double_3 buoy_had :nil +buoy_size +double_7 buoy_next 0 +flash_least +double_1/4 +flash_most (n2d 1.1)
	+flash_long +double_1/4 +flash_dim (n2d 0.12) +buoy_power +double_6 +buoy_light_far (n2d 170)
	;how hard a hit is at least to throw grains, and how far off at most
	+fx_least (n2d 1.5) +fx_far (n2d 450)
	;a missile's sounds, its launch and its blast, their handles of the
	;audio service; how loud its launch is, and how far off its blast is
	;heard
	launch :nil blast :nil +launch_loud (n2d 0.6) +blast_heard (n2d 400)
	;the rocks a nuke shatters heard cracking, a few, each (due x y z),
	;how many at least and more, and over how long, microseconds
	cracks (list) +cracks_least 3 +cracks_more 2 +crack_spread 700000
	;the sprays of grains hits throw out, each (at born throw kind grain),
	;how big its grains, a hit's or a shattered rock's debris; the meshes of
	;them from +mesh_spray on, how many kinds, grains in each, how big a
	;hit's grain, how long a spray lasts, and how many at most
	sprays (list) +mesh_spray 3 +spray_kinds 3 +spray_grains 64 +grain_size (n2d 0.35)
	;bombs, a click fires one: each (at way born), where it is, how fast
	;which way, and when it was fired; how fast it goes out from the ship,
	;how long its fuse, as long as it takes to go as far as a rock is seen,
	;how many may be out, and its light; blasts, each
	;(at born front), how far its front has gone, how long its light lasts,
	;its light at its brightest, and its glow's size at its least and most;
	;the lights of both this frame, which light a rock before any buoy's,
	;and their glows; and the mouse buttons as they were
	bombs (list) +bomb_speed (n2d 160) +bomb_fuse (n2i (* (n2d 1000000) (/ +rock_far +bomb_speed))) +bombs_most 5
	;how near a buoy's body a missile goes off, and how hard it jostles the
	;buoy along its way, whatever its mass, which keeps its station again
	;in time
	+bomb_buoy_reach (n2d 1.5) +buoy_knock (n2d 12)
	;how fast a knock tips a buoy's lamp over, a second, and how fast that
	;dies away, a share a second: tipped about +buoy_tip / +buoy_tip_fade
	+buoy_tip (n2d 6) +buoy_tip_fade (n2d 3) +buoy_tip_least (n2d 0.01)
	;how slow its rocking must be before it turns back to the ship
	+buoy_tip_calm (n2d 0.5)
	+bomb_light (doubles (n2d 0.6) (n2d 0.5) (n2d 0.35))
	;a bomb's glow, as much bigger as it is further, and its trail: how many
	;glows behind it, seconds of its way apart, each the fainter
	+bomb_glow_far (n2d 0.02) +trail_glows 6 +trail_step (n2d 0.012) +trail_fade (n2d 0.62)
	blasts (list) +blast_life 900000 +blast_light (doubles (n2d 2.6) (n2d 1.8) (n2d 1.0))
	+blast_glow_least (n2d 15) +blast_glow_most (n2d 150) +blast_light_far (n2d 260)
	;a buoy gone nuclear: the klaxon it sounds as it is armed, and the boom
	;as it goes, their handles of the audio service, how long it flashes
	;white, armed, before, and how
	;fast; its blast's reach, strength, how long its light lasts, its light
	;at its brightest and its glow's size at its most; how big the pieces of
	;the debris of a rock it breaks are at least, and for how far off
	klaxon :nil boom :nil +nuke_fuse 3000000 +dive_drag (n2d 6) +dive_least (n2d 0.25) +armed_beat 125000 +armed_flash (doubles (n2d 1.6) (n2d 1.6) (n2d 1.6))
	+nuke_reach (n2d 360) +nuke_strength (n2d 1200) +nuke_life 2500000
	+nuke_light (doubles (n2d 7) (n2d 5.5) (n2d 4)) +nuke_glow (n2d 500)
	+debris_least +double_1/2 +debris_far (n2d 0.005) blast_lamps (list) blast_cells (Fmap 1) blast_glows (list) pressed 0
	;the ship's thrust and drag: whether the right button is held, whether
	;the auto pilot burns, how hard thrust pushes, a second a second, and
	;how much of its speed drag takes, a second, so it slows by itself, its
	;speed under thrust held at most the push over the drag; and the
	;buttons' bits
	;the thrust's roar: its loop's samples, media/sounds/engines/thrust.wav, the
	;stream it is played on, where in the loop it is, its rate, how far
	;ahead of what is heard it is kept, how loud at most, how loud now, eased up as the
	;ship thrusts and dying away as it stops, how fast up, a second, and how
	;fast it dies, a share a second, as a sound does
	thrust_pcm :nil thrust_stream :nil thrust_at 0 thrust_fed 0 +thrust_rate 22050 +thrust_ahead 1100
	+thrust_loud (n2d 0.8) thrust_gain +double_0 +thrust_up +double_6 +thrust_down (n2d 1.7)
	boosting :nil burning :nil +thrust_push (n2d 24) +drag (n2d 0.4)
	+left_button 1 +right_button 4
	+spray_life 2500000 +spray_most 128
	;the auto pilot's speed, a second, its speed as a visitor is watched,
	;the share of it it lets the ship slow to before it burns again, and the
	;least speed the way through the rocks is looked for at; how near a rock
	;the ship may come, how square to it a bump is head on, and how long and
	;how hard the auto pilot turns away after; the ship a body of the field's
	;mover, lib/physics, how heavy, how fast its going turns to where it
	;faces, a share a second, and how fast it is shoved out of a rock; the
	;ship's body and its speed now, the farm that makes the rocks and which
	;levels of each kind have come; the field is field.inc
	+cruise (n2d 34) +swarm_speed (n2d 14) +swarm_near (n2d 150) +watch_speed (n2d 3)
	+burn_from (n2d 0.85) +thread_least (n2d 12)
	+ship_reach (n2d 4) +bump_head_on +double_1/2 +bump_long 2000000 +bump_back (n2d 1.5)
	+ship_mass +double_1 +ship_align (n2d 8) +ship_shove (n2d 30)
	ship :nil ship_speed +cruise jobs :nil
	kinds_had (map! (lambda () (map! (lambda () :nil) '() 0 +rock_levels)) '() 0 +rock_kinds)
	;the Collide of the field's world, lib/physics, for what looks: what is
	;near a place, what a ray meets
	world :nil
	;the crunches of rocks hitting, the near ones and the far one, played as
	;loud as each hit is heard, how quiet a near one and a far one may be
	;and still be played, and how loud a far one is at most; the hits that
	;are heard, how hard at least, how far off at most, how near for a near
	;one, and at most how many a frame
	crunches :nil crunch_far :nil +near_least (n2d 0.26) +far_least (n2d 0.075) +far_most +double_1/2
	+hit_least (n2d 0.8) +hear_far (n2d 300) +hear_near (n2d 110) +hear_most 2
	;the reach of the rock whose crunch is half as loud as the biggest, and
	;how big a blast's crack is heard
	+crunch_size (n2d 12) +blast_size (n2d 100)
	moon_map :nil moon_pixels :nil
	;where the eye is in the box of the field
	eye :nil
	;the pictures, the Pillars and the nebula of all of the sky
	nebula_map :nil sky_map :nil nebula_pixels :nil sky_pixels :nil
	select :nil id :t render :nil frames 0 since (pii-time) began (pii-time)
	;when the last frame was given, how long this task took over it, that
	;eased over frames, what it paces by, and when the next tick of the
	;timer is due
	given 0 frame_took 0 took_avg 0 due 0
	;the size wanted, the size of the canvas drawn on, and the canvas still
	;on show till a frame of a new one is whole
	want +small size +small shown :nil
	;how much less detail it draws, 0 all of it to 4 least, for a machine
	;too slow for all of it, and the ladders that move it by the rate,
	;(Details) of lib/gpu/detail.inc. Each rock drawn is work of this task's,
	;the CPU's, so its less detail draws them less far: how far of all the
	;way at each; the GPU's less, the sub-frames a frame is the mean of,
	;lib/gpu/sub_frames.inc, four to one, then no bump; and how far it draws now, eased to the level's
	;over seconds, its fade with it, so rocks go into the dark sooner, not
	;at once, and the furthest now. A big rock is drawn further, as it is
	;more of the frame, rock-view, all the way from +bulk_full across
	detail 4 bump_less 1 sub_frames 1 ladder :nil
	+view_of (doubles (n2d 1) (n2d 0.85) (n2d 0.85) (n2d 0.7) (n2d 0.55))
	+view_ease (n2d 1.5) draw_share (n2d 0.55) rock_far +rock_far +bulk_full (n2d 40)
	;how far the world is asked for the rocks the frame may see, rock-draws:
	;a rock is drawn to +rock_far and its size more, none so big as the
	;rest of this
	+rock_seen (* +rock_far (n2d 1.25))
	;the music, the user's Jukebox favourites, apps/media/jukebox/music.inc,
	;and whether the user wants it, kept whether or not there is any to play
	music :nil music_on :t
	;the way the eye looks and its up, turned as it goes, when the eye was
	;last turned, and where the pointer is over the picture, -1 to 1 across
	;and up, or :nil when it is not
	forward :nil up :nil turned 0 stick :nil
	;the pilot that turns it, a Nav, lib/nav; the big rock it is visiting,
	;and since when; when the ship last bumped a rock head on,
	;and the way to it
	pilot :nil visit :nil visit_since 0 bumped 0 bump_way :nil
	;the ship's clunk on a rock, Water's bump, and the rocks it touches, a
	;Touches of lib/physics; as loud as it was closing on it, from the
	;softest to the hardest, the softest as loud as
	clunk :nil ship_touches (Touches) +clunk_least +double_2 +clunk_most (n2d 30) +clunk_soft (n2d 0.3)
	;the big rocks visited, by number, and when, so the tour moves on
	visited (Fmap 31)
	;the ship's ping, a short sharp flash of white light now and then: where
	;it is this frame and as bright as it is, its brightness and the dark
	;between, where it is on the ship, up and back from the eye, and how often
	;and how long, microseconds; and each buoy's lamp this frame, where and as
	;bright as it is
	ping_at :nil ping :nil +ping_flash (doubles (n2d 2.5) (n2d 2.5) (n2d 2.7)) +dark (doubles +double_0 +double_0 +double_0)
	+ping_top (n2d 2.5) +ping_back +double_4 +ping_round 1100000 +ping_long 50000
	lamps (list) lamps_near (list) lamp_cells (Fmap 1) lamp_dark (list)
	;each buoy's way up, from its lamp to its float, kept toward the ship's
	;side: how far toward the ship it starts to turn, the dot of the two, and
	;the least it may be, where it turns its fastest, and how fast that is, a
	;share a second
	buoy_axes (list) buoy_wobbles (list) +face_from (n2d 0.2) +face_least (n2d -0.1) +face_rate (n2d 1.2)
	;the heading chosen through the rocks, and the choice of the next one
	;being made, a few headings a frame, field.inc
	heading :nil thread :nil
	;the way of flying, :auto or :mouse
	mode :auto
	;the size, the music and the detail, as they were when last closed,
	;(config-save)
	*config* :nil +config_version 100 +config_file (cat (get :home *env*) "space.tre"))

;the numbers of the functions below: a second, of (pii-time); the least
;size of a rock the tour seeks out, the least it is ahead, and how far to
;its side it is passed; the bob of the eye on the tour and how long it
;takes; the longest step of time a frame; the least a crunch throws its
;grains; the most a sound is to one side; a spray grain's least way out
;and the spread past it; how far
;apart in their flashing the buoys are; the thrust's least loudness that
;is heard; how far past the rocks drawn is out of sight; a shattered
;rock's spread of throw; how far behind a missile its nozzle is, the least
;size of its glow, how its trail's glows shrink, and how bright a blast's
;glow is; the dot of a buoy's way up that is straight down; how long a
;buoy takes to turn round; where its body is along it; the least size of
;its glow and how it grows with its light; the longest step of the rocks'
;meeting; how far behind the eye a crunch is sprayed, how fast a meeting
;is heard as loud as it goes, how fast a blast is heard to crunch, the
;least throw of a shattered rock, how far ahead of the eye a missile is
;fired from, how bright a missile's glow is, and how much of a buoy's own
;lamp lights it
(defq +second (n2d 1000000) +visit_side (n2d 12)
	+bob +double_1/20 +bob_long (n2d 9000000) +dt_most +double_1/10 +spray_throw_least (n2d 1.5)
	+pan_most (n2d 255) +grain_least +double_1/5 +grain_spread (n2d 0.8)
	+beat_apart (n2d 0.37) +thrust_quiet (n2d 0.01) +out_of_sight (n2d 60) +shatter_throw (n2d 14)
	+nozzle_back (n2d 0.8) +bomb_glow_least (n2d 1.5) +trail_shrink (n2d 0.85)
	+blast_glow_bright (n2d 1.5) +tilt_flip (n2d -0.999) +buoy_turn_long (n2d 4000000)
	+buoy_body (n2d 0.72) +glow_least (n2d 0.6) +glow_grow (n2d 1.4) +meet_dt_most +double_1/20
	+behind_most +double_-10 +loud_speed +double_4 +blast_crunch +double_8
	+shatter_throw_least +double_8 +missile_ahead +double_4 +bomb_bright +double_5
	+buoy_self (n2d 1.5))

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
	(ui-title-bar _ "Space" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		;the way of flying, the auto pilot or the pointer
		(. (ui-radio-bar *mode* (+sym_auto +sym_select)) :connect +event_mode)
		(ui-tool-bar *music* (:paper :paper_toolbar2)
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_prev))
		(ui-label *status* (:text "..." :font :font_body)))
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first +small) :min_height (second +small))
		(ui-element *canvas* (make-canvas +small)))
	;the picture's credit, its licence has it seen by all who see it
	(ui-label _ (:text "Pillars of Creation: NASA, ESA/Hubble and the Hubble Heritage Team"
		:font :font_small)))

(ui-tool-tips *mode* '("auto pilot" "mouse"))
(ui-tool-tips *music* '("prev" "play" "next"))

(defun picture (file &optional side)
	; (picture file [side]) -> canvas
	;a picture of the app's data, its pixels in shared memory if the host
	;has it, so the nodes that draw a strip each all read the one copy;
	;rescaled to a square of side pixels if that is given, as a GPU likes
	;a picture best
	(defq canvas (canvas-load (cat *app_root* "data/" file) (+ +load_flag_noswap +load_flag_nodes)))
	(when side
		(defq square (Canvas side side))
		(. square :resize canvas)
		(setq canvas square))
	(. (shader-strip-picture canvas) :swap +swap_write))

(defun visit-want (right)
	; (visit-want right) -> doubles
	;the way the auto pilot wants to go: a run through the cluster of the
	;most rocks near enough and not visited lately, wherever it is, of two as
	;many the one more ahead and nearer; toward a place just beside
	;the middle of its mass, so the ship goes through the swarm, till it is
	;well past it, then the next. With none, a slow wander, a while before
	;it looks again, so a choice is made the once, not each frame. A
	;cluster by its number, its middle where its mass is now
	(defq now (pii-time))
	(bind '(ex ey ez) eye)
	(and visit (empty? (elem-get clusters visit)) (setq visit :nil))
	(when (or (> (- now visit_since) (if visit +visit_long +visit_retry))
			(and visit (cluster-of visit) (< (place-ahead (first (cluster-of visit))) (neg +run_past))))
		(setq visit :nil visit_since now)
		(defq best +double_0)
		(each (lambda (members)
				(when (and (nempty? members) (defq info (cluster-of (!))))
					(defq mid (first info) far (place-distance mid) been (. visited :find (!)))
					(when (and (< far +visit_far) (or (not been) (> (- now been) +revisit)))
						(defq facing (/ (place-ahead mid) (max far +double_1))
							score (+ (n2d (length members)) (/ (* +tie_most (+ +double_1 facing))
								(* +double_2 (+ +double_1 (/ far +visit_far))))))
						(when (> score best) (setq visit (!) best score)))))
			clusters)
		(if visit (. visited :insert visit now)))
	(cond
		((< (- now bumped) +bump_long)
			;bumped a rock head on: away from it, back and aside, a while
			(sky-unit (nums-sub forward (nums-scale bump_way +bump_back))))
		((and visit (cluster-of visit))
			;toward a place just beside it, out from it across the ship's way,
			;so the ship goes through the swarm round it
			(bind '(at & bulk &ignore) (cluster-of visit))
			(defq r (way-from-eye at eye) side (if (>= (nums-dot r right) +double_0) +double_-1 +double_1))
			(sky-unit (nums-add r (nums-scale right (* side (+ (* bulk +station_reach) +visit_side))))))
		((sky-unit (nums-add forward (nums-add (nums-scale right +drift)
			(nums-scale up (* +bob (sin (/ (n2d now) +bob_long))))))))))

(defun place-ahead (at)
	; (place-ahead at) -> double
	;how far ahead of the eye a place is, along its way, where it is nearest
	(nums-dot (way-from-eye at eye) forward))

(defun place-distance (at)
	; (place-distance at) -> double
	;how far from the eye a place is, where it is nearest
	(sqrt (nums-dot (defq r (way-from-eye at eye)) r)))

(defun place-near (at)
	; (place-near at) -> doubles
	;a place where it is nearest the eye, of all it is as the box goes on
	(nums-add (way-from-eye at eye) eye))

(defun hear-near (at far)
	; (hear-near at far) -> double
	;how near a sound at a place is, 1 at the eye to 0 as far as far or more
	(max +double_0 (- +double_1 (/ (place-distance at) far))))

(defun debris (at &optional small)
	; (debris at [small])
	;a shower of debris born at a place, thrown out as hard as by chance,
	;its pieces as big as a few pixels however far off, or the least, small
	(push sprays (list at (pii-time) (+ +shatter_throw_least (* +shatter_throw (rnd))) (random +spray_kinds)
		(if small +debris_least (max +debris_least (* (place-distance at) +debris_far))))))

(defun ship-burn (dt)
	; (ship-burn dt)
	;the auto pilot's thrust: a burn up to the speed it wants, then coasting
	;as drag slows the ship, until it is down to a share of it and it burns
	;again. Its speed a run's, fast on the way to a cluster and slow in its
	;swarm, to weave through it; the more the ship faces its heading, so it
	;turns first and goes after, and hardly any as it watches a visitor, the
	;time it keeps to the rock it visits held as it does
	(defq watching (find visit_phase '(:come :pace :probe :startled))
		run (if (and visit (defq info (cluster-of visit)) (< (place-distance (first info)) +swarm_near)) +swarm_speed +cruise)
		want (if watching +watch_speed (* run (max +double_0 (nums-dot forward heading)))))
	(if watching (setq visit_since (+ visit_since (n2i (* dt +second)))))
	(setq burning (and (eql mode :auto)
		(if burning (< ship_speed want) (< ship_speed (* want +burn_from))))))

(defun turn-eye ()
	; (turn-eye) -> dt
	;the eye turned, across about its up and up and down about its across,
	;toward a heading chosen through the rocks, rocks-thread, round the way
	;the auto pilot wants, or straight where the pointer is, which steers.
	;The turn is eased to what is wanted, and no faster than a ship turns. It leans into a
	;turn, and comes upright again of the galaxy's up. Its ways are made
	;square and of length 1 again, so they do not drift. The seconds since
	;last time
	(defq now (pii-time) dt (min (/ (n2d (- now turned)) +second) +dt_most)
		right (sky-cross forward up))
	(setq turned now)
	;the pilot, a Nav, lib/nav, turns it: toward the pointer, a player's
	;turn, gentle near the middle and still as it is let go; or the auto
	;pilot's, sprung toward a heading chosen through the rocks round the way
	;it wants, threading the needle: a choice a few frames long, a few
	;headings a frame, the next begun as one is made. Up the galaxy's, and
	;leant into a turn
	(unless pilot
		(setq pilot (Nav eye forward up))
		(def pilot :k +auto_settle :turn_most +turn_most :lean (* +head_turn +lean) :lean_most (* +turn_most +lean)
			:upright_from +double_1/2 :upright_over +double_1/2 :stick_reach +stick_reach :stick_dead +dead
			:stick_bend +double_2 :point_rate +point_rate :point_most +turn_most))
	(def pilot :at eye :way forward :up up :turn (quat-frame forward up))
	(cond
		((eql mode :mouse)
			(setq thread :nil heading forward)
			(def pilot :stick stick)
			(nav-turn-pointer pilot dt))
		(:t (unless thread
				(setq thread (thread-start eye (max ship_speed +thread_least) (visit-want right) right up :t heading)))
			(defq step (thread-step thread +choose_count))
			(if (nums? step) (setq heading step thread :nil) (setq thread step))
			(unless heading (setq heading forward))
			(nav-turn-to pilot (quat-frame heading (nav-up-lean pilot heading dt)) dt)))
	(setq forward (get :way pilot) up (get :up pilot))
	dt)

(defun view-sides (right up spread_x)
	; (view-sides right up spread_x) -> (side ...)
	;the four sides of what the frame sees, each the way in, square to a
	;plane through the eye, of length 1: a place is seen if it is not out
	;past any of them
	(map (lambda ((s across)) (sky-unit (nums-add (nums-scale forward s) across)))
		(list (list spread_x (nums-scale right +double_-1)) (list spread_x right)
			(list +spread_y (nums-scale up +double_-1)) (list +spread_y up))))

(defun seen? (r reach sides)
	; (seen? r reach sides) -> :t | :nil
	;a ball so far from the eye, r the way to it, of so much reach, is it
	;in what the frame sees, any of it
	(every (# (> (nums-dot r %0) (neg reach))) sides))

(defun drawn? (r reach sides)
	; (drawn? r reach sides) -> :t | :nil
	;is a ball so far from the eye, r the way to it, near enough to be
	;drawn, and any of it in what the frame sees
	(and (< (nums-dot r r) (* rock_far rock_far)) (seen? r reach sides)))

(defun rock-view (bulk)
	; (rock-view bulk) -> double
	;how much of the way a rock of a size is drawn: with less detail,
	;draw_share of it, but a big one more, as it is more of the frame, all
	;of it from +bulk_full across, as the rocks' shader fades them
	(min +double_1 (+ draw_share (* (- +double_1 draw_share) (/ bulk +bulk_full)))))

(defun rock-level (kind by)
	; (rock-level kind by) -> :nil | (level morph)
	;the level of detail a rock of a kind is drawn at, by how far off it is
	;of its size, and how far it is brought to the level coarser's shape:
	;none at all short of +morph_from of the way to where that one takes
	;its place, all of it by +morph_to. The finest is the GPU's only, a
	;CPU's render a level coarser at most; and a level not come yet, the
	;nearest that has, coarser first. :nil, none of the kind has come
	(defq want (ifn (some (# (if (< by %0) (!))) +rock_lods) (length +rock_lods))
		want (if (eql (get :kind render) :gpu) want (max want 1)) had (elem-get kinds_had kind)
		level (cond
			((elem-get had want) want)
			((some! (# (if %0 (!))) (list had) :nil (inc want) +rock_levels))
			((some! (# (if %0 (!))) (list had) :nil want 0))))
	(if level (list level (if (< level (length +rock_lods))
		(min +double_1 (max +double_0 (/ (- (/ by (elem-get +rock_lods level)) +morph_from) (- +morph_to +morph_from))))
		+double_0))))

(defun rock-draws (view sides)
	; (rock-draws view sides) -> draws
	;the rocks near enough and in what the frame sees, any of them, each
	;where it is nearest the eye of all the places it is as the box goes on,
	;turned as far as it has tumbled, as big as it is. The world says which
	;may be, its view, lib/physics, by its grid and in VP, so only those
	;are looked at here, in the rocks' own order
	;the pixel shader's inputs the one list for all of them, so packed the
	;once; what is each rock's own goes to the vertex shader, and on
	(defq out (list) pictures (list moon_map nebula_map) pvals (list (list 'sun sun_at) (list 'eye eye) (list 'rough (if (= bump_less 0) +double_1 +double_0))
			(list 'sun_light sun_light) (list 'pillars_at pillars_at) (list 'pillars_light pillars_light)
			(list 'fade_near +fade_near) (list 'fade_far +fade_far) (list 'draw_share draw_share)
			(list 'ping_at ping_at) (list 'ping ping)
			(list 'surface_pixels moon_pixels) (list 'nebula_pixels nebula_pixels)))
	(defq count (length rocks))
	(each (lambda (i)
			(bind '(at drift bulk kind spin patch &ignore) (elem-get rocks i))
			(defq r (way-from-eye at eye) far (sqrt (nums-dot r r)))
			(when (and (< (- far bulk) (* +rock_far (rock-view bulk)))
					(defq lod (rock-level kind (/ far bulk)))
					(seen? r (* bulk (elem-get kind_reach kind)) sides))
				(bind '(level morph) lod)
				(bind '(nx ny nz) (nums-add r eye r))
				(push out (list (+ (elem-get +mesh_rocks level) kind)
					(cat (list (list 'model (rock-model spin bulk nx ny nz))
						(list 'lens view) (list 'eye eye) (list 'rock_patch patch) (list 'rock_bulk bulk)
						(list 'morph morph))
						(rock-buoy nx ny nz))
					pvals pictures rock_files))))
		;the rocks are the world's first things, the buoys after them
		(sort (reduce (lambda (seen i) (if (< i count) (push seen i) seen))
			(. (field-physics) :view eye (apply (const cat) sides) +rock_seen) (list)) (const -)))
	out)

(defun crunch-load (name)
	; (crunch-load name) -> :nil | handle
	;a crunch loaded into the audio service; :nil with no audio service
	(if (num? (defq handle (audio-add-rpc (cat "media/sounds/impacts/" name ".wav")))) handle))

(defun cracks-due ()
	; (cracks-due)
	;the cracks of the rocks a nuke shattered whose moment has come, heard
	;as hits, as hard as a blast's
	(defq now (pii-time))
	(setq cracks (filter (lambda ((due x y z))
			(cond ((> due now)) ((push hits (list x y z +blast_crunch +blast_size)) :nil)))
		cracks)))

(defun hear-hits ()
	;the hits of the rocks since last time that are hard enough heard, the
	;loudest few of those near enough: a near crunch close by, the far one
	;further off, as loud as the hit was hard and the rock that hit big, the
	;less the further, from the side of the eye it is on, behind as well as
	;ahead. Those not heard are let go of
	(defq right (sky-cross forward up) heard (list))
	(each (lambda ((x y z speed size))
			(when (> speed +hit_least)
				(defq r (way-from-eye (doubles x y z) eye) d (sqrt (+ (nums-dot r r) +double_1)))
				;near enough to see and ahead of the eye, and hard enough, a spray
				;of grains thrown out, as fast as it was hard
				(when (and (< d +fx_far) (> speed +fx_least) (> (nums-dot r forward) +behind_most))
					(push sprays (list (doubles x y z) (pii-time) (+ +spray_throw_least (* +double_2 speed))
						(random +spray_kinds) +grain_size))
					(if (> (length sprays) +spray_most) (setq sprays (slice sprays 1 -1))))
				(when (< d +hear_far)
					(defq near (- +double_1 (/ d +hear_far))
						loud (* (min +double_1 (/ speed +loud_speed)) (/ size (+ size +crunch_size)) near near))
					(push heard (list loud d (/ (nums-dot r right) d))))))
		hits)
	(setq hits (list))
	;none with no audio service on this node, its sounds have no handles
	(when crunch_far
		(defq first_crunch (random (length crunches)))
		(each! (lambda ((loud d side))
				;a crunch near, each heard together a different one, from one at
				;random on, as the same played together adds to many times as
				;loud; the far one further off; played as loud as the hit is
				;heard, none too quiet to hear, the far one at most half
				(defq near (< d +hear_near))
				(if (> loud (if near +near_least +far_least))
					(audio-play-rpc (if near (elem-get crunches (% (+ first_crunch (!)) (length crunches))) crunch_far)
						(n2i (* side +pan_most)) (if near loud (min loud +far_most)))))
			(list (sort heard (lambda (a b) (if (> (first a) (first b)) -1 1)))) 0 (min +hear_most (length heard)))))

(defun spray-verts ()
	; (spray-verts) -> floats
	;the grains of a spray, each a little square of two triangles, every
	;corner of it its corner and its grain's way and speed, -1 to 1 each
	;way, a few fast and most slower
	(defq out (cap (* +spray_grains 30) (doubles)))
	(times +spray_grains
		(defq way (nums-scale (rnd-way) (+ +grain_least (* +grain_spread (rnd) (rnd)))))
		(bind '(wx wy wz) way)
		(each (lambda ((cx cy)) (push out cx cy wx wy wz))
			(const `'((,+double_-1 ,+double_-1) (,+double_1 ,+double_-1) (,+double_1 ,+double_1)
				(,+double_-1 ,+double_-1) (,+double_1 ,+double_1) (,+double_-1 ,+double_1)))))
	(nums-convert out (floats)))

(defun spray-draws (view right up sides)
	; (spray-draws view right up sides) -> draws
	;the sprays still going, their grains where the GPU has taken them;
	;those gone let go of
	(defq now (pii-time) out (list))
	(setq sprays (filter (lambda ((& born &ignore)) (< (- now born) +spray_life)) sprays))
	(each (lambda ((at born throw kind grain))
			(defq since (/ (n2d (- now born)) +second) r (way-from-eye at eye))
			(if (seen? r (+ (* throw since) +double_1) sides)
				(push out (list (+ +mesh_spray kind)
					(list (list 'middle (nums-add r eye))
						(list 'seconds since) (list 'throw throw) (list 'grain grain)
						(list 'right right) (list 'up up) (list 'lens view))
					(list (list 'age (/ (* since +second) (n2d +spray_life)))
						(list 'sun_light sun_light) (list 'pillars_light pillars_light))
					'() grain_files))))
		sprays)
	out)

(defun buoy-lamps ()
	;each buoy's lamp now: where it is, nearest the eye, on top of the buoy,
	;and as bright as it is, a flash of its colour or the dim glow between,
	;flashing the faster the greater its hazard, each in its own time
	(defq now (/ (n2d (pii-time)) +second))
	(setq lamps (map (lambda ((at & hazard colour & & & armed &ignore))
			(defq rate (+ +flash_least (* hazard (- +flash_most +flash_least)))
				beat (+ (* now rate) (* (n2d (!)) +beat_apart))
				on (< (- beat (floor beat)) (* rate +flash_long)))
			(list (place-near at)
				;one armed to go nuclear flashes white, fast
				(if (> armed 0)
					(if (< (% (- (pii-time) armed) +armed_beat) (/ +armed_beat 2)) +armed_flash (nums-scale +armed_flash +flash_dim))
					(nums-scale colour (if on +double_1 +flash_dim)))))
		buoys)
		;and those near enough to the eye to light a rock it sees
		lamps_near (filter (lambda ((at &ignore))
				(< (nums-dot (defq d (nums-sub at eye)) d) (* (+ rock_far +buoy_light_far) (+ rock_far +buoy_light_far))))
			lamps)
		lamp_cells (lamp-cells lamps_near +buoy_light_far)
		;the one lamp of the frame of a rock no lamp lights, at the eye, dark
		lamp_dark (list (list 'rock_lamp_at eye) (list 'rock_lamp +dark))))

(defun lamp-spans (v cell)
	; (lamp-spans v cell) -> (v0 v v1)
	;a place in each of the three cells a lamp at v reaches over, each as
	;wide as its reach
	(list (- v cell) v (+ v cell)))

(defun lamp-key (x y z cell)
	; (lamp-key x y z cell) -> num
	;the cell of the lamps a place is in, cells as wide as a lamp lights,
	;round the eye
	(+ (* (+ (n2i (floor (/ x cell))) 4096) 67108864)
		(* (+ (n2i (floor (/ y cell))) 4096) 8192) (+ (n2i (floor (/ z cell))) 4096)))

(defun lamp-cells (near cell)
	; (lamp-cells near cell) -> fmap
	;the lamps near by the cells they may light a rock in, each in every
	;cell its reach, cell, is over, three each way, so a rock looks over
	;only those of its own cell, rock-buoy; each as (x y z at colour)
	(defq cells (Fmap 101))
	(each (lambda ((at colour))
			(bind '(x y z) at)
			(defq lamp (list x y z at colour))
			(each (lambda (cx)
					(each (lambda (cy)
							(each (lambda (cz)
									(defq key (lamp-key cx cy cz cell) had (. cells :find key))
									(if had (push had lamp) (. cells :insert key (list lamp))))
								(lamp-spans z cell)))
						(lamp-spans y cell)))
				(lamp-spans x cell)))
		near)
	cells)

(defun thrust-load ()
	; (thrust-load) -> :nil | doubles
	;the boost's roar, its loop's samples read as numbers, :nil if not
	(when (defq in (file-stream "media/sounds/engines/thrust.wav"))
		(bind '(rate channels bits bytes) (WAV-info in))
		(and (= rate +thrust_rate) (= channels 1) (= bits 16) (defq data (read-blk in bytes))
			(nums-convert (push (shorts) data) (doubles) :t))))

(defun thrust-feed (dt)
	;the roar as the right button is held, quickly up, and as it is let go
	;dying away as a sound does, the less the quieter, a tail of a second
	;or so, from a place at random in its loop each boost:
	;written to its stream ahead of what is heard, two frames at the least,
	;(audio-stream-lead), none when it has died away. A stream not written to for a
	;while is let go of by the audio service, and is opened again
	;the lead kept, of the gap since the last frame's feed
	(defq now (pii-time) ahead (audio-stream-lead +thrust_rate +thrust_ahead (- now thrust_fed)))
	(setq thrust_fed now)
	(defq thrusting (or boosting burning))
	(and thrusting (< thrust_gain +thrust_quiet) thrust_pcm
		(setq thrust_at (random (length thrust_pcm))))
	(setq thrust_gain (if thrusting
		(min +double_1 (+ thrust_gain (* dt +thrust_up)))
		(* thrust_gain (- +double_1 (min +double_1 (* dt +thrust_down))))))
	(defq loud thrust_gain)
	(when (and thrust_pcm (> loud +thrust_quiet))
		(unless thrust_stream (setq thrust_stream (audio-stream-open-rpc +thrust_rate 1)))
		(when thrust_stream
			(cond
				((not (defq left (audio-stream-left-rpc thrust_stream)))
					;no answer, or none of it: let go of, so it is not kept for nothing
					(audio-stream-close-rpc thrust_stream) (setq thrust_stream :nil))
				((< left ahead)
					(defq count (- (* 2 ahead) left) long (length thrust_pcm) end (+ thrust_at count)
						part (if (<= end long) (slice thrust_pcm thrust_at end)
							(cat (slice thrust_pcm thrust_at -1) (slice thrust_pcm 0 (- end long))))
						pcm (nums-convert (nums-scale part (* +thrust_loud loud loud)) (shorts))
						bytes (* (length pcm) 2))
					(setq thrust_at (% end long))
					(audio-stream-write-rpc thrust_stream (obj-set (str-alloc bytes) +str_data bytes pcm)))))))

(defun in-view? (at sides)
	; (in-view? at sides) -> :t | :nil
	;is a place near enough to be drawn, and in what the frame sees
	(drawn? (way-from-eye at eye) +buoy_size sides))

(defun side-of (at)
	; (side-of at) -> num
	;the pan of a sound at a place, -255 full left to 255 full right, by
	;the side of the eye it is on
	(defq r (way-from-eye at eye))
	(n2i (* +pan_most (/ (nums-dot r (sky-cross forward up)) (sqrt (+ (nums-dot r r) +double_1))))))

(defun buoy-dive (i buoy now)
	; (buoy-dive i buoy now)
	;an armed buoy flown into its cluster's middle, there as its fuse ends:
	;its body drawn hard to the velocity that takes it there in the time it
	;has left, as well as its cluster's own, so it goes off in the heart of
	;the heap
	(bind '(at & & & station & & armed &ignore) buoy)
	(when (defq info (cluster-of station))
		(bind '(mid vel &ignore) info)
		(defq left (max +dive_least (/ (n2d (- (+ armed +nuke_fuse) now)) +second)))
		(. (field-mover) :set (+ (length rocks) i) :drag +dive_drag
			:flow (nums-add vel (nums-scale (way-from-eye mid at) (recip left))))))

(defun buoys-nuke (sides)
	;a buoy of a cluster too crowded for +nuke_looks looks running, and not
	;resting after going nuclear, armed,
	;if it or the middle of its cluster's mass is in view, near enough to
	;be drawn and in what the frame sees, sides; never one of no cluster,
	;as only a heap drawn slows the frames and it is a sight to see, the
	;klaxon sounding; and three seconds after, flashing white, gone
	;nuclear: each rock in its core struck as a missile strikes, the
	;more the nearer, rocks-in-core, each broken once or shattered,
	;rocks-damage, grains thrown out where those near the eye broke, and a
	;blast far bigger than a missile's, its light, glow and front,
	;throwing them all out, heard
	;one going off a frame, the others of a heap the frames after, so no
	;frame breaks more than one nuke's rocks
	(defq now (pii-time) boomed :nil)
	(each (lambda (buoy)
			(bind '(at & & & & & over armed &ignore) buoy)
			(cond
				((and (= armed 0) (>= over +nuke_looks)
						(defq station (elem-get buoy 4)) (defq info (cluster-of station))
						(or (in-view? at sides) (in-view? (first info) sides)))
					(elem-set buoy 7 now)
					;the klaxon, once, from the side it is on, as loud wherever
					(if (num? klaxon) (audio-play-rpc klaxon (side-of at))))
				((and (> armed 0) (<= (- now armed) +nuke_fuse)) (buoy-dive (!) buoy now))
				;its fuse run, its cluster's account looked at again, fresh: no
				;more too hazardous, its pieces flown, or it and its middle out
				;of view, it stands down, no boom, back to its station
				((and (> armed 0) (not (and (defq station (elem-get buoy 4)) (defq info (cluster-of station))
						(>= (elem-get info 4) +nuke_hazard) (or (in-view? at sides) (in-view? (first info) sides)))))
					(elem-set buoy 6 0)
					(elem-set buoy 7 0)
					(buoy-follow (!)))
				;passed its look again, another of the heap gone off this frame,
				;it goes the next, -1 its fuse run, not looked at again
				((and boomed (/= armed 0)) (elem-set buoy 7 -1))
				((/= armed 0)
					(setq boomed :t)
					(defq nuke_t0 (pii-time) shattered (map (const first) (rocks-damage (rocks-in-core at) eye (+ +rock_far +out_of_sight))))
					(if frame_log (. frame_log :add :nuke (- (pii-time) nuke_t0)))
					;each it broke, split or shattered, a shower of debris, its pieces
					;as big as a few pixels however far off; those out of view would
					;not be seen
					(each (# (if (in-view? %0 sides) (debris %0))) shattered)
					(if (> (length sprays) +spray_most) (setq sprays (slice sprays (- (length sprays) +spray_most) -1)))
					(push blasts (list (cat at) now +double_0 +nuke_reach +nuke_strength +nuke_life +nuke_light +nuke_glow :t))
					;its boom, from the side it is on, as loud wherever, and the rocks
					;crunching
					(if (num? boom) (audio-play-rpc boom (side-of at)))
					;a few of the small rocks it shatters heard cracking, each from
					;where it was, at a moment by chance as the blast goes out
					(each! (lambda (p)
							(push cracks (list (+ now (random +crack_spread)) (first p) (second p) (third p))))
						(list shattered) 0 (min (length shattered) (+ +cracks_least (random (inc +cracks_more)))))
					;its looks counted again from none, its cluster's account as it
					;is now, its shattered gone, while the blast throws the pieces
					;out of it; if a heap is there still when it has looked again,
					;it goes off again, wearing it down
					(elem-set buoy 6 0)
					(elem-set buoy 7 0)
					(buoy-follow (!))
					(clusters-summarise))))
		buoys))

(defun ship-clunk (touching)
	; (ship-clunk touching)
	;the clunk of the ship on a rock, (id depth way) each of those it
	;touches now: heard as a rock comes in to those it touches, never as
	;one goes, from the side of the one come, as loud as the ship was
	;closing on it, before it is stopped
	(defq come (. ship_touches :update (pii-time) (map (const first) touching)))
	(when (and (num? clunk) (nempty? come))
		(bind '(id & way &ignore) (some (# (if (= (first %0) (first come)) %0)) touching))
		(defq closing (nums-dot (. mover :velocity ship) way)
			loud (max +double_0 (min +double_1 (/ (- closing +clunk_least) (- +clunk_most +clunk_least)))))
		(audio-play-rpc clunk (side-of (. world :centre id)) (+ +clunk_soft (* (- +double_1 +clunk_soft) loud)))))

(defun bomb-fire (sx sy)
	;a bomb fired from the ship, through where the picture was clicked, sx
	;and sy -1 to 1 across and up it, going with the ship as well
	(bind '(w h) size)
	(defq right (sky-cross forward up) spread_x (/ (* +spread_y (n2d w)) (n2d h))
		way (sky-unit (nums-add forward (nums-add (nums-scale right (* sx spread_x)) (nums-scale up (* sy +spread_y))))))
	;a body of the field's mover, flying on as it was fired
	(when (< (length bombs) +bombs_most)
		(defq at (nums-add eye (nums-scale way +missile_ahead))
			vel (nums-add (nums-scale way +bomb_speed) (nums-scale forward ship_speed)))
		(push bombs (list at vel (pii-time) (. mover :add at vel)))
		;its launch, from the ship
		(if (num? launch) (audio-play-rpc launch 0 +launch_loud))))

(defun buoy-tip (i way)
	; (buoy-tip i way)
	;buoy i knocked going way: its lamp tipped over along the way, a spin
	;of its way up across the way, dying away, buoys-face; hit along its
	;way up, not tipped
	(defq axis (elem-get buoy_axes i) across (sky-cross axis (sky-unit way)))
	(when (> (sqrt (nums-dot across across)) +buoy_tip_least)
		(defq wobble (elem-get buoy_wobbles i))
		(each! (lambda (v) (elem-set wobble (!) v))
			(list (nums-add wobble (nums-scale (sky-unit across) +buoy_tip))))))

(defun bomb-buoy (at)
	; (bomb-buoy at) -> :nil | num
	;the buoy a missile at a place has hit, its body of the mover, if any:
	;the world's bodies a buoy's mask meets there, of the buoys, after the
	;rocks
	(defq owners (get :owners world) n (length rocks))
	(some (lambda ((id &ignore)) (if (>= (defq owner (elem-get owners id)) n) owner))
		(. world :near at +bomb_buoy_reach +type_buoy)))

(defun bombs-move (dt)
	;each bomb, on by the field's mover, gone at the end of its fuse, as far
	;as a rock is seen, unseen and unheard, taken by a buoy it hits, or gone
	;off in the reach of a rock or the visitor: a blast, and hits at its middle, so it is heard
	;and throws out grains as a hit does, its body let go of. Each blast's
	;front on, the rocks it goes over thrown out, rocks-blast, till its light
	;is gone
	(defq now (pii-time))
	(setq bombs (filter (lambda ((at way born id))
			(cond
				((> (- now born) +bomb_fuse)
					(. mover :remove id)
					:nil)
				((defq knocked (bomb-buoy at))
					;a buoy hit: it takes the missile, no blast, knocked along the
					;missile's way, its lamp rocked over, sparks and a clunk heard
					;as a crunch is, the less the further off, none past +hear_far
					(. mover :push knocked (nums-scale (sky-unit way) +buoy_knock))
					(buoy-tip (- knocked (length rocks)) way)
					(debris (cat at) :t)
					(defq near (hear-near at +hear_far))
					(and (num? clunk) (> near +double_0) (audio-play-rpc clunk (side-of at) (* near near)))
					(. mover :remove id)
					:nil)
				((or
						;the visitor hit: debris thrown off it, and it bolts
						(when (visitor-hit? at)
							(debris (cat at) :t)
							:t)
						(when (defq struck (rock-at at))
							;the rock it hits spun by where it is struck, debris thrown
							;off it there, and after enough hits broken, or the
							;smallest shattered, its one hit, rocks-damage
							(rock-strike struck at (sky-unit way))
							(debris (cat at))
							(defq middle (cat (first struck))
								broke (nempty? (rocks-damage (list (list (find struck rocks) 1)) eye (+ +rock_far +out_of_sight))))
							;broken or shattered, heard, and a shower of debris born where
							;it broke, between its pieces
							(when broke
								(bind '(x y z) at)
								(times 4 (push hits (list x y z +blast_crunch +blast_size)))
								(debris middle))
							:t))
					(push blasts (list (cat at) now +double_0 +blast_reach +blast_strength +blast_life +blast_light +blast_glow_most :nil))
					;its blast heard from its side, the less the further off; a crunch
					;only if it broke a rock, above, and as the rocks it throws meet
					(and (num? blast) (> (defq near (hear-near at +blast_heard)) +double_0)
						(audio-play-rpc blast (side-of at) (* near near)))
					(. mover :remove id)
					:nil)
				(:t)))
		bombs)
		blasts (filter (lambda (blast)
			(bind '(at born from reach strength life & & calm) blast)
			(defq to (* +blast_front (/ (n2d (- now born)) +second)))
			(if (< from reach) (rocks-blast at from to reach strength calm))
			(elem-set blast 2 to)
			(< (- now born) life))
		blasts)))

(defun bomb-lamps ()
	;the lights of the bombs and blasts now, nearest the eye, which light a
	;rock before a buoy's: a bomb's its own, a blast's as bright as it is,
	;fading; and the glows of both, each (at colour size), a blast's the
	;bigger as its front goes out
	(defq now (pii-time) glows (list))
	(setq blast_lamps (cat
			(map (lambda ((at way &ignore))
					(defq near (place-near at)
						;its nozzle's glow, as big as a few pixels however far,
						;and a trail behind along its way, fading
						nozzle (nums-sub near (nums-scale (sky-unit way) (* +missile_size +nozzle_back)))
						far (sqrt (nums-dot (nums-sub near eye) (nums-sub near eye)))
						size (+ +bomb_glow_least (* far +bomb_glow_far)) bright (nums-scale +bomb_light +bomb_bright))
					(push glows (list nozzle bright size))
					(each! (lambda ()
							(defq back (n2d (inc (!))))
							(push glows (list (nums-sub nozzle (nums-scale way (* back +trail_step)))
								(nums-scale bright (pow +trail_fade back)) (* size (pow +trail_shrink back)))))
						'() 0 +trail_glows)
					(list near +bomb_light))
				bombs)
			(map (lambda ((at born & & & life light glow_most &ignore))
					(defq near (place-near at)
						left (max +double_0 (- +double_1 (/ (n2d (- now born)) (n2d life)))) colour (nums-scale light (* left left)))
					(push glows (list near (nums-scale colour +blast_glow_bright)
						(+ +blast_glow_least (* (- glow_most +blast_glow_least) (- +double_1 left)))))
					(list near colour))
				blasts))
		blast_cells (lamp-cells blast_lamps +blast_light_far) blast_glows glows))

(defun rock-buoy (x y z &optional own)
	; (rock-buoy x y z [own]) -> ((rock_lamp_at place) (rock_lamp colour))
	;the lamp of the buoy nearest a rock at x y z, near enough to light it,
	;where it is and as bright as it is, or none: of the lamps near
	;enough to the eye to light a rock it sees
	;a bomb's or a blast's before any buoy's; a buoy lit so, the lamp at
	;own its own, not one that lights it
	;by the squares of how far, one way first, the most lamps passed so
	(defq best :nil best_d (const (* +blast_light_far +blast_light_far)))
	(each (lambda ((lx ly lz at colour))
			(defq dx (- lx x))
			(when (< (* dx dx) best_d)
				(defq dy (- ly y) dz (- lz z) d (+ (* dx dx) (* dy dy) (* dz dz)))
				(if (< d best_d) (setq best_d d best (list at colour)))))
		(ifn (. blast_cells :find (lamp-key x y z +blast_light_far)) '()))
	(unless best
		(setq best_d (const (* +buoy_light_far +buoy_light_far)))
		(each (lambda ((lx ly lz at colour))
				(defq dx (- lx x))
				(when (< (* dx dx) best_d)
					(defq dy (- ly y) dz (- lz z) d (+ (* dx dx) (* dy dy) (* dz dz)))
					(and (< d best_d) (not (eql at own)) (setq best_d d best (list at colour)))))
			(ifn (. lamp_cells :find (lamp-key x y z +buoy_light_far)) '())))
	(if best
		(list (list 'rock_lamp_at (first best)) (list 'rock_lamp (nums-scale (second best) +buoy_power)))
		lamp_dark))

(defun buoy-tilt (axis)
	; (buoy-tilt axis) -> mat4x4
	;the least turn that takes up, y, to axis, of length 1: about the way
	;across both, so it goes smoothly as the axis does; turned over if it
	;is all but straight down
	(bind '(ax ay az) axis)
	(if (< ay +tilt_flip)
		(mat4x4-rotx +double_pi)
		(defq k (/ +double_1 (+ +double_1 ay)))
		(doubles (- +double_1 (* k ax ax)) ax (neg (* k ax az)) +double_0
			(neg ax) (- +double_1 (* k (+ (* ax ax) (* az az)))) (neg az) +double_0
			(neg (* k ax az)) az (- +double_1 (* k az az)) +double_0
			+double_0 +double_0 +double_0 +double_1)))

(defun buoys-face (dt)
	;each buoy's lamp kept in the half of space round it the ship is in, and
	;no more, so each points its own way: a buoy whose way up comes near the
	;edge of that half, +face_from, starts to turn to the ship, eased in,
	;at its fastest past +face_least, and eased out again as it comes round,
	;never starting nor stopping with a jerk, so each turns when it must and
	;not all as one; its turn, what its body in the world follows, the least
	;that takes up to its way up. A buoy knocked, buoy-tip, rocks over by its
	;wobble first, and only as that has nearly died turns back, if it is
	;turned out of the ship's half
	(defq fade (max +double_0 (- +double_1 (* dt +buoy_tip_fade))))
	(each (lambda ((at &ignore) axis turn wobble)
			(defq moved :nil spin (sqrt (nums-dot wobble wobble)))
			(when (> spin +buoy_tip_least)
				(defq tipped (sky-unit (quat-vec3-rot (quat-axis-angle (nums-scale wobble (/ +double_1 spin)) (* spin dt)) axis)))
				(each! (lambda (v) (elem-set axis (!) v)) (list tipped))
				(nums-scale wobble (if (> (* spin fade) +buoy_tip_least) fade +double_0) wobble)
				(setq moved :t))
			(defq to (sky-unit (nums-sub eye at))
				t (max +double_0 (min +double_1 (/ (- +face_from (nums-dot axis to)) (const (- +face_from +face_least))))))
			(when (and (< spin +buoy_tip_calm) (> t +double_0))
				(defq turned (sky-unit (nums-add axis (nums-scale to
					(min +double_1 (* dt +face_rate t t (- +double_3 (* +double_2 t))))))))
				(each! (lambda (v) (elem-set axis (!) v)) (list turned))
				(setq moved :t))
			(if moved (each! (lambda (v) (elem-set turn (!) v))
				(list (quat-between (const (doubles +double_0 +double_1 +double_0)) axis)))))
		lamps buoy_axes buoy_turns buoy_wobbles))

(defun missile-draws (view sides)
	; (missile-draws view sides) -> draws
	;each bomb in flight in what the frame sees, a missile pointed the way
	;it goes, its middle ahead of its nozzle's glow
	(defq out (list))
	(when missile_had
		(each (lambda ((at way &ignore))
				(defq r (way-from-eye at eye) near (nums-add r eye))
				(and (drawn? r +missile_size sides)
					(push out (list +mesh_missile
						(list (list 'model (mat4x4-mul (apply (const mat4x4-translate) (map (# %0) near))
								(mat4x4-mul (buoy-tilt (sky-unit way)) (mat4x4-scale +missile_size +missile_size +missile_size))))
							(list 'lens view) (list 'eye eye))
						(list (list 'sun sun_at) (list 'eye eye) (list 'sun_light sun_light) (list 'pillars_at pillars_at)
							(list 'pillars_light pillars_light) (list 'nebula_pixels nebula_pixels))
						(list nebula_map) missile_files))))
			bombs))
	out)

(defun buoy-draws (view sides)
	; (buoy-draws view sides) -> draws
	;the buoys near enough and in what the frame sees, each hung from where
	;its lamp is along its way up, turning slowly about it, its lamp as
	;bright as it is now; lit as a rock is, by a blast's light before the
	;nearest other buoy's lamp, and by the ship's ping; and by its own lamp,
	;off its middle, as it flashes
	(defq out (list) turn (/ (n2d (pii-time)) +buoy_turn_long))
	(when buoy_had
		(each (lambda ((at colour) axis)
				;its body's middle, along its way up from its lamp
				(defq body_at (nums-sub at (nums-scale axis (* +buoy_size +buoy_body))))
				(and (drawn? (nums-sub body_at eye) +buoy_size sides)
					(push out (list +mesh_buoy
						(cat (list (list 'model (mat4x4-mul (apply (const mat4x4-translate) (map (# %0) body_at))
								(mat4x4-mul (buoy-tilt axis)
									(mat4x4-mul (mat4x4-roty (+ turn (n2d (!)))) (mat4x4-scale +buoy_size +buoy_size +buoy_size)))))
							(list 'lens view) (list 'eye eye))
							(rock-buoy (first body_at) (second body_at) (third body_at) at))
						(list (list 'sun sun_at) (list 'eye eye) (list 'sun_light sun_light)
							(list 'ping_at ping_at) (list 'ping ping)
							(list 'own_at at) (list 'own_light (nums-scale colour +buoy_self))
							(list 'pillars_light pillars_light) (list 'pillars_at pillars_at)
							(list 'sky_pixels sky_pixels) (list 'lamp colour))
						(list sky_map) buoy_files))))
			lamps buoy_axes))
	out)

(defun bomb-glow-draws (view right up sides)
	; (bomb-glow-draws view right up sides) -> draws
	;the glow of each bomb and blast in what the frame sees, added to what
	;is behind
	(defq out (list))
	(each (lambda ((at colour size))
			(and (drawn? (nums-sub at eye) size sides)
				(push out (list +mesh_glow
					(list (list 'middle at) (list 'size size) (list 'right right) (list 'up up) (list 'lens view))
					(list (list 'lamp colour)) '() glow_files))))
		blast_glows)
	out)

(defun glow-draws (view right up sides)
	; (glow-draws view right up sides) -> draws
	;the glow round each buoy's lamp in what the frame sees, the bigger and
	;brighter as it flashes, added to what is behind
	(defq out (list))
	(each (lambda ((at colour))
			(defq size (* +buoy_size (+ +glow_least (* +glow_grow (reduce (const max) colour +double_0)))))
			(and (drawn? (nums-sub at eye) size sides)
				(push out (list +mesh_glow
					(list (list 'middle at) (list 'size size) (list 'right right) (list 'up up) (list 'lens view))
					(list (list 'lamp colour)) '() glow_files))))
		lamps)
	out)

;the frame log, for tuning, on with +frame_log, lib/debug/frame_log.inc:
;each second its rate and detail, the milliseconds a frame of each part of
;it and of the GPU, the rocks drawn, and how the view turned, to
;tests/scratch/space/frames.log. For the Test user, a session of a test's,
;the app quits once settled after its third second under 50, to look at
;the log of it. The log, and the slow seconds
(defq +frame_log :nil frame_log (if (or +frame_log +bench)
		(FrameLog "tests/scratch/space/frames.log" '("eye" "move" "meet" "hits" "buoys" "draws" "render")))
	frame_slow 0)

(defun frame-mark (part)
	; (frame-mark part)
	;a part of the frame ended, for the frame log
	(if frame_log (. frame_log :mark part)))

(defun frame-log (rate now)
	; (frame-log rate now) -> :t | :nil
	;a second's line of the frame log; :t to quit
	(defq frames (max (get :frames frame_log) 1)
		secs (. frame_log :line now rate (list (list "detail" detail))
			(list (list "gpu" (. frame_log :ms (get :took render))) (list "rocks" (/ (. frame_log :got :rocks) frames))
				(list "nods" (. frame_log :got :nods)) (list "sways" (. frame_log :got :sways))
				(list "upsides" (. frame_log :got :upsides)) (list "nuke_us" (. frame_log :got :nuke)) (list "pace_us" took_avg))))
	(if +bench
		(and (> secs +bench_secs) (. frame_log :quit "bench"))
		(and (eql (get '*env_node_user*) "Test") (> secs 20) (< rate 50) (>= (++ frame_slow) 3)
			(. frame_log :quit "slow"))))

(defun draw-frame ()
	;the eye turned and gone on, kept in the box of the field, the way it
	;looks, and the frame of it, the rocks and the sky behind them
	(if frame_log (. frame_log :frame))
	(defq dt (turn-eye))
	(if frame_log (. frame_log :turn forward up))
	;the auto pilot burns as it needs; the ship's thrust its steady push,
	;its drag slowing it, going where it faces, the field's mover's
	(ship-burn dt)
	(. mover :face ship forward)
	(. mover :set ship :accel (if (or boosting burning) (nums-scale forward +thrust_push)))
	(thrust-feed dt)
	;how far it draws, eased to the level's
	(setq draw_share (+ draw_share (* (- (elem-get +view_of detail) draw_share) (min +double_1 (/ dt +view_ease))))
		rock_far (* +rock_far draw_share))
	(frame-mark 0)
	;the rocks on, and a part of them moved by each other, a round of all
	;the parts as many frames, their world filed again each round
	;the field's world as it is now, its Collide for what looks
	(setq world (. (field-physics) :collide))
	(rocks-move dt)
	(frame-mark 1)
	(rocks-collide (min dt +meet_dt_most))
	(frame-mark 2)
	;now and then a cluster out of sight made lively again
	(when (>= (- (pii-time) refreshed) +refresh_every)
		(setq refreshed (pii-time))
		(clusters-refresh eye (+ +rock_far +out_of_sight))
		(clusters-tend)
		(clusters-merge)
		(clusters-reseed eye (+ +rock_far +out_of_sight))
		(clusters-summarise)
		(rocks-pool eye (+ +rock_far +out_of_sight))
		(buoys-restation eye (+ +rock_far +out_of_sight))
		(buoys-bring eye (+ +rock_far +out_of_sight)))
	;the bombs on and the blasts, heard with the hits
	(bombs-move dt)
	(cracks-due)
	(hear-hits)
	(frame-mark 3)
	;never into a rock: each it meets a hit of the mover, the ship the
	;lighter by far, stopped and shoved out. The auto pilot, bumped head
	;on, turns away, and gives up the rock it visits for another
	(defq owners (get :owners world) touching (. world :near eye +ship_reach))
	(ship-clunk touching)
	(each (lambda ((id depth way &ignore))
			(. mover :hit ship (elem-get owners id) way depth +ship_reach (collide-reach (. world :bound id)))
			(and (eql mode :auto) (> (nums-dot forward way) +bump_head_on)
				(setq bumped (pii-time) bump_way way visit :nil visit_since 0 thread :nil)))
		touching)
	(setq ship_speed (sqrt (nums-dot (defq v (. mover :velocity ship)) v)))
	(defq right (sky-cross forward up)
		;the frame's width at a distance of 1, of the shape of the canvas
		spread_x (/ (* +spread_y (n2d (first size))) (n2d (second size)))
		;how it looks, its rows the eye's ways, it looks along minus z
		look (cat right (const (doubles +double_0)) up (const (doubles +double_0))
			(nums-scale forward +double_-1) (const (doubles +double_0 +double_0 +double_0 +double_0 +double_1)))
		lens (mat4x4-frustum (neg spread_x) spread_x +spread_y (neg +spread_y) +near +far)
		view (mat4x4-mul lens (mat4x4-mul look (mat4x4-translate (neg (first eye)) (neg (second eye)) (neg (third eye))))))
	(defq sides (view-sides right up spread_x))
	;the ship's ping where it is now, and as bright as it is
	(setq ping_at (nums-add eye (nums-add (nums-scale up +ping_top) (nums-scale forward (neg +ping_back))))
		ping (if (< (% (pii-time) +ping_round) +ping_long) +ping_flash +dark))
	;the buoys on, one of them looked at, and each one's lamp now
	(buoys-move dt)
	(buoy-look buoy_next)
	(setq buoy_next (% (inc buoy_next) +buoys))
	(buoys-nuke sides)
	(buoy-lamps)
	(buoys-face dt)
	(bomb-lamps)
	;the visitor, now and then
	(visitor-step dt eye forward right up world spread_x +spread_y)
	(frame-mark 4)
	(defq rd (rock-draws view sides) bd (cat (buoy-draws view sides) (missile-draws view sides))
		seconds (/ (n2d (- (pii-time) began)) +second)
		vd (visitor-draws +mesh_visitor visitor_had visitor_files (list sky_map) view eye up
			(list (list 'eye eye))
			(list (list 'sun sun_at) (list 'eye eye) (list 'sun_light sun_light) (list 'time seconds)
				(list 'ping_at ping_at) (list 'ping ping) (list 'pillars_light pillars_light)
				(list 'pillars_at pillars_at)
				(list 'sky_pixels sky_pixels))
			seconds))
	(if frame_log (. frame_log :add :rocks (length rd)))
	(frame-mark 5)
	;as many sub-frames as the rung says, the frame their mean, if the GPU
	;draws it
	(sub-frames-frame render (cat rd bd vd (list
		(list +mesh_sky '()
			(list (list 'forward forward) (list 'right right) (list 'up up)
				(list 'spread (doubles spread_x +spread_y)) (list 'sun sun_at)
				(list 'sky_pixels sky_pixels))
			(list sky_map) sky_files))
		;the buoys' lamps' glows and the grains hits throw out, over what is
		;behind
		(glow-draws view right up sides) (bomb-glow-draws view right up sides) (spray-draws view right up sides)
		;the visitor's beam, added to all else, last
		(visitor-beam +mesh_beam view eye beam_files seconds))
		'() sub_frames frames +mesh_sky)
	(frame-mark 6)
	(++ frames))

(defun set-size (wanted)
	;the window the size of the frame wanted, now; the canvas of it is made
	;when the next frame is given, (new-canvas), and the one there is shown
	;the size till then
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
	;a canvas of the size that is wanted, if that is not the size there is,
	;drawn on from this frame. It is not put on show till a frame of it is
	;whole, (show-canvas): the one on show stays till then
	(unless (eql want size)
		(unless shown (setq shown *canvas*))
		(setq *canvas* (make-canvas want) size want)
		(. render :canvas *canvas*)))

(defun show-canvas ()
	;a frame of the new canvas is whole: it goes on show, and the old one,
	;whose pixels may be shared, is let go of
	(.-> shown :sub :free)
	(. *backdrop* :add_child *canvas*)
	(bind '(w h) size)
	(. *canvas* :change 0 0 w h)
	(. *window* :layout)
	(setq shown :nil))

(defun music-show ()
	;the play button a pause while the music is on, to stop it, its tip
	;what it does
	(defq play (second (. *music* :children)) on (. music :title))
	(. play :set_text (num-to-utf8 (if on +sym_media_pause +sym_media_play)))
	(def play :tip_text (if on "pause" "play")))

(defun config-default ()
	;the first time
	(scatter (Emap) :version +config_version :mode :auto :large :nil :music :t :detail 4 :gpu_rung (+ 1 +sub_frames_rungs)))

(defun config-load ()
	;the defaults with what was kept laid over them,
	;docs/ai_digest/app_configuration.md
	(setq *config* (config-default))
	(and (defq old (with-read-lock +config_file
				(tree-load (file-stream +config_file))))
		(<= +config_since (ifn (. old :find :version) 0) +config_version)
		(. old :each (lambda (key val)
			(unless (eql key :version) (. *config* :insert key val))))))

(defun config-save ()
	(scatter *config* :mode mode :large (eql want +large) :music music_on :detail detail :gpu_rung (. (. ladder :gpu) :rung))
	(with-write-lock +config_file
		(tree-save (file-stream +config_file +file_open_write) *config*)))

(defun next-frame ()
	;the next frame, if the last is whole. A new canvas goes on show once a
	;frame of it is whole, before the next is given. When it was given, and
	;how long this task took over it, are kept, and that eased into the time
	;it paces by, over +pace_ease frames
	(unless (. render :busy)
		(defq start (pii-time))
		(if shown (show-canvas))
		(new-canvas)
		(draw-frame)
		(setq given start frame_took (- (pii-time) start)
			took_avg (+ took_avg (/ (- frame_took took_avg) +pace_ease)))))

(defun detail-fit (rate)
	;the detail to what the CPU and the GPU keep up with, by the rate of the
	;second gone, (Details) of lib/gpu/detail.inc
	(when (. ladder :fit rate) (detail-set)))

(defun detail-set ()
	;the detail of the CPU's rung, and the sub-frames and the bump of the
	;GPU's
	(defq rung (. (. ladder :gpu) :rung))
	(setq detail (. (. ladder :cpu) :rung) bump_less (sub-frames-past rung) sub_frames (sub-frames-rung rung)))

(defun bench-place ()
	; (bench-place) -> (eye forward right up near far spread)
	;the view the benchmark's field is made in, field-place: the eye's at
	;first, toward the Pillars, level
	(defq ahead (sky-unit (doubles (first pillars_at) +double_0 (third pillars_at)))
		up (doubles +double_0 +double_1 +double_0))
	(list (doubles +double_0 +double_0 +double_0) ahead (sky-cross ahead up) up
		+bench_near +bench_far +bench_spread))

(defun pace ()
	; (pace) -> num
	;how many times what this task took over a frame till the next, +pace,
	;or +pace_gpu when the GPU draws the frames
	(if (eql (get :kind render) :gpu) +pace_gpu +pace))

(defun main ()
	(if +bench (setq rock_place (bench-place)))
	(setq select (task-mboxes +select_size)
		render (Render-tris *canvas* (first sky_files) (second sky_files)))
	(def render :clear +argb_black)
	(. render :mesh +mesh_sky (sky-verts) (first sky_files))
	(. render :mesh +mesh_glow (sky-verts) (first glow_files))
	(. render :mesh +mesh_beam (tube-verts 24 +tube_flare) (first beam_files))
	(each! (lambda () (. render :mesh (+ +mesh_spray (!)) (spray-verts) (first grain_files))) '() 0 +spray_kinds)
	(setq nebula_map (picture "nebula.cpm")
		nebula_pixels (apply (const doubles) (map (const n2d) (. nebula_map :pref_size)))
		sky_map (picture "sky.cpm")
		sky_pixels (apply (const doubles) (map (const n2d) (. sky_map :pref_size)))
		;the moon's map, the library's, lib/gpu/data, for the rocks' faces
		moon_map (. (shader-strip-picture (canvas-load "lib/gpu/data/moon.cpm" (+ +load_flag_noswap +load_flag_nodes))) :swap +swap_write)
		moon_pixels (apply (const doubles) (map (const n2d) (. moon_map :pref_size)))
		rocks (make-rocks) eye (doubles +double_0 +double_0 +double_0)
		;the crunches, the near ones and the far one, each at its loudnesses
		crunches (map (lambda (n) (crunch-load (cat "crunch_" (str n)))) '(1 2 3 4 5 6 7))
		crunch_far (if (every (const num?) crunches) (crunch-load "crunch_far")) thrust_pcm (thrust-load)
		klaxon (if crunch_far (audio-add-rpc "media/sounds/alarms/klaxon.wav"))
		boom (if crunch_far (audio-add-rpc "media/sounds/explosions/boom.wav"))
		launch (if crunch_far (audio-add-rpc "media/sounds/engines/launch.wav"))
		blast (if crunch_far (audio-add-rpc "media/sounds/explosions/blast.wav"))
		clunk (if crunch_far (audio-add-rpc "media/sounds/impacts/thud.wav")))
	;the rocks' kinds, made by a farm of children on this machine's nodes,
	;off this one, and each slotted in as it comes
	(setq jobs (Jobs (cat *app_root* "child.lisp") (elem-get select +select_task)
		(elem-get select +select_reply) '(4 2) :t))
	;each level of detail of each, the coarsest first, so all are seen soon
	(. jobs :add (cat (reduce! (lambda (asks &ignore)
				(defq level (!))
				(reduce! (lambda (asks &ignore)
						(push asks (cat (setf-> (str-alloc +rock_size) (+rock_num (!)) (+rock_level level))
							(str (+ 1000 (* (!) 7919))))))
					'() asks 0 +rock_kinds))
			'() (list) +rock_levels 0)
		;and the buoy, the kind after them
		(list (cat (setf-> (str-alloc +rock_size) (+rock_num +rock_kinds) (+rock_level 0)) "buoy")
		;and the missile, the kind after that
		(cat (setf-> (str-alloc +rock_size) (+rock_num (inc +rock_kinds)) (+rock_level 0)) "missile"))
		;and the visitor's parts, Flight's, by their forms
		(map (lambda (part) (cat (setf-> (str-alloc +rock_size) (+rock_num (+ +visitor_ask part)) (+rock_level 0))
				(first (elem-get craft_parts part))))
			visitor_parts)))
	(setq buoys (make-buoys) buoy_axes (map (lambda (&ignore) (doubles +double_0 +double_1 +double_0)) buoys)
		buoy_wobbles (map (lambda (&ignore) (doubles +double_0 +double_0 +double_0)) buoys)
		buoy_turns (map (lambda (&ignore) (doubles +double_1 +double_0 +double_0 +double_0)) buoys))
	(config-load)
	(setq detail (min 4 (. *config* :find :detail))
		ladder (Details 4 (+ 1 +sub_frames_rungs) detail (. *config* :find :gpu_rung)))
	(detail-set)
	(setq draw_share (elem-get +view_of detail)
		mode (if +bench :mouse (. *config* :find :mode))
		;the Pillars ahead, level, at first
		forward (sky-unit (doubles (first pillars_at) +double_0 (third pillars_at)))
		up (doubles +double_0 +double_1 +double_0) turned (pii-time))
	;the ship a body of the field's mover, the eye its place, damped by its
	;drag, going where it faces
	(setq ship (. (field-mover) :add eye (nums-scale forward (if +bench +double_0 ship_speed))))
	(. mover :set ship :mass +ship_mass :drag +drag :align +ship_align :rate +ship_shove)
	(. *mode* :set_selected (find mode '(:auto :mouse)))
	;the size it was closed at
	(if (. *config* :find :large) (set-size +large))
	;the user's Jukebox favourites behind it, if it had them on
	(setq music (Music select +select_music) music_on (and (not +bench) (. *config* :find :music)))
	(if music_on (. music :start))
	(music-show)
	(.-> *canvas* (:fill +argb_black) (:swap +swap_write))
	;the tool tips come to a mailbox of their own
	(def *window* :tip_mbox (elem-get select +select_tip))
	(. *window* :open)
	(setq due (+ (pii-time) +timer_rate))
	(mail-timeout (elem-get select +select_timer) +timer_rate 0)
	(while id
		;the render's mail is read with the app's, before the timer, and
		;dealt with: a child has started, wants a mesh, or has drawn its
		;part of a frame
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx)
				;a frame that was out is whole: the next at once if it took a
				;tick or more, and +pace times what this task takes over one
				(and (not (. render :busy)) (>= (- (pii-time) given) (max +timer_rate (* took_avg (pace))))
					(next-frame)))
			;the music's
			((. music :mail idx msg))
			((= idx +select_task)
				;a child of the farm has started, unless the farm has gone
				(if jobs (. jobs :launched msg)))
			((= idx +select_reply)
				;a kind of rock made at a level of detail, its mesh given to the
				;render and its rocks drawn from the next frame, and its shape,
				;baked by the child that made it, the same at each level, given
				;the things of it in the world by the first; when all have come
				;the farm goes
				(when (and jobs (defq out (. jobs :answered msg)))
					(defq kind (getf msg +rock_reply_num) level (getf msg +rock_reply_level)
						mesh_at (+ +rock_reply_data +bake_bytes) verts (push (floats) (slice msg mesh_at -1)))
					(bind '(shape reach) (bake-of (slice msg +rock_reply_data mesh_at)))
					(cond
						((>= kind +visitor_ask)
							(. render :mesh (+ +mesh_visitor (- kind +visitor_ask)) verts (first visitor_files)))
						((< kind +rock_kinds)
							(. render :mesh (+ (elem-get +mesh_rocks level) kind) verts (first rock_files))))
					(cond
						;a part of the visitor's, and its shape
						((>= kind +visitor_ask)
							(elem-set visitor_had (defq part (find (- kind +visitor_ask) visitor_parts)) :t)
							(elem-set visitor_shapes part shape))
						;the buoy's, each buoy then in the world of its shape
						((= kind +rock_kinds) (setq buoy_had :t)
							(. render :mesh +mesh_buoy verts (first rock_files))
							(buoys-shaped shape +buoy_size (* +buoy_size +buoy_body)))
						((> kind +rock_kinds) (setq missile_had :t)
							(. render :mesh +mesh_missile verts (first rock_files)))
						;a kind of rock's: its rocks of the shape in the world, and how
						;far it reaches from its middle, as its first level comes
						(:t (unless (some (const identity) (defq had (elem-get kinds_had kind)))
								(rocks-shaped kind shape reach))
							(elem-set had level :t)))
					(when (= out 0) (. jobs :close) (setq jobs :nil))))
			;a tip of a button the pointer has stopped over
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_main)
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close)
						(setq id :nil))
					((= id +event_max) (set-size +large))
					((= id +event_mode)
						(setq mode (elem-get '(:auto :mouse) (. *mode* :get_selected))))
					((= id +event_min) (set-size +small))
					;the music: the song before, on or off, the next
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
						;a click of the left button fires a bomb through where it
						;is, the right held is a boost. A first press says which
						;button by its number, 3 the right, and a move with them
						;down says them as bits, as the window takes them
						(defq buttons (getf msg +ev_msg_mouse_buttons))
						(and (= pressed 0) (/= buttons 0)
							(setq buttons (case buttons (2 2) (3 +right_button) (:t +left_button))))
						(and (bits? buttons +left_button) (not (bits? pressed +left_button)) (apply (const bomb-fire) stick))
						(setq pressed buttons boosting (bits? buttons +right_button))
						(. *window* :event msg))
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id))
							(= (getf msg +ev_msg_type) +ev_type_exit))
						(setq stick :nil pressed 0 boosting :nil)
						(. *window* :event msg))
					((. *window* :event msg))))
			(:t ;the timer, a frame a tick, if the last frame is not still out
				(next-frame)
				;what each side took, the CPU's building it, paced, and the
				;GPU's, from given to shown, (Details)
				(. ladder :frame (* took_avg (pace)) (get :took render))
				;the next tick is a tick on from when this one was due, or +pace
				;times as long as a frame takes here if that is more
				(setq due (max (+ due (max +timer_rate (* took_avg (pace)))) (pii-time)))
				(mail-timeout (elem-get select +select_timer) (max 1 (- due (pii-time))) 0)
				(. render :tick)
				(when (>= (- (defq now (pii-time)) since) 1000000)
					(defq rate (/ (* frames 1000000) (- now since)))
					(unless +bench (detail-fit rate))
					(. *status* :set_text (cat (str rate) " frames a second, "
							(. render :how)
							(if (> (+ (defq less_cpu (. (. ladder :cpu) :rung)) (defq less_gpu (. (. ladder :gpu) :rung))) 0)
								(cat ", detail less " (str less_cpu) "/" (str less_gpu)) "")
							(sub-frames-status render sub_frames)
							(if (defq song (. music :title)) (cat ", " song) "")))
					(and frame_log (frame-log rate now) (setq id :nil))
					(setq frames 0 since now)))))
	(unless +bench (config-save))
	(. music :stop)
	(if jobs (. jobs :close))
	(if thrust_stream (audio-stream-close-rpc thrust_stream))
	(if (num? klaxon) (audio-remove-rpc klaxon))
	(if (num? boom) (audio-remove-rpc boom))
	(if (num? launch) (audio-remove-rpc launch))
	(if (num? blast) (audio-remove-rpc blast))
	(if (num? clunk) (audio-remove-rpc clunk))
	(if crunch_far (each (const audio-remove-rpc) (push (cat crunches) crunch_far)))
	(. render :close)
	(. *window* :close))
