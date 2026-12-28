(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/math/matrix.inc")
(import "lib/math/view.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/app_view.inc")
(import "lib/events/escape.inc")
(import "lib/events/touch.inc")
(import "lib/gpu/detail.inc")
(import "lib/gpu/sub_frames.inc")
(import "lib/gpu/shapes.inc")
(import "lib/gpu/sun.inc")
(import "lib/gpu/day.inc")
(import "lib/gpu/lights.inc")
(import "lib/gpu/blasts.inc")
(import "lib/gpu/trails.inc")
(import "apps/media/jukebox/music.inc")
(import "lib/consts/scodes.inc")
(import "./jobs.inc")
(import "./battle.inc")
(import "./fight.inc")
(import "./bodies.inc")
(import "./cast.inc")
(import "lib/race/map.inc")
(import "lib/crypto/random.inc")

;Robots, a demo that is begun: a squad of robots that are to learn to use their
;bodies, docs/ai_digest/robots_design.md. What there is of it is
;its framework: a course made of a name and a grade, ./course.inc, its
;pieces made by the children of a farm, ./child.lisp, drawn under a day that
;goes round, and an eye that goes with one of the robots, along the course, or
;is moved by hand; and one of each of the crew, ./crew.inc, on it,
;./runner.inc, that know how to trot and what they have learnt, and race round
;it, ./race.inc, or are two sides on a battle ground, ./battle.inc.

(enums +event +event_size
	(enum name grade run who again told eye day prev music next drones mode)
	(erange member +squad_most))

;the timer is last, what is first in the list is what is read first
(enums +select 0
	(enum main tip task reply music music_song music_tick timer))

;who moves the eye: it goes with the robot, along the course by itself, or a
;hand does
(enums +eye 0
	(enum robot tour hand))

;a button as a press names it, by its number and not its bit
(enums +press 1
	(enum left middle right))

;the noises there are, and what each is
(enums +noise 0
	(enum laser zap low launch clang burst charge))

;the meshes by their numbers: a bolt, a missile and the glow of either, as
;(. shots :draws) has them, those of a blast, those of a drone, a +drone each, those of the crew
;a +droid each for each of them, and after them a piece of a course one of its own, never given again;
;still is the instance of the ground, that is where it is and has no lamps
(enums +mesh 1
	(enum sky ground still pole head_of tile bolt missile glow bar trail pack)
	(erange blast +blast_size)
	(erange drone +drone_size)
	(enum crew))

;the meshes of a ground, (course-light), after a piece's own and where each is: where its
;posts are, their heads, and the ground by it
(enums +laid_all 0
	(enum poles heads tiles))

;the sizes of the view
(defq +sizes ''((854 480) (1366 768) (1706 960)) +small ''(854 480))

;the first of the meshes of the pieces; how many times what this task took over
;a frame till the next, if the nodes draw it
(defq +mesh_arms (+ +mesh_crew (* +crew_size +droid_size)) +mesh_piece (+ +mesh_arms (* +weapon_size +mount_size)) +pace 4 +second (n2d 1000000)
	;the frame: how high it is at a distance of 1, a long lens, so what is
	;near and what is far are much of a size, a board seen from its corner,
	;with a little perspective; and how near it sees, of how far off what is
	;looked at is, and how far
	+spread_y +double_1/5 +near +double_1/10 +far (n2d 1600)
	;the light's map: its texels, how wide the ground it is of for how far off
	;the eye is, and the least, how deep it is for how wide, and how far out of
	;its face a place is looked up, in its texels
	+sun_texels 4096 +sun_wide (n2d 1.3) +sun_least (n2d 12) +sun_deep (n2d 1.5) +sun_push (n2d 1.5)
	;how much the light is lifted, over the day's own, that is never far up: a
	;board is seen better by a high one, and the light's map is laid on the
	;floor, where a low one draws it out, (sun-lens-floor)
	+sun_lift (doubles +double_0 (n2d 0.6) +double_0)
	;the ground, half how wide and how thick
	+ground_half (n2d 900) +ground_thick +double_1/2
	;the squares of it by the course, that its lamps light, are a hair over it
	+ground_under (n2d 0.02)
	;how much night it is as the lamps come on, and how much more as they are
	;all on; and a robot's own light, where in its head, and its colour
	+lamps_from (n2d 0.3) +lamps_over (n2d 0.4)
	;the lights of a robot: the one in its head, its colour and how far off it
	;is half as bright, on by night; and its beacon, that is on by day a little
	+head_tone (doubles (n2d 1.5) (n2d 2.3) (n2d 2.6)) +head_reach +double_5
	+beacon_tone (doubles +double_1 +double_1/2 (n2d 0.08)) +beacon_reach (n2d 1.8) +beacon_bright (n2d 1.4) +beacon_day +double_1/5
	;the shaders' names for those of a squad, two each
	+ray_names `',(ray-names)
	;the eye: how far off what it looks at it may be, how much of that a turn
	;of the wheel is, how far up it may look down from, radians, how much a
	;drag over all of the view turns it, how high what it looks at is, and how
	;fast the keys move it, of how far off it is, a second
	+eye_least +double_2 +eye_most (n2d 600) +eye_step (n2d 1.12) +eye_low (n2d 0.12) +eye_high (n2d 1.5)
	+eye_drag +double_3 +eye_up +double_1/2 +eye_speed (n2d 0.35)
	;how far the pointer may go, of the view, and it be a click; and how near a
	;robot that is to be, of how far off it is
	+click_least (n2d 0.012) +click_slack (n2d 0.006)
	;how hard one hits a drone by a click, newton seconds, along the way it looks
	+click_push (n2d 25)
	;how many showers of sparks one that is mended gives off
	+mend_sparks 4
	;the noises' files, and how loud each is by the eye, and half as loud how far
	;off; which of them each +weapon makes, and how much its pitch is not always
	;the same
	+noise_files ''("media/sounds/weapons/laser.wav" "media/sounds/weapons/zap.wav" "media/sounds/weapons/laser_low.wav"
		"media/sounds/engines/launch.wav" "media/sounds/explosions/small_2.wav" "media/sounds/explosions/mid_1.wav" "media/sounds/energy/small_energy_1.wav")
	+noise_loud (doubles (n2d 0.16) (n2d 0.13) (n2d 0.24) (n2d 0.2) (n2d 0.12) (n2d 0.4) (n2d 0.25)) +noise_half +double_6 +noise_vary (n2d 0.12)
	+weapon_noise (nums +noise_laser +noise_laser +noise_launch +noise_low +noise_low +noise_launch +noise_zap)
	;how big a drone is to a blast of lib/gpu/blasts.inc's, whose own is of a
	;thing five metres long; how big
	;the fire on one is and how long it lasts; and how big a missile's burst is
	+blast_scale (n2d 0.17) +burn_big (n2d 0.55) +burn_long +double_6 +missile_big (n2d 0.45)
	;how hurt one of the squad is, 0 to 1, as it smokes and as it burns, where on
	;it, how big the puffs are and how big the fire
	+hurt_smokes (n2d 0.4) +hurt_burns (n2d 0.7) +hurt_at (doubles +double_0 (n2d 0.15) +double_0) +hurt_puff (n2d 0.2) +hurt_burn (n2d 0.4)
	;how far in front of the eye the gauge is, of how far off what is looked at is,
	;just past where it sees from
	+bar_at (n2d 0.12)
	;how far off a bolt's light, a motor's, a fire's or a blast's is half as bright
	+light_far (n2d 0.9)
	;a core, a rod of light that turns: how wide and how long, how fast it turns,
	;radians a second, and how bright a light it is
	+core_wide (n2d 0.3) +core_long (n2d 0.55) +core_turns +double_2 +core_shines +double_4
	;a charge pack: how fast it turns, how far it goes up and down, metres, and how
	;fast that; and its light, how bright and its colour, and it on the map
	+pack_turns (n2d 1.4) +pack_rides (n2d 0.06) +pack_rate +double_2 +pack_shines +double_1 +pack_tone (doubles (n2d 0.15) +double_1 (n2d 0.3)) +pack_argb 0xff40ff60
	;how far down a fire looks for what to burn on
	+burn_under +double_1/4
	;how fast the tour goes along the course, metres a second, and how much of
	;the way to where it is the eye has come in a second, and to a robot
	+tour_speed +double_3 +tour_ease +double_2 +follow_ease +double_4
	;how hard a shove is, newton seconds a kilogram, and how much of that is up
	+shove (n2d 0.87) +shove_up +double_1/5
	;how often round the course a race is, and how often the board of it is looked
	;at, us
	+race_laps 3 +board_rate 250000 +board_wide 6
	;how much slower the day goes round than (day-state)'s
	+day_slow +double_2
	;how long a child may be over a piece, to start with, in us
	+patience 5000000
	;the rates the ladder of detail goes by, frames a second
	+rate_least 28 +rate_most 50
	;the most nodes the squad's bodies are worked out on, (Bodies), and the least of a
	;second that is asked for at once
	+keepers_most 8 +ahead_least (const (/ +double_1 (n2d 120)))
	+box_files `'(,(cat *app_root* "robot_vertex.shader") ,(cat *app_root* "robot_lit.shader"))
	+droid_files `'(,(cat *app_root* "droid_vertex.shader") ,(cat *app_root* "droid_lit.shader"))
	+droid_cast_files `'(,(cat *app_root* "droid_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	+cast_files `'(,(cat *app_root* "robot_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	+sky_files ''("lib/gpu/shaders/sky_vertex.shader" "lib/gpu/shaders/day_sky.shader")
	+config_version 104 +config_file (cat (get :home *env*) "robots.tre"))

(defq *config* :nil select :nil id :t render :nil ladder :nil sub_frames 1 frames 0 since (pii-time)
	;when the last frame was given, how long this task took over it, and when
	;the next tick is due
	given 0 frame_took 0 due 0
	;the size wanted, that of the canvas, and the canvas still on show till a
	;frame of a new one is whole
	want +small size +small shown :nil zoom 0
	music :nil music_on :t day :nil
	;what is asked for, a +mode; the course, or the battle ground: its name and
	;grade, its pieces, and the number of the mesh of the first of them; and the
	;next number there is; and what the tour goes along of it
	mode +mode_race tour (list) name "first light" grade 0 course (list) course_mesh 0 mesh_next +mesh_piece
	;what is drawn of it, all of it a mesh and its run, (. render :frame), and of the
	;ground by it, and its lamps, and those by each of its packs
	things (list) tiles (list) lamps (list) pack_lamps :nil
	;that being made: its number, so a piece of one that has been left is
	;known, its pieces, their corners as they come, and how many are to come
	jobs :nil keepers :nil owed +double_0 coming_num 0 coming (list) coming_verts (list) coming_left 0 arms_asked (list)
	;the play, on or held, for how long it has gone, and when it was moved on
	running :t clock +double_0 frame_last (pii-time)
	;the eye: who moves it, what it looks at, how it is turned round that and
	;up over it, from a corner of the squares at first, how far off it is, and
	;how far along the course the tour is and which way it goes; and how fast it
	;goes with a robot
	eye_by +eye_robot eye_look (doubles +double_0 +eye_up +double_0) eye_round (const (n2d -2.36)) eye_over (const (n2d 0.62)) eye_off +double_10 tour_at +double_0 tour_way +double_1 eye_pace (doubles +double_0 +double_0 +double_0)
	;the robots on the course, which of them the eye goes with, and which side
	;it was shoved from last
	;and which of the crew are in the user's squad
	fielded (list) squad :nil who +crew_worker shove_way +double_1
	;their race, or their battle, that is the squad as well, whichever is on, and
	;when its board was last looked at
	race :nil battle :nil board_at 0 race_was 0
	;what is said of it to any that watch, the Telemetry app say
	watched :nil cast :nil
	;the map in the corner, how many frames till it is drawn again, how small a
	;drone is on it, and the size of the picture it is over; and is a button that
	;went down on it still held
	minimap (Minimap) map_held :nil +map_every 6 map_due 0 +map_drone 0.6 map_size :nil
	;the drones about them, and how many there are to be
	drones :nil drones_many 4
	;the charge packs on what is played on
	packs :nil
	;their fight, what is blown up in it, and its noises
	fight :nil blasts (Blasts +blast_scale +mesh_blast) trails (Trails +mesh_trail) noises (list)
	;the buzz of their fans, and the voice of each
	+buzz_file "media/sounds/engines/drone_fans.wav" +buzz_shape ''(0.15 0.0 1.0 0.3) +buzz_least (n2d 0.002) buzz_sound :nil buzz_voices (list)
	;the keys held, and where the pointer was, as it drags
	held (list) dragged :nil
	;where the button went down, till the pointer has gone from there: a click,
	;and is it the right one
	clicked :nil clicked_right :nil
	sun_blank :nil)

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Robots" (+sym_close +sym_max +sym_min) +event_close)
	;the course by its name, any name, and how hard it is; the play, held and
	;let go; who moves the eye; the music, the song last, cut off where the
	;row ends
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-textfield *name* (:paper +argb_white :font :font_body :hint_text "any name..." :clear_text "" :min_width 110)) :connect +event_name)
		(. (ui-spinner *grade* (:value 0 :minimum 0 :maximum (dec +grades))) :connect +event_grade)
		(. (ui-spinner *drones* (:value 0 :minimum 0 :maximum +drones_most)) :connect +event_drones)
		(ui-tool-bar *run* (:paper :paper_toolbar2)
			(ui-buttons (+sym_run_hold +sym_next +sym_reset) +event_run))
		(. (ui-radio-bar *mode* (+sym_route +sym_pin)) :connect +event_mode)
		(. (ui-radio-bar *told* (+sym_play +sym_pause +sym_down)) :connect +event_told)
		(. (ui-radio-bar *eye* (+sym_find +sym_full_auto +sym_manual)) :connect +event_eye)
		(ui-grid *music* (:grid_height 1 :paper :paper_toolbar2 :font :font_symbol)
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_prev))
		(ui-label *status* (:text "..." :font :font_body)))
	;the time of day, which goes on, and is dragged to another
	(. (ui-slider *day* (:value 0 :maximum 1000 :portion 1 :min_height 12)) :connect +event_day)
	;the board of the race or of the battle, a button for each of them, (board-lay)
	(ui-grid *board* (:grid_width 1 :grid_height 0 :font :font_small :ink +argb_black))
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first +small) :min_height (second +small))
		(ui-element *canvas* (make-canvas +small))))

(def *grade* :tip_text "grade")
(def *drones* :tip_text "drones")
(ui-tool-tips *run* '("pause, Esc" "next robot" "start again"))
(ui-tool-tips *mode* '("race" "battle"))
(ui-tool-tips *told* '("walk" "stand" "limp"))
(ui-tool-tips *eye* '("follow" "tour" "by hand"))
(ui-tool-tips *music* '("prev" "play" "next"))

(defun members ()
	; (members) -> ((kind [weapons]) ...)
	;who may be in what is asked for, of the crew that are in the user's squad: one of
	;each, or those the two sides pick from
	(filter (# (find (first %0) fielded)) (if (= mode +mode_battle) +draft_first +squad_first)))

(defun board-lay (many)
	; (board-lay many)
	;a button for each of so many, to follow it, no more a row than what they say
	;goes in at the smallest size: a row for each of the two sides of a battle, or two. The window is laid out again round another number of them
	(when (/= many (length (. *board* :children)))
		(each (# (. %0 :sub)) (. *board* :children))
		(times many
			(def (defq button (Button)) :text "")
			(. *board* :add_child (. button :connect (+ +event_member (!)))))
		(defq wide (if battle (/ many 2) many))
		(if (> wide +board_wide) (setq wide (/ (inc wide) 2)))
		(def *board* :grid_width wide :grid_height (/ (+ many wide -1) wide))
		(set-zoom +sizes zoom)
		;as high as it was with another number of them, it was not laid out by that
		(.-> *board* :layout :dirty_all)))

(defun course-ask ()
	; (course-ask)
	;the course of the name and the grade asked of the farm, a piece a job,
	;the first of them the first to go, any of another left. That on show
	;stays till all of it have come, (course-lay). Before them, whatever arms are
	;not made yet
	(setq fielded (brains-fielded (brains-home)) coming_num (inc coming_num) coming (ground-plan mode name grade) coming_left (length coming)
		coming_verts (map (const (lambda (&ignore) :nil)) coming)
		arms_asked (arms-wanted (members)))
	(.-> jobs :clear (:add (reverse (map (lambda (&)
			(cat (setf-> (str-alloc +lay_size) (+farm_ask_work +work_course) (+lay_num coming_num) (+lay_mode mode) (+lay_grade grade) (+lay_index (!))) name)) coming)))
		(:add (map (lambda ((kind weapons))
			(cat (setf-> (str-alloc +arm_ask_size) (+farm_ask_work +work_arms) (+arm_ask_num coming_num) (+arm_ask_index (!)) (+arm_ask_kind kind)) (apply (const cat) (cat '("") (map (const char) (ifn weapons '())))))) arms_asked))))

(defun work-come (msg)
	; (work-come msg)
	;the farm's: arms for whoever has them, or a piece made, its corners kept till
	;all have come
	(cond
		((= (getf msg +farm_told_work) +work_arms)
			(when (= (getf msg +arm_told_num) coming_num)
				(bind '(kind weapons) (elem-get arms_asked (getf msg +arm_told_index)))
				(arms-had kind weapons (push (doubles) (slice msg +arm_told_ways -1)))))
		((= (getf msg +laid_num) coming_num)
			(unless (elem-get coming_verts (defq index (getf msg +laid_index)))
				(setq coming_left (dec coming_left))
				(elem-set coming_verts index (push (floats) (slice msg +laid_verts -1)))))))

(defun eye-place (far)
	; (eye-place far) -> doubles
	;what the eye looks at so far along the course, a little over its floor
	(nums-add (course-at tour far) (const (doubles +double_0 +eye_up +double_0))))

(defun course-light (from)
	; (course-light from)
	;what there is of the course to be drawn, and by which lamps each of it is lit: its
	;pieces, its lamps' posts, and the ground by it. None of it moves, so where each is
	;is a mesh of instances of its own, from a number on, made here and kept, and all of
	;it is two draws
	(defq all ((if battle arena-lamps course-lamps) course) posts (filter (# %0) (map (const second) all)) run (nums)
		at_from (+ from (length course)) laid (lambda (id rows)
			(. render :mesh id (nums-convert (apply (const cat) rows) (floats)) (first +box_files))))
	(setq lamps (map (const first) all) pack_lamps (Fmap 31))
	(each (lambda (piece)
			(laid (+ at_from (!)) (list (piece-row piece lamps)))
			(push run (+ from (!)) (+ at_from (!))))
		course)
	(setq from (+ at_from (length course)))
	(when (nempty? posts)
		(defq lit (map (lambda ((foot high &ignore)) (lamps-row lamps (nums-add foot (doubles +double_0 high +double_0)))) posts))
		(laid (+ from +laid_all_poles) (map (lambda ((foot high turn) by) (boxes-row foot high turn by)) posts lit))
		(laid (+ from +laid_all_heads) (map (lambda ((foot high turn) by) (boxes-row (nums-add foot (doubles +double_0 high +double_0)) +double_1 turn by)) posts lit))
		(push run +mesh_pole (+ from +laid_all_poles) +mesh_head_of (+ from +laid_all_heads)))
	(laid (+ from +laid_all_tiles) (map (lambda ((x z)) (boxes-row (doubles x +double_0 z) +double_1 +double_0 (lamps-row lamps (doubles x (neg +ground_down) z)))) (course-around course)))
	(setq things (list (list (first run) (second run) (slice run 2 -1))) tiles (list (list +mesh_tile (+ from +laid_all_tiles)))))

(defun pack-row (at)
	; (pack-row at) -> doubles
	;a pack's instance, turning and riding up and down, by the lamps that are by it
	(defq key (str at) lit (. pack_lamps :find key))
	(unless lit (. pack_lamps :insert key (setq lit (lamps-row lamps at))))
	(boxes-row (nums-add at (doubles +double_0 (* +pack_rides (sin (* clock +pack_rate))) +double_0)) +double_1 (* clock +pack_turns) lit))

(defun race-tell ()
	; (race-tell)
	;the squad told what the buttons say, but to stand while it is at the grid
	(defq told (. *told* :get_selected))
	(. squad :tell (if (and race (= told +told_walk) (= (get :stage race) +heat_ready)) +told_stand told)))

(defun race-fresh ()
	; (race-fresh)
	;if another race or match has begun: nothing in the air, and its packs all there
	(when (/= (defq number (get :number (ifn race battle))) race_was)
		(setq race_was number)
		(. fight :fresh)))

(defun race-again ()
	; (race-again)
	;another race, from the grid, or another match, now
	(when squad
		(. (ifn race battle) :again)
		(race-tell)
		(race-fresh)))

(defun side-of (runner)
	; (side-of runner) -> :nil | side
	;whose paint one of them is in, its own but in a battle
	(if battle (get :side runner)))

(defun board-say (button text tip runner on?)
	; (board-say button text tip runner on?)
	;what the button of one of them says, laid out again only as that changes, and is it
	;the one that is followed, highlighted
	(unless (eql on? (get :highlighted button))
		(def (. button :dirty) :highlighted on?))
	(unless (eql text (get :text button))
		(def button :paper (look-argb (get :kind runner) (side-of runner)) :tip_text tip)
		(. button :set_text text)
		(.-> button :layout :dirty_all)))

(defun battle-board ()
	; (battle-board)
	;each of the two sides at its own buttons, the one's rows and then the other's:
	;what it is at
	(each (lambda (runner button)
			(board-say button (cat (first (elem-get +crew_frames (get :kind runner))) " " (. battle :doing (!))) "follow" runner (= (!) who)))
		(get :runners squad) (. *board* :children)))

(defun board-show ()
	; (board-show)
	;each of the squad always at its own button: who is where in the race, how far
	;round, and what their last time round was, or the whole of it once they are
	;home; the best of each is its tip
	(defq order (. race :order))
	(each (lambda (runner button)
			(defq which (!) took (. race :time_of which)
				text (cat (str (inc (find which order))) " " (first (elem-get +crew_frames (get :kind runner))) " "
					(cond
						(took (time-text took))
						(:t (cat (str (min +race_laps (inc (get :laps runner)))) "/" (str +race_laps)
							(if (> (get :laps runner) 0) (cat " " (time-text (get :lap_last runner))) ""))))))
			(board-say button text (if (> (get :laps runner) 0) (cat "best " (time-text (get :lap_best runner))) "follow") runner (= which who)))
		(get :runners squad) (. *board* :children)))

(defun race-text ()
	; (race-text) -> str
	;how the race goes, in a few words
	(defq ahead (first (. race :order)))
	(cat "race " (str (get :number race)) ", " (case (get :stage race)
		(+heat_ready "ready, ")
		(+heat_over (cat "the " (first (elem-get +crew_frames (get :kind (elem-get (get :runners squad) ahead)))) " won, "))
		(:t (cat "lap " (str (min +race_laps (inc (get :laps (elem-get (get :runners squad) ahead))))) " of " (str +race_laps) ", ")))))

(defun ground-meshes (course)
	; (ground-meshes course) -> num
	;how many numbers of meshes one takes, (course-light): a piece's own and where it is,
	;where its posts are and their heads, and the ground by it; none if there is none yet
	(if (empty? course) 0 (+ (* 2 (length course)) +laid_all_size)))

(defun course-lay ()
	; (course-lay)
	;the course that was asked for on show once all of it is here, the last
	;one's meshes let go of, and the eye brought to its start. To be called
	;between frames
	(when (and (nempty? coming) (= coming_left 0) (empty? (arms-wanted (members))))
		(each! (lambda () (. render :unmesh (+ course_mesh (!)))) '() 0 (ground-meshes course))
		(setq course coming course_mesh mesh_next mesh_next (+ mesh_next (ground-meshes coming)) tour_at +double_0 tour_way +double_1)
		(cond
			((= mode +mode_battle)
				(defq arena (Arena name grade))
				;the tour is from the one base to the other
				(setq battle (Battle arena (teams-draft name grade (members))) squad battle race :nil drones (Swarm arena (rnd-name-seed name))
					tour (first (. arena :route (. battle :pad +side_ours) (const (doubles +double_0 +double_0 +double_1)) (. battle :pad +side_theirs)))))
			(:t (setq battle :nil squad (Squad course (members)) race (Race squad +race_laps) drones (Drones course (rnd-name-seed name)) tour course)))
		;most of what there is to do is its bodies, on other nodes if there are any
		(def squad :bodies (Bodies keepers))
		(setq owed +double_0 packs (Packs course) eye_look (eye-place +double_0) fight (. (Fight squad drones packs (if battle +bout_colours)) :many drones_many +double_0))
		(if battle (def battle :packs packs))
		(setq who (% who (length (get :runners squad))))
		(board-lay (length (get :runners squad)))
		(race-tell)
		(. blasts :clear)
		(. trails :clear)
		(each (# (. render :mesh (+ course_mesh (!)) %0 (first +box_files))) coming_verts)
		(course-light course_mesh)
		(bind '(plan &rest corner) (course-map course))
		(. minimap :plan plan corner)
		(setq coming (list) coming_verts (list))))

(defun map-show ()
	; (map-show)
	;the map on the picture, if it is not yet on one of that size, and each now
	;and then where the squad and the drones are, the one looked at ringed
	(unless (or shown (eql map_size size))
		(. minimap :place *backdrop* (setq map_size size))
		(setq map_due 0))
	(when (and map_size (< (setq map_due (dec map_due)) 0))
		(setq map_due +map_every)
		(. minimap :clear)
		(each (lambda (at) (. minimap :dot (first at) (third at) (if battle (elem-get +side_argbs +side_wild) +drone_argb) +map_rim +map_drone)) (. drones :spots))
		(each (lambda (at) (. minimap :dot (first at) (third at) +pack_argb +map_rim +map_drone)) (. packs :spots))
		(each (lambda (runner)
				(defq at (. runner :place) mine (= (!) who))
				(. minimap :dot (first at) (third at) (look-argb (get :kind runner) (side-of runner)) (if mine +map_rim_mine +map_rim) (if mine +map_mine 1.0)))
			(get :runners squad))
		;the cores the last, over who has one
		(if battle (each (lambda (at argb) (. minimap :dot (first at) (third at) argb +map_rim_mine +map_drone)) (. battle :spots) +side_argbs))
		(. minimap :show)))

(defun course-set (to_name to_grade)
	; (course-set to_name to_grade)
	;another course asked for, and shown in the toolbar
	(setq name to_name grade to_grade)
	(. *name* :set_text name)
	(def *grade* :value grade)
	(.-> *grade* :layout :dirty_all)
	(course-ask))

(defun turn-round (a)
	; (turn-round a) -> double
	;an angle brought into one turn, from 0
	(- a (* +double_2pi (floor (/ a +double_2pi)))))

(defun eye-ways ()
	; (eye-ways) -> (forward right up)
	;the ways of the eye, from how it is turned round what it looks at
	(defq c (cos eye_over) forward (doubles (neg (* c (sin eye_round))) (neg (sin eye_over)) (neg (* c (cos eye_round))))
		right (vec-norm (vec-cross-3d forward (const (doubles +double_0 +double_1 +double_0)))))
	(list forward right (vec-cross-3d right forward)))

(defun eye-set (by)
	; (eye-set by)
	;who moves the eye, and the button of it
	(setq eye_by by)
	(. *eye* :set_selected by))

(defun held-way (more less)
	; (held-way more less) -> double
	;which way the keys held ask for, 1, -1 or 0 for none or both
	(defq any (lambda (keys) (if (some (# (find %0 held)) keys) +double_1 +double_0)))
	(- (any more) (any less)))

(defun followed ()
	; (followed) -> runner
	;the robot the eye goes with
	(elem-get (get :runners squad) who))

(defun follow (which)
	; (follow which)
	;the eye with another of them
	(setq who (% which (length (get :runners squad))))
	(eye-set +eye_robot))

(defun robot-shove ()
	; (robot-shove)
	;the robot that is followed shoved over, from the one side and then the
	;other, as hard as it is heavy
	(when squad
		(defq runner (followed) hard (* +shove (crew-weight (get :kind runner))))
		(setq shove_way (neg shove_way))
		(. runner :shove (nums-add (nums-scale (first (quat-axes (. (get :world runner) :turn 0))) (* shove_way hard))
			(doubles +double_0 (* hard +shove_up) +double_0)))))

(defun robot-middle (runner)
	; (robot-middle runner) -> doubles
	;where the eye looks to have all of one in the middle of the view, its feet too,
	;(view-middle)
	(defq plan (elem-get (get :mind runner) +mind_plan) part (# (n2d (elem-get plan %0))))
	(nums-add (. runner :place) (doubles +double_0 (- (view-middle (part +plan_tall) (max (part +plan_wide) (part +plan_long)) eye_over eye_off) (part +plan_up)) +double_0)))

(defun eye-move (dt)
	; (eye-move dt)
	;the eye on by dt: by the keys held, over the ground the way it looks, or
	;with the robot, or along the course and back, while the play goes on
	(defq on (held-way (list +sc_w +sc_up) (list +sc_s +sc_down))
		side (held-way (list +sc_d +sc_right) (list +sc_a +sc_left)) long (course-long tour))
	(cond
		((or (/= on +double_0) (/= side +double_0))
			(if (/= eye_by +eye_hand) (eye-set +eye_hand))
			(defq far (* eye_off +eye_speed dt) s (sin eye_round) c (cos eye_round))
			(setq eye_look (nums-add eye_look (doubles (* far (- (* side c) (* on s))) +double_0 (* far (- +double_0 (* side s) (* on c)))))))
		((= eye_by +eye_robot)
			(defq runner (followed) vel (if running (. (get :world runner) :vel 0) (const (doubles +double_0 +double_0 +double_0))))
			(bind '(look pace) (view-follow eye_look eye_pace (robot-middle runner) vel dt +follow_ease))
			(setq eye_look look eye_pace pace))
		((and running (= eye_by +eye_tour))
			(setq tour_at (+ tour_at (* tour_way dt +tour_speed)))
			(cond
				((> tour_at long) (setq tour_way +double_-1))
				((< tour_at +double_0) (setq tour_way +double_1)))
			;brought back over its middle, if a hand had moved it off
			(setq eye_look (vec-lerp eye_look (eye-place tour_at) (min +double_1 (* dt +tour_ease))))))
	;never further from its start than the course is long
	(setq eye_look (doubles (max (neg long) (min long (first eye_look))) (second eye_look) (max (neg long) (min long (third eye_look))))))

(defun eye-look (x z)
	; (eye-look x z)
	;the eye over a place of the map, moved by a hand from then on, and no further
	;off the ground there is than its nearest square
	(when (nempty? course)
		(defq far (# (+ (abs (- (first %0) x)) (abs (- (third %0) z)))) near (reduce (# (if (< (far %1) (far %0)) %1 %0)) (map (const piece-middle) course)))
		(bind '(mx my mz) near)
		(defq into (# (max (- %1 +piece_half) (min (+ %1 +piece_half) %0))))
		(eye-set +eye_hand)
		(setq eye_look (doubles (into x mx) (+ my +eye_up) (into z mz)))))

(defun map-drag (msg)
	; (map-drag msg) -> :t | :nil
	;a button that went down on the map, and till it is let go: the eye goes where
	;on it the pointer is. :nil for one that did not
	(defq down (/= (getf msg +ev_msg_mouse_buttons) 0) at (. minimap :world (getf msg +ev_msg_mouse_rx) (getf msg +ev_msg_mouse_ry)))
	(when (or map_held (and down at (not dragged)))
		(setq map_held down)
		(and down at (eye-look (first at) (second at)))
		:t))

(defun eye-click (x y right_one)
	; (eye-click x y right_one)
	;what is at a place of the view clicked on. The right button is the eye's, that
	;goes with a robot; the left is a hand from above, a drone shot down and a
	;robot made whole
	(when squad
		(bind '(forward right up) (eye-ways))
		(defq eye (nums-sub eye_look (nums-scale forward eye_off)) way (view-ray right up forward (view-spread +spread_y (first size) (second size)) +spread_y x y))
		(cond
			(right_one (if (defq which (. squad :under eye way +click_slack)) (follow which)))
			((defq which (. drones :under eye way +click_slack)) (. fight :hit which (first (elem-get (get :fliers drones) which)) (nums-scale way +click_push)))
			((defq which (. squad :under eye way +click_slack)) (. fight :mend which)))))

(defun eye-drag (msg)
	; (eye-drag msg)
	;the eye turned by the pointer, a button down, as far as it has gone
	;since the last; one let go of where it went down is a click, (eye-click)
	(bind '(x y) (view-stick msg))
	;a press gives the number of its button, not its bit
	(defq button (getf msg +ev_msg_mouse_buttons) down (/= button 0))
	(cond
		((and down (not dragged)) (setq clicked (list x y) clicked_right (= button +press_right)))
		((not clicked))
		((> (max (abs (- x (first clicked))) (abs (- y (second clicked)))) +click_least) (setq clicked :nil))
		((not down)
			(setq clicked :nil)
			(eye-click x y clicked_right)))
	(when dragged
		(setq eye_round (turn-round (- eye_round (* +double_1/2 +eye_drag (- x (first dragged)))))
			eye_over (max +eye_low (min +eye_high (- eye_over (* +double_1/2 +eye_drag (- y (second dragged))))))))
	(setq dragged (if down (list x y))))

(defun eye-zoom (ratio)
	; (eye-zoom ratio)
	;nearer what it looks at, over 1, or further: two fingers', and the wheel's
	(setq eye_off (max +eye_least (min +eye_most (/ eye_off ratio)))))

(defun eye-wheel (turns)
	; (eye-wheel turns)
	(times (min 8 (abs turns)) (eye-zoom (if (> turns 0) +eye_step (recip +eye_step)))))

(defun squad-lights (rigs eye dark)
	; (squad-lights rigs eye dark) -> ((name val) ...)
	;what each of the squad lights with, all of it on all there is, dark 0 to 1; of
	;more than the shaders have names for, those nearest what the eye looks at
	(if (> (length rigs) +crew_size)
		(setq rigs (map! (const second) (list (sort (map (# (list (vec-dist eye_look (. %0 :place +bone_body)) %0)) rigs) (# (if (< (first %0) (first %1)) -1 1)))) 0 +crew_size)))
	(beacons-as (apply (const cat) (map (lambda (rig)
			(bind '((head_at head_way) (beacon_at beacon_way)) (droid-lights rig))
			(list (push (light-of eye head_at dark (nums-scale head_way +head_reach)) +head_tone)
				(push (light-of eye beacon_at (* +beacon_bright (+ +beacon_day (* dark (const (- +double_1 +beacon_day))))) (nums-scale beacon_way +beacon_reach)) +beacon_tone))) rigs))
		+ray_names))

(defun droid-draws (kinds rigs tails)
	; (droid-draws kinds rigs tails) -> ((mesh floats) ...)
	;every part of some robots by its mesh, those of one kind together, whatever side they
	;are on: what is not the same of them is in each instance, tails, (droid-instances)
	(defq all (Fmap 101) meshes (list))
	(each (lambda (kind rig tail)
			(each (lambda ((shape them))
					(defq mesh (if (< shape +droid_size) (+ +mesh_crew (* kind +droid_size) shape) (+ +mesh_arms (- shape +droid_size))))
					(cond
						((defq had (. all :find mesh)) (push had them))
						(:t (. all :insert mesh (list them)) (push meshes mesh))))
				(droid-instances (list rig) (list tail))))
		kinds rigs tails)
	(map (# (list %0 (apply (const cat) (. all :find %0)))) meshes))

(defun draw-frame ()
	; (draw-frame)
	;the course, the ground and the robot, lit by the day as it is, the
	;light's map of them a pass of the GPU's, and the sky behind them
	(bind '(forward right up) (eye-ways))
	(bind '(sun_at moon_way sun haze above daylight & night) (day-state (. day :tick clock)))
	(defq sun (vec-norm (nums-add sun +sun_lift)) eye (nums-sub eye_look (nums-scale forward eye_off)) spread_x (view-spread +spread_y (first size) (second size))
		view (view-matrix (view-lens spread_x +spread_y (* eye_off +near) +far) (view-look right up forward) eye)
		sun_size (max +sun_least (* eye_off +sun_wide)) sun_deep (* sun_size +sun_deep) sun_lens (sun-lens-floor eye_look sun sun_size sun_deep +sun_texels)
		;how much the lamps are lit, 0 by day to 1
		lit (max +double_0 (min +double_1 (/ (- night +lamps_from) +lamps_over)))
		;the map is a pass, and only the GPU draws those
		gpu (. render :gpu?)
		view_in (list (list 'lens view) (list 'sun_lens sun_lens) (list 'sun_push (/ (* +sun_push sun_size) (n2d +sun_texels))))
		lit_in (list (list 'sun sun) (list 'daylight daylight) (list 'haze haze) (list 'above above) (list 'eye eye)
			(list 'sun_on (if gpu +double_1 +double_0)) (list 'sun_texels (n2d +sun_texels)) (list 'sun_bias (/ sun_size (* (n2d +sun_texels) sun_deep)))
			(list 'eye_off eye_off) (list 'pixel (/ (* +double_2 +spread_y eye_off) (n2d (second size))))
			(list 'lamps_on lit))
		maps (list (if gpu "p sun" sun_blank)) cast_in (list (list 'sun_lens sun_lens))
		cores (if battle (. battle :spots) '()) spots (. packs :spots)
		;the ground, and the packs there are
		things (if (empty? spots) things (cat things (list (list +mesh_pack (nums-convert (apply (const cat) (map pack-row spots)) (floats))))))
		runners (filter (# (not (. %0 :gone?))) (get :runners squad)) rigs (map (# (. %0 :pose)) runners) lit_in (cat (lights-vals (lights-near (cat (. (get :shots fight) :lights eye_look) (. blasts :lights clock eye_look)
				(map (lambda (at tone) (light-of eye_look at +core_shines tone)) cores +shot_colours) (map (# (light-of eye_look %0 +pack_shines +pack_tone)) spots)) 8)) (list (list 'light_far +light_far))
			(squad-lights rigs eye lit) lit_in)
		;the parts of all the robots and the drones, a mesh and all there are of it
		parts (droid-draws (map (# (get :kind %0)) runners) rigs (map (# (cat (lamps-row lamps (. %0 :place)) (look-row (get :kind %0) (side-of %0)))) runners))
		parts (cat parts (map (lambda ((shape them)) (list (+ +mesh_drone shape) them)) (. drones :instances (cat (lamps-row lamps eye_look) (drone-row (get :side drones))))))
		drawn (lambda (them files) (map (lambda (id) (list id view_in lit_in maps files)) them)))
	;the charge of the guns of the one that is followed, the least of its bolts' from
	;the left and of its missiles' from the right, and how whole it is in the middle
	(defq gunners (get :gunners (followed)) left_of (lambda (them) (if (nempty? them) (reduce min (map (# (get :level (get :charge %0))) them))))
		missile? (# (gun-homes? (get :weapon %0))) wide_1 (/ (* +double_2 +spread_y) (n2d (second size))))
	(bind '(bolts going coming) (. (get :shots fight) :draws +mesh_bolt view eye))
	;the cores are as bolts that stand and turn
	(each (lambda (at tone)
			(defq up (const (doubles +double_0 +double_1 +double_0)) at (nums-add at (const (doubles +double_0 +core_long +double_0))))
			(push bolts (bolt-draw +mesh_bolt view eye at up +core_wide +core_long tone +bolt_files (* clock +core_turns) +double_0))
			(push going (bolt-glow +mesh_glow view eye at up +core_wide +core_long tone +glow_files)))
		cores +shot_colours)
	(sub-frames-frame render
		(cat (drawn parts +droid_files) (drawn things +box_files) (drawn tiles +box_files) bolts
			(charge-bars (list (left_of (filter (# (not (missile? %0))) gunners)) (left_of (filter missile? gunners)) (max +double_0 (- +double_1 (. (followed) :hurt)))) +mesh_bar +bar_files view eye right up forward wide_1 spread_x +spread_y (* eye_off +bar_at))
			(drawn (list (list +mesh_ground +mesh_still)) +box_files)
			(list (list +mesh_sky '()
				(list (list 'forward forward) (list 'right right) (list 'up up) (list 'spread (doubles spread_x +spread_y))
					(list 'sun sun_at) (list 'haze haze) (list 'above above) (list 'moon moon_way) (list 'night night)
					(list 'time clock) (list 'starry +double_1))
				'() +sky_files))
			;what is seen through, after all that is not
			(. blasts :draws clock view eye right up wide_1 sun daylight above) going (. trails :draws clock view eye right up wide_1) coming)
		(list (list "sun" +sun_texels +sun_texels :t
			(cat (map (# (list %0 cast_in '() '() +droid_cast_files)) parts) (map (# (list %0 cast_in '() '() +cast_files)) things))))
		sub_frames frames +mesh_sky)
	(++ frames))

(defun config-default ()
	;the first time
	(scatter (Emap) :version +config_version :mode +mode_race :name name :grade 0 :eye +eye_robot :who +crew_worker :drones 4 :off 250 :zoom 1 :music :t :day 60 :gpu_rung +sub_frames_rungs))

(defun config-load ()
	;the defaults with what was kept laid over them,
	;docs/ai_digest/app_configuration.md
	(setq *config* (config-kept +config_file +config_version (config-default))))

(defun config-save ()
	(scatter *config* :mode mode :name name :grade grade :eye eye_by :who who :drones drones_many :off (n2i (* eye_off +double_10)) :zoom zoom :spot (hold-spot) :music music_on
		:day (n2i (. day :at)) :gpu_rung (. (. ladder :gpu) :rung))
	(config-keep +config_file *config*))

(defun making ()
	; (making) -> (what left)
	;what the first frame waits for, (hold-on?): the arms, and all of the first course
	(defq arms (length (arms-wanted (members))))
	(list (if (> arms 0) "their arms" (cat (if (= mode +mode_battle) "the battle ground, " "the course, ") name)) (cond ((/= arms 0) arms) ((empty? course) (max 1 coming_left)) (0))))

(defun drones-buzz ()
	; (drones-buzz)
	;each heard from where the eye is, in a voice of its own, said each frame:
	;one too far off to hear takes none, and one that is gone is let go
	(bind '(forward right &ignore) (eye-ways))
	(setq buzz_voices (map (lambda ((loud side pitch))
			(sfx-hold (if (< (!) (length buzz_voices)) (elem-get buzz_voices (!))) buzz_sound :volume (if (> loud +buzz_least) loud +double_0) :pan side :pitch pitch :adsr +buzz_shape))
		(. drones :heard (nums-sub eye_look (nums-scale forward eye_off)) right))))

(defun noise-heard (noise at)
	; (noise-heard noise at)
	;a noise made at a place, heard from where the eye is
	(bind '(forward right &ignore) (eye-ways))
	(bind '(near side) (sfx-heard (nums-sub at (nums-sub eye_look (nums-scale forward eye_off))) right +noise_half))
	(sfx-play (elem-get noises noise) :volume (* near (elem-get +noise_loud noise)) :pan side :pitch (+ +double_1 (* +noise_vary (- (rnd-unit) +double_1/2)))))

(defun fight-show (dt)
	; (fight-show dt)
	;what has come of the fight, seen and heard: metal sparks where it is hit, a
	;drone that is brought down burns where it lies, and one of the squad smokes
	;as it is hurt and then burns; either blows up in shards of its own paint
	(defq seen (get :fliers drones) runners (get :runners squad)
		paint (# (if (find %0 runners) (look-coat (get :kind %0) (side-of %0)) (doubles-of (elem-get +side_coats (get :side drones))))))
	(each (lambda ((deed at way side of))
			(case deed
				(+deed_fires (noise-heard (elem-get +weapon_noise of) at))
				(+deed_strikes
					(. blasts :spark at clock (nums-scale way +double_-1))
					(when (gun-homes? of)
						(. blasts :blow +shard_tone at clock +missile_big)
						(noise-heard +noise_burst at)))
				(+deed_downed
					(. blasts :spark at clock (nums-scale way +double_-1))
					(noise-heard +noise_clang at))
				(+deed_charges (noise-heard +noise_charge at)
					(times +mend_sparks (. blasts :spark (nums-add at +hurt_at) clock way)))
				(+deed_mends (times +mend_sparks (. blasts :spark (nums-add at +hurt_at) clock way)))
				(+deed_lies (. blasts :burn at +burn_big +burn_long clock of))
				(+deed_blows
					(. blasts :blow (paint of) at clock (if (find of runners) (elem-get +crew_blast (get :kind of)) +double_1))
					(noise-heard +noise_burst at))))
		(. fight :deeds))
	(each (lambda (runner)
			(defq hurt (. runner :hurt) at (nums-add (. runner :place) +hurt_at))
			;none of it once it has blown up, the fire left on the ground
			(if (. runner :gone?) (setq hurt +double_0))
			(if (> hurt +hurt_smokes) (. blasts :fume at +hurt_puff clock dt hurt))
			(and (> hurt +hurt_burns) (not (. blasts :burning? runner)) (. blasts :burn at +hurt_burn +burn_long clock runner))) runners)
	(. (get :shots fight) :trails trails clock dt)
	(. blasts :step clock dt
		(# (cond
			((find %0 runners) (unless (. %0 :gone?) (list (nums-add (. %0 :place) +hurt_at) (> (. %0 :hurt) +hurt_burns))))
			((find %0 seen) (list (elem-get %0 +flier_at) (elem-get %0 +flier_burning)))))
		(# (if (. (get :world drones) :cast %0 (const (doubles +double_0 +double_-1 +double_0)) +burn_under) (list %0 :ground)))))

(defun game-settle ()
	; (game-settle)
	;what the squad was asked is done, (. squad :ask), and all else that goes on on the
	;ground is on by as much, so there is nothing at work on any of it
	(when (and squad (defq dt (. squad :take)))
		(setq clock (+ clock dt) owed (- owed dt))
		(and race (. race :step dt) (race-tell))
		(. drones :step dt (get :far (followed)) (map (# (. %0 :place)) (get :runners squad)))
		(race-fresh)
		;in a race the drones favour the one that is followed, in a battle no one
		(. fight :step dt (if race who))
		(fight-show dt)))

(defun game-on (dt)
	; (game-on dt)
	;all of it on by dt, what was asked as the last frame was made and then the rest, a
	;slow frame in short steps, for they think as often as they learnt to and their feet
	;are not put through the ground; and as much again is asked for, that the other nodes
	;are at while this frame is drawn
	(setq owed (min +double_1/10 (+ owed dt)))
	(game-settle)
	(when (> owed +ahead_least)
		(defq cuts (n2i (+ (/ owed +robot_dt) (const (n2d 0.99)))) cut (/ owed (n2d cuts)))
		(times cuts (. squad :ask cut) (game-settle)))
	(if (get :bodies squad) (. squad :ask (max +ahead_least (min +robot_dt (+ dt owed))))))

(defun next-frame ()
	; (next-frame)
	;the next frame, if the last is whole
	(unless (. render :busy)
		(if shown (show-canvas))
		(course-lay)
		(defq start (pii-time))
		(unless (hold-on? (const making))
			(defq dt (min +double_1/10 (/ (n2d (- start frame_last)) +second)))
			(new-canvas)
			(when running
				(game-on dt)
				(if race (. cast :step dt name course race who (day-clock (. day :at)) (. drones :spots))))
			;asked by one that joins, going or not
			(watch-poll watched)
			(eye-move dt)
			(and running drones (drones-buzz))
			(when (and squad (> (- start board_at) +board_rate))
				(setq board_at start)
				(if battle (battle-board) (board-show)))
			(draw-frame)
			(if squad (map-show)))
		(setq frame_last start given start frame_took (- (pii-time) start))))

(defun detail-set ()
	;the sub-frames of the GPU's rung
	(setq sub_frames (sub-frames-rung (. (. ladder :gpu) :rung))))

(defun run-show ()
	;the play's button a filled circle while it goes, to hold it, a circle
	;while it is held
	(defq button (first (. *run* :children)))
	(. button :set_text (num-to-utf8 (if running +sym_run_hold +sym_run_go)))
	(def button :tip_text (if running "pause, Esc" "play, Esc"))
	(.-> *window* :layout :dirty_all))

(defun status-text (rate)
	; (status-text rate) -> str
	;what is on show, what the farm has yet to make, and how it is drawn
	(cat (if battle (. battle :text) (cat (str (length course)) " pieces, ")) (if race (race-text) "")
		(if squad (cat "the " (first (elem-get +crew_frames (get :kind (followed)))) ", " (str (n2i (* (- +double_1 (. (followed) :hurt)) (const (n2d 100))))) "% whole, " (str (get :falls (followed))) " falls, " (str (get :helped (followed))) " helped, ") "")
		(if (> (defq out (. jobs :out)) 0) (cat (str out) " being made, ") "")
		(str rate) " frames a second, " (. render :how) (sub-frames-status render sub_frames)
		(if (defq song (. music :title)) (cat ", " song) "")))

(defun main ()
	;one of it on this system, ./app.lisp: what is sent to it is not read
	(defq service (mail-declare (mail-mbox) "@Robots" "Robots 1.0"))
	(config-load)
	(hold-open "Robots" "By Chris and Claude" +sizes (. *config* :find :zoom) (. *config* :find :spot))
	(setq select (task-mboxes +select_size) render (Render-tris *canvas* (first +box_files) (second +box_files))
		sun_blank (sun-picture 1))
	(def render :clear +argb_black)
	(.-> render (:mesh +mesh_sky (sky-verts) (first +sky_files))
		(:mesh +mesh_ground (boxes-mesh (list (box-between (neg +ground_half) +ground_half (neg (+ +ground_down +ground_thick)) (neg (+ +ground_down +ground_under))
			(neg +ground_half) +ground_half +skin_ground))))
		(:mesh +mesh_still (nums-convert (boxes-row (const (doubles +double_0 +double_0 +double_0)) +double_1 +double_0 (lamps-row '() (const (doubles +double_0 +double_0 +double_0)))) (floats)) (first +box_files)))
	;each of the crew, its arms and the drones, a tenth of a second's work in all, so
	;nothing is said of it: what takes long is the farm's, (making)
	(times +crew_size
		(defq kind (!))
		(each (# (. render :mesh (+ +mesh_crew (* kind +droid_size) (!)) %0 (first +droid_files))) (look-meshes kind)))
	(each (# (. render :mesh (+ +mesh_arms (!)) %0 (first +droid_files))) (arm-meshes))
	(each (# (. render :mesh (+ +mesh_drone (!)) %0 (first +droid_files))) (drone-meshes))
	(.-> render (:mesh +mesh_bolt (bolt-verts 6) (first +bolt_files)) (:mesh +mesh_missile (missile-verts) (first +bolt_files)) (:mesh +mesh_glow (glow-verts) (first +glow_files)) (:mesh +mesh_bar (bolt-verts) (first +bar_files)))
	(. blasts :meshes render)
	(. trails :meshes render)
	(each (# (. render :mesh %0 (boxes-mesh %1) (first +box_files))) (list +mesh_pole +mesh_head_of +mesh_pack) (push (post-boxes) (pack-boxes)))
	;a square of the ground, the top of a box and no more, its third face
	(defq side (const (* 6 +corner_size)))
	(. render :mesh +mesh_tile (nums-convert (slice (boxes-verts (list (box-between (neg +piece_half) +piece_half (neg (+ +ground_down +ground_thick)) (neg +ground_down)
			(neg +piece_half) +piece_half +skin_ground))) (* 2 side) (* 3 side)) (floats)) (first +box_files))
	;the farm, a herd on this machine's nodes, off this one: it dissolves
	;when it has nothing to do and comes back with its work, (Jobs)
	(setq jobs (Jobs (cat *app_root* "child.lisp") (elem-get select +select_task) (elem-get select +select_reply) '(4 0 2) :t)
		keepers (Keepers (cat *app_root* "body.lisp") (min +keepers_most (dec (length (lisp-nodes :t)))))
		ladder (Details 0 +sub_frames_rungs 0 (. *config* :find :gpu_rung) +rate_least +rate_most)
		day (Day *day* (n2d (. *config* :find :day)) +day_slow)
		eye_off (/ (n2d (. *config* :find :off)) +double_10) mode (. *config* :find :mode)
		who (. *config* :find :who) drones_many (. *config* :find :drones)
		music (Music select +select_music) music_on (. *config* :find :music))
	(setq watched (watch-mine "Robots race") cast (Cast watched (hex-encode (random-bytes 4))))
	(detail-set)
	(eye-set (. *config* :find :eye))
	(. *told* :set_selected +told_walk)
	(. *mode* :set_selected mode)
	(def *drones* :value drones_many)
	(.-> *drones* :layout :dirty_all)
	(course-set (. *config* :find :name) (. *config* :find :grade))
	(setq buzz_sound (sfx-load +buzz_file) noises (map (const sfx-load) +noise_files))
	(if music_on (. music :start))
	(music-show)
	(run-show)
	(def *window* :tip_mbox (elem-get select +select_tip))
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
			((= idx +select_task) (. jobs :launched msg))
			((= idx +select_reply) (if (. jobs :answered msg) (work-come msg)))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_main)
				;a finger's as the mouse's, two of them the zoom
				(setq msg (touch-event msg (const eye-zoom)))
				;it may change what the other nodes are at
				(game-settle)
				(defq type (getf msg +ev_msg_type) over (getf msg +ev_msg_target_id) on_view (= over (. *canvas* :get_id)))
				;on the map it is on the picture under that
				(when (and (= type +ev_type_mouse) (defq at (. minimap :on_picture over (getf msg +ev_msg_mouse_rx) (getf msg +ev_msg_mouse_ry))))
					(setq on_view :t)
					(setf-> msg (+ev_msg_mouse_rx (first at)) (+ev_msg_mouse_ry (second at))))
				(cond
					((= (setq id (view-event msg +event_run)) +event_close)
						(setq id :nil))
					((= id +event_max) (set-zoom +sizes (inc zoom)))
					((= id +event_min) (set-zoom +sizes (dec zoom)))
					;the GUI resized, the size it is set to fitted again, (view-room)
					((= id +event_layout) (set-zoom +sizes zoom))
					((= id +event_name)
						(defq typed (get :clear_text *name*))
						(if (nempty? (rnd-name-key typed)) (course-set typed grade)))
					((= id +event_grade)
						(if (/= (defq to (get :value *grade*)) grade) (course-set name to)))
					((= id +event_drones)
						(setq drones_many (get :value *drones*))
						(if fight (. fight :many drones_many (get :far (followed)))))
					((= id +event_mode)
						(when (/= (defq to (. *mode* :get_selected)) mode)
							(setq mode to)
							(course-ask)))
					((= id +event_run) (setq running (not running)) (run-show))
					((= id +event_who) (follow (inc who)))
					((= id +event_again) (race-again))
					((<= +event_member id (+ +event_member +squad_most -1)) (if squad (follow (- id +event_member))))
					((= id +event_told) (if squad (race-tell)))
					((= id +event_eye) (setq eye_by (. *eye* :get_selected)))
					((= id +event_day) (. day :drag))
					((= id +event_prev) (. music :move -1))
					((= id +event_next) (. music :move 1))
					((= id +event_music) (music-flip))
					;what is typed in the name is the name's alone
					((. *window* :typing msg) (. *window* :event msg))
					((= type +ev_type_key_down)
						(defq key (getf msg +ev_msg_key_scode))
						;a key that is held comes again and again, and does its work the once
						(unless (find key held)
							(push held key)
							(cond ((= key +sc_space) (robot-shove)) ((<= +sc_1 key +sc_9) (follow (- key +sc_1))) ((= key +sc_0) (follow 9))))
						(. *window* :event msg))
					((= type +ev_type_key_up)
						(if (defq at (find (getf msg +ev_msg_key_scode) held)) (setq held (erase held at (inc at))))
						(. *window* :event msg))
					((and on_view (= type +ev_type_wheel)) (eye-wheel (getf msg +ev_msg_wheel_y)))
					((and on_view (= type +ev_type_mouse))
						(unless (map-drag msg) (eye-drag msg))
						(. *window* :event msg))
					((. *window* :event msg))))
			(:t ;the timer, a frame a tick, if the last frame is not still out
				(defq start (pii-time))
				(next-frame)
				(frame-tick (- (pii-time) start) +pace ladder (elem-get select +select_timer))
				(if (hold-up?) (setq frames 0 since (pii-time)))
				(when (>= (- (defq now (pii-time)) since) 1000000)
					(defq rate (/ (* frames 1000000) (- now since)))
					(if (. ladder :fit rate) (detail-set))
					(. *status* :set_text (status-text rate))
					(setq frames 0 since now)
					;a child that has died or is too slow is started again
					(. jobs :refresh +patience)))))
	(config-save)
	(. music :stop)
	(each (const sfx-stop) buzz_voices)
	(sfx-free buzz_sound)
	(each (const sfx-free) noises)
	(watch-close watched)
	(. jobs :close)
	(. keepers :close)
	(. render :close)
	(setq service :nil)
	(. *window* :close))
