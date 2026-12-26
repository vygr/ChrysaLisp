(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/app_view.inc")
(import "lib/events/escape.inc")
(import "lib/gpu/detail.inc")
(import "lib/gpu/sub_frames.inc")
(import "lib/gpu/bolts.inc")
(import "lib/gpu/charge.inc")
(import "lib/gpu/particles.inc")
(import "lib/math/random.inc")
(import "apps/media/jukebox/music.inc")
(import "lib/consts/numbers.inc")
(import "lib/consts/scodes.inc")
(import "./look.inc")
(import "./foe.inc")
(import "./bot.inc")
(import "./nerve.inc")
(import "./asked.inc")
(import "./happen.inc")
(import "./puff.inc")

;Worlds, a ball rolled through a maze to the hole in it by tilting the box
;it is in, that is two mazes in the one place. A stack is ten levels, made
;of its name and of the player's experience, its grade, ./make.inc,
;each hole over the start of the next. ./board.inc is what a level is,
;./roll.inc how the ball goes in one, ./look.inc how one is drawn.
;
;What is going on is act: the level looked over, played, a jump taking the
;ball, the ball gone and the try to begin again, the drop to the next
;level, or the stack cleared. The levels are made by the children of a
;farm, ./asked.inc, all of a stack at once, the one to be played first, so
;the rest are there by the time they are come to. As one
;is played a child of its own is asked whether there is still a way through,
;so it never waits on a level being made: once there is none the try is
;over. The same answer is the way the bot, ./bot.inc, takes when it plays.

(enums +event +event_size
	(enum name experience level run mode light prev music next train))

;the timer is last, what is first in the list is what is read first
(enums +select 0
	(enum main tip task reply way_task way_reply music music_song music_tick timer))

;what is going on
(enums +act 0
	(enum look play jump tunnel bridge spring flipper again drop cleared))

;who plays
(enums +mode 0
	(enum auto manual))

;the buttons of the mouse, as a message has them
(bits +button 0
	(bit left middle right))

;the sizes of the view, square, as a level is
(defq +sizes ''((640 640) (832 832) (1024 1024)) +small ''(640 640))

(defq ;how many times what this task took over a frame till the next, if the
	;nodes draw it
	+pace 4
	;how near the ball a finger is on it, at the least, of the view
	+touch_near (n2d 0.06)
	;how high the frame is at a distance of 1, half, how near and far it sees
	+spread (n2d 0.4) +near +double_1/10 +far (n2d 80)
	;how many cells across the view shows by the ball, the least, the least
	;as the play is held, for a close look, and by how much a turn of the
	;wheel is, how much of the frame round a level is
	;seen with all of it, and the share of the way there the eye goes a
	;second
	+seen_near (n2d 5.5) +seen_least (n2d 4) +seen_close (n2d 2) +seen_step (n2d 1.12) +seen_edge +double_1 +eye_ease (n2d 5)
	;how far the box leans for a full tilt, and how fast the tilt follows
	;the keys, and what is seen of the bot's
	+lean_far (n2d 0.17) +lean_ease (n2d 7)
	;TO TWEAK: how long all of a level is seen before it is played, seconds
	;of each of its two worlds, for a player of each experience, 0 first
	*look_each* (map (const n2d) '(3.0 2.5 2.0 1.5 1.0))
	;how long it fades from the one world to the other, and the view takes to
	;go back to the ball, and what has been seen of the first world by one
	;who dropped into it
	+look_fade (n2d 0.6) +look_home (n2d 1.5) +look_dropped (n2d 0.8)
	;how far the water of a tank is to have gone, cells, to be heard to turn
	+slosh_least (n2d 0.2)
	;how far off a crusher is heard to shut, and a laser to be lit, cells
	+slam_far (n2d 4.5)
	;a ball crushed: how long it is cracking, when its pieces begin to go, and
	;how long that takes
	+crack_long (n2d 0.35) +crack_from (n2d 0.7) +crack_gone (n2d 0.8)
	;and how long one is melting
	+melt_long (n2d 1.3)
	;how long each other act is, seconds, how far down the next level is,
	;and what of a jump the world changes in
	+jump_long +double_1 +again_long (n2d 2.2) +drop_long (n2d 2.5) +drop_far +double_4 +ground_far (n2d 40) +cleared_long (n2d 7)
	;how long the ball is going down into a tunnel or coming up, how deep,
	;how fast it goes along it, cells a second, and the least and the most
	;time that takes
	+tunnel_down (n2d 0.35) +tunnel_deep (n2d 0.6) +tunnel_fast +double_5 +tunnel_least (n2d 0.4) +tunnel_most (n2d 1.8)
	;how fast it goes over a bridge, and how long it is getting to its middle
	+bridge_fast (n2d 2.6) +bridge_on (n2d 0.18)
	;how fast a spring has it go over the walls, and how high, and how much
	;of that for each cell it goes
	;and how fast a flipper has it go
	+flip_fast (n2d 8) +spring_fast (n2d 3.6) +spring_high +double_1/2 +spring_far (n2d 0.4)
	+jump_turn (n2d 0.4) +jump_gone (n2d 0.45) +jump_back (n2d 0.55)
	;a fall: how long the ball takes to settle to the middle of the hole, when
	;it begins to go down, and how it gathers speed, and how high it bounces
	;off the next floor; when the eye goes after it, back from the ball to
	;see all of the next level, how long that takes, and the level fades
	+fall_settle (n2d 0.26) +fall_from (n2d 0.08) +fall_pull (n2d 14) +fall_bounce (n2d 0.3)
	+fall_lands (+ +fall_from (sqrt (/ (* +double_2 +drop_far) +fall_pull)))
	+fall_eye (n2d 0.4) +fall_eye_long (n2d 1.3) +fall_eye_ease (n2d 6) +fall_fade +double_1
	;how long what is said of a thing the first time is up, and how long
	;before another may be said over it
	+told_long (n2d 5) +told_least (n2d 1.6)
	;a stack cleared: when each burst of sparks goes up, the first out of
	;the hole as the ball is gone down it, how many a burst is, how long
	;one lasts and how big it is; how fast they go up and out, what pulls
	;them down, and how long a burst lights the box, how much
	;of the box's own light goes down for them; when a key goes on
	;from it; and their colours, gold, silver and violet
	*party_at* (map (const n2d) '(0.7 1.5 2.1 2.8 3.3 3.9 4.4)) +party_sparks 200 +party_life (n2d 1.9) +party_size (n2d 0.075) +party_dim (n2d 0.78)
	+party_up (n2d 5.5) +party_out (n2d 2.4) +party_pull (doubles +double_0 (n2d -7) +double_0) +party_glow (n2d 0.45) +party_skip (n2d 1.5)
	*party_colours* (map (# (apply (const doubles) (map (const n2d) %0))) '((1.0 0.74 0.26) (0.88 0.94 1.0) (0.72 0.42 1.0)))
	;how long the fade to the other world is, and to the next level
	+fade_long (n2d 0.38) +fade_drop (n2d 0.9)
	;the light: once round in so many seconds, how high it stands, the
	;colour of it and of the light from all round, by day and by night
	+light_round (n2d 300) +light_high (n2d 0.8) +light_out (n2d 0.6) +light_steps 1000
	+day_light (doubles (n2d 1.15) (n2d 1.02) (n2d 0.82)) +day_sky (doubles (n2d 0.40) (n2d 0.39) (n2d 0.41))
	+night_light (doubles (n2d 0.52) (n2d 0.68) (n2d 1.12)) +night_sky (doubles (n2d 0.17) (n2d 0.20) (n2d 0.34))
	;the light's map
	+sun_texels 2048 +sun_deep (n2d 60) +sun_push (n2d 1.5)
	;how near the eye the bars stand, and the panel's places, of the view's
	;height: how big one is, and how far up its foot
	+bar_at (n2d 0.2) +slot_big (n2d 0.085) +slot_up (n2d 0.03)
	;how often the way through is asked for, at most, us
	+ask_every 400000
	;the patience to start with, us, with a child that makes a level, as an
	;emulated node may take a minute and more over one, and one asked of play
	+patience_level 240000000 +patience_way 30000000
	;how long a help is, seconds, and the most there may be, kept as
	;thousandths
	+help_long (n2d 5) +help_most (n2d 15) +help_kept (n2d 1000)
	;how many of the corners it can the bot runs on into the wall of
	+bot_rough (n2d 0.75)
	+second (n2d 1000000)
	+rate_least 28 +rate_most 55
	;how much of a second the Lisp of its frames may take, microseconds, for
	;the GPU to be what holds them back, where there is no native code
	+rate_lisp 400000
	;the Lisp of a frame that is slow, microseconds, for which the ball's
	;pictures are drawn by turns, how many frames they are all drawn first,
	;and how far from the ball what is seen in it is, cells
	+faces_slow 20000 +faces_all 4 +faces_far +double_4
	+mesh_box 5 +mesh_over 6 +mesh_spark 8
	;a glass to look with, a ring, out and back round its inside, and its
	;handle, hundredths of a badge
	*help_sign* '((57 27 56 32 54 37 50 41 45 43 40 44 35 43 30 41 26 37 24 32 23 27 24 22 26 17 30 13 35 11 40 10 45 11 50 13 54 17 56 22 57 27 51 27 50 24 49 21 46 18 43 17 40 16 37 17 34 18 31 21 30 24 29 27 30 30 31 33 34 36 37 37 40 38 43 37 46 36 49 33 50 30 51 27)
		(49 41 55 35 73 50 67 56))
	*spark_files* (list +particle_vertex +particle_puff_lit)
	*over_files* (list "apps/demos/worlds/over_vertex.shader" "apps/demos/worlds/over.shader")
	+config_version 100 +config_file (cat (get :home *env*) "worlds.tre") *config* :nil)

(defq select :nil id :t render :nil frames 0 since (pii-time) given 0 frame_took 0 due 0
	;how many frames there have been whose ball had all of its pictures drawn,
	;or since, by turns, while the Lisp of a frame is slow
	faces_turn 0
	want +small size +small shown :nil zoom 0 sub_frames 1 ladder :nil
	music :nil music_on :t
	;the stack: its name, its grade, which is the player's experience, its
	;levels, which is played, was all of it played by hand, and is the next
	;of the same name, a grade up
	name "first light" grade 0 stack (list) index 0 by_hand :t grown :nil
	;its number, so a level of another that comes late is known, and is it
	;to be shown once the level that is played has come
	;the cell and the world the level asked for starts at, a cell of -1 if it
	;is come to from the first of the stack
	stack_num 0 waited :nil
	;the try that was kept, for the first level there is, (. roll :kept), and
	;the cells whose help was had in it, :nil for a level not begun before
	resume '() resume_helped :nil resume_maze 0
	;how much help the player has, seconds of being played for, and are they
	;being, H held
	help +double_0 helping :nil
	;where the ball was as help was asked for, (:kept), and what help there
	;was, to be given back if the ball is lost while it is not the player's,
	;and is it to be
	help_from '() help_had +double_0 help_lost :nil
	;is it the training rooms, ./rooms.inc, what the player had learnt before
	;them, and where the ball is put back to in one, (:kept), the beginning
	;of the lane it is in
	training :nil learnt_own 0 room_from '()
	;the cell the ball is on, and the one it rolled from, -1 none
	on_cell -1 off_cell -1
	;the level shown and the one under it, as the ball drops, +level
	level :nil next_level :nil ahead :nil
	mode +mode_manual running :t bot :nil
	;what the bot has learnt of the black ball, a hand in its tilt near that
	nerve (nerve-load)
	;what is going on, and for how long
	act +act_look act_for +double_0 clock +double_0 frame_last (pii-time) behind +double_0
	;the keys held, the tilt as it is, and the power the left button uses
	held (list) pressed 0 glass_held :nil lean_x +double_0 lean_z +double_0
	;the powers this stack has given, what the panel shows
	had_powers (list)
	;the eye: the middle of what it sees and how many cells, and how many the
	;player wants
	eye_at (doubles +double_0 +double_0 +double_0) eye_seen +seen_near seen_want +seen_near seen_held +seen_close
	;the mouth of the tunnel it went in at, or the end of the bridge, and how
	;long it is in it
	tunnel_mouth :nil tunnel_long +double_1
	;where the jump took the ball from and to, its colour
	jump_from :nil jump_to :nil jump_colour (doubles +double_1 +double_1 +double_1)
	;the fade: which look it goes from and to, 0 light and 1 dark, how far it
	;has gone, and how long it is
	dark_from +double_0 dark_to +double_0 phase +double_1 fade_long +fade_long
	;the world the level was begun in, that which the ball went down the last
	;one's hole in
	begun_world +side_light begun_own :nil
	;where round the light is, 0 to 1, and when a hand last moved it
	light_at +double_0 light_dragged 0
	;the farm that makes levels, that which is asked of the one played, the
	;number of the try it is asked about, the state last asked, when, and is
	;an answer out
	jobs :nil ways :nil try_num 0 asked "" asked_at 0 asking :nil
	;what is written on the view, and what it says, so it is drawn again only
	;when that is another
	over :nil sun_blank :nil over_says "" over_gen 0
	;the things there are words for that the player has met, a bit for each
	;+hap; the words up, (title words), and for how long; the world, the
	;powers and the air the ball was in a step ago, to tell when one is
	;another; and has it been heard to land
	;the sparks of a stack cleared, a (Particles) for each colour, how many
	;bursts there have been, and since when the last, and has a key been
	;pressed to go on
	party :nil bursts 0 burst_for +double_10 skipped :nil
	;what flies up, ./puff.inc's, and the part of a piece a floor still has
	;for the way that has been rolled
	puffs (puff-start +mesh_spark) puff_left +double_0
	;the light the ball leaves where the walls glow, ./trail.inc's
	trail (list)
	;and that the black ball leaves, ./foe.inc's
	foe_trail (list)
	;how fast the water went, a step ago, east and south
	was_wash (list +double_0 +double_0)
	;what the ball is seen to weigh, on its way to what it does, so much of
	;what is left a second
	seen_weight +double_0 +weight_ease (n2d 6)
	learnt 0 told :nil told_for +double_0 was_world +side_light was_fast :nil was_weight 0 was_aloft :nil was_glued :nil was_held :nil was_hot :nil landed :nil)

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Worlds" (+sym_close +sym_max +sym_min) +event_close)
	;the stack by its name, any name; the player's experience, how big and
	;how hard a stack is; which of its levels; the play, held and let go; who plays;
	;the music, the song last, cut off where the row ends
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-textfield *name* (:paper +argb_white :font :font_body :hint_text "any name..." :clear_text "" :min_width 110)) :connect +event_name)
		(. (ui-spinner *experience* (:value 0 :minimum 0 :maximum (dec (length *board_grades*)))) :connect +event_experience)
		(. (ui-spinner *level* (:value 0 :minimum 0 :maximum (dec +board_levels))) :connect +event_level)
		(ui-tool-bar *train* (:paper :paper_toolbar2)
			(ui-buttons (+sym_layers) +event_train))
		(ui-tool-bar *run* (:paper :paper_toolbar2)
			(ui-buttons (+sym_run_hold) +event_run))
		(. (ui-radio-bar *mode* (+sym_full_auto +sym_manual)) :connect +event_mode)
		(ui-grid *music* (:grid_height 1 :paper :paper_toolbar2 :font :font_symbol)
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_prev))
		(ui-label *status* (:text "..." :font :font_body)))
	;where round the light is, which goes on, and is dragged to another
	(. (ui-slider *light* (:value 0 :maximum +light_steps :portion 1 :min_height 12)) :connect +event_light)
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first +small) :min_height (second +small))
		(ui-element *canvas* (make-canvas +small))))

(def *experience* :tip_text "experience")
(def *level* :tip_text "level")
(ui-tool-tips *train* '("training"))
(ui-tool-tips *mode* '("autopilot" "manual"))
(ui-tool-tips *music* '("prev" "play" "next"))

(defun eased (k)
	; (eased k) -> double
	;0 to 1, slow at both ends
	(defq k (max +double_0 (min +double_1 k)))
	(* k k (- +double_3 (* +double_2 k))))

(defun try-of (level)
	; (try-of level) -> roll
	(elem-get level +level_try))

(defun board-of (level)
	; (board-of level) -> board
	(elem-get (elem-get level +level_made) +made_board))

(defun act-set (what)
	; (act-set what)
	(setq act what act_for +double_0))

(defun try-begin (route)
	; (try-begin route)
	;a try at the level begun: its number, so an answer to the last is
	;known, and the bot that plays it, if one does
	(setq try_num (inc try_num) asked "" asking :nil behind +double_0 bot :nil helping :nil on_cell -1 off_cell -1
		was_world (. (try-of level) :world) was_fast :nil was_weight (. (try-of level) :weight) was_aloft :nil was_glued :nil was_held :nil was_hot :nil landed :nil)
	(and route (= mode +mode_auto) (setq bot (Bot (board-of level) (try-of level) route +bot_rough))))

(defun fade-to (dark long)
	; (fade-to dark long)
	;the look of the other world, or of the same, over so many seconds
	(when (/= dark dark_to)
		(setq dark_from dark_to dark_to dark phase +double_0 fade_long long)))

(defun whole-seen ()
	; (whole-seen) -> double
	;how many cells across the view is with all of a level in it
	(+ (n2d (first (board-of level))) +seen_edge))

(defun middle-of ()
	; (middle-of) -> doubles
	(defq half (* (n2d (first (board-of level))) +double_1/2))
	(doubles half +double_0 half))

(defun help-more (had)
	; (help-more had) -> double
	;what help there is with another earned
	(min +help_most (+ had +help_long)))

(defun config-save ()
	;the stack and the level come to, the first of the next if it is cleared
	;and the one under it if the ball is on its way there, and the try at it.
	;Nothing of the training is kept, it is the player's own that is there
	(unless training
	(defq falling (= act +act_drop) begun (and level (not falling) (/= act +act_cleared)))
	(scatter *config* :name name :grade grade :index (if (= act +act_cleared) 0 (if falling (inc index) index))
		:at (if (and level (<= +act_look act +act_flipper)) (. (try-of level) :kept) '())
		:begun (if (= act +act_cleared) +side_light begun_world) :by_hand by_hand :mode mode :zoom zoom :known learnt
		;the next level's help is had with it
		:help (n2i (* +help_kept (if begun help (help-more help)))) :helped (if begun (get :helped (try-of level)) '())
		:seen (n2i (* seen_want +double_10)) :light (n2i (* light_at (const (n2d +light_steps)))) :music music_on
		:gpu_rung (. (. ladder :gpu) :rung))
	(scatter *config* :maze (if begun (board-mark (board-of level)) 0))
	;one that is still to come is not the one on show
	(if waited (scatter *config* :index index :maze resume_maze :at resume :begun (if begun_own 0 begun_world) :helped (ifn resume_helped '())))
	(config-keep +config_file *config*)))

(defun try-new (&optional helped)
	; (try-new [helped])
	;a try at the level from its start, in the world it was dropped to in,
	;with nothing left of the last one, the light it left and what flew up
	(elem-set level +level_try (look-try (board-of level) (elem-get level +level_themes) helped begun_world))
	(setq trail (list) foe_trail (list))
	(puff-clear puffs)
	;the black ball, where there is one
	(defq of_grade (if training (room-foe-grade index) grade))
	(when (defq at (foe-lair (board-of level) of_grade))
		(set (try-of level) :foe (Foe (try-of level) (first at) (second at) of_grade (and (not training) (foe-super? (board-of level) of_grade))))))

(defun way-known ()
	; (way-known) -> :nil | route
	;the way through that a level was made with, if it is begun in the world
	;that begins in
	(if (= begun_world (elem-get (board-of level) +board_world)) (elem-get (elem-get (elem-get level +level_made) +made_solved) +solved_route)))

(defun world-look ()
	; (world-look) -> double
	;which look the world the player is in has: that of the light where the
	;two are the same, for nothing is to tell of the other
	(if (and (= (. (try-of level) :world) +side_dark) (not (elem-get level +level_alike))) +double_1 +double_0))

(defun themes-of (i)
	; (themes-of i) -> (theme theme)
	;the looks of a level of the stack, of its light world and its dark, that
	;differ in all of the training
	(map (# (elem-get *themes* %0)) (board-looks name (if training 1 grade) i (length *themes*))))

(defun theme-now ()
	; (theme-now) -> theme
	;the look of the world the ball is in
	(look-theme level (= (. (try-of level) :world) +side_dark)))

(defun drop-gone ()
	; (drop-gone) -> 0 to 1
	;how far the level the ball drops out of is gone from view
	(if (= act +act_drop) (eased (/ (- act_for +fall_eye) +fall_fade)) +double_0))

(defun next-seen? ()
	; (next-seen?) -> :t | :nil
	;is the next level the one most seen, as the ball drops to it
	(and next_level (> (drop-gone) +double_1/2)))

(defun theme-seen (dark)
	; (theme-seen dark) -> theme
	;the look most seen, the ball's level's, dark how much of its dark world
	;is, or that of the next once that is
	(if (next-seen?) (look-theme next_level (= begun_world +side_dark)) (look-theme level (> dark +double_1/2))))

(defun level-at (i)
	; (level-at i) -> level
	(look-level render (elem-get stack i) (themes-of i) (cat name " " (str i))))

(defun powers-shown ()
	; (powers-shown)
	;a place on the panel for each power there is a use of, as one is taken,
	;and as a try that was kept is gone on with
	(defq try (try-of level))
	(each! (lambda () (defq power (+ (!) +trick_power_first))
			(and (> (. try :uses power) 0) (not (find power had_powers)) (push had_powers power)))
		'() 0 (- +play_flips +play_power)))

(defun try-again ()
	; (try-again)
	;the same level from its start, or if it was not the player who lost the
	;ball, from where they asked for help, with what help they had. In a
	;training room, from the beginning of the lane it was in
	(try-new (get :helped (try-of level)))
	(when (defq back (if help_lost (. (try-of level) :resume help_from) (. (try-of level) :resume room_from)))
		(if help_lost (setq help help_had))
		(powers-shown))
	(setq help_lost :nil)
	(try-begin (unless back (way-known)))
	(fade-to (world-look) +fade_long)
	(act-set +act_play))

(defun level-begin (&optional played)
	; (level-begin [played])
	;the level that is shown to be played, looked over first, or if it was
	;dropped into, played, and so all seen, the eye gone back to the ball
	;the bot asks its way from anywhere but the start it was made to have
	(try-new)
	;what was kept is of the level as it was made then, which may not be this one
	(defq same (= resume_maze (board-mark (board-of level))) resumed (. (try-of level) :resume (if same resume '())))
	(powers-shown)
	(setq room_from '())
	;each thing in a room is told of there, and what the room is
	(if training (setq learnt 0 told (slice (elem-get *rooms* index) 0 2) told_for +double_0))
	(if resume_helped (set (try-of level) :helped (if same resume_helped (list))) (setq help (help-more help)))
	(setq resume '() resume_helped :nil)
	(try-begin (unless resumed (way-known)))
	(act-set +act_look)
	;some of the world it is begun in was seen by one who dropped to it
	(if played (setq act_for +look_dropped))
	(config-save))

(defun level-show ()
	; (level-show)
	;the spinner of the level showing which it is
	(def *level* :value index)
	(.-> *level* :layout :dirty_all))

(defun stack-set (called &optional begun)
	; (stack-set called [begun])
	;the stack of a name, for a player of the grade there is, asked for, all
	;of it at once: the level index is to go first, then those after it and
	;then those before. That is begun in a world, its own if not said. What
	;there is stays on show till it has come, (stack-begin)
	(setq name called stack (map! (const (lambda ())) '() 0 +board_levels) stack_num (inc stack_num) begun_own (not begun) begun_world (ifn begun begun_world) waited :t resume '() resume_helped :nil)
	(. *name* :set_text name)
	(level-show)
	;what is left of a stack that is not wanted now is not made
	(. jobs :clear)
	(. ways :clear)
	(setq asking :nil asked "")
	;the last added is the first to go
	(. jobs :add (map! (# (ask-level stack_num name (if training +room_grade grade) (% (+ index (- +board_levels (!) 1)) +board_levels))) '() 0 +board_levels)))

(defun level-pick (to)
	; (level-pick to)
	;another level of the stack gone to by hand: begun if it has been made,
	;or waited for, the next to be. To go on by it is not to have done those
	;between
	(if (> to index) (setq by_hand :nil))
	(setq index to help +double_0 begun_own :t waited :t resume '() resume_helped :nil)
	(level-show)
	(. jobs :order (# (if (= (getf %0 +ask_index) index) 0 1))))

(defun level-come (msg)
	; (level-come msg)
	;one made
	(when (= (getf msg +answer_num) stack_num)
		(bind '(i made) (answer-level msg))
		(elem-set stack i made)))

(defun experience-set (to)
	; (experience-set to)
	;the player's experience, and its spinner showing it
	(setq grade to)
	(def *experience* :value grade)
	(.-> *experience* :layout :dirty_all))

(defun training-end ()
	; (training-end)
	;no more of it, what was learnt there learnt
	(setq training :nil learnt (logior learnt learnt_own)))

(defun stack-typed (typed)
	; (stack-typed typed)
	;the stack of a name that was typed: one that is another begins with no
	;experience, the same one again from its first level as it was
	(if training (training-end))
	(if (nql (rnd-name-key typed) (rnd-name-key name)) (experience-set 0))
	(setq help +double_0 index 0 by_hand (= mode +mode_manual))
	(stack-set typed))

(defun stack-kept ()
	; (stack-kept)
	;the player's own game, as it was kept: its stack, and the try at it
	(setq index (. *config* :find :index))
	(experience-set (max 0 (min (. *config* :find :grade) (get :maximum *experience*))))
	(stack-set (. *config* :find :name) (if (/= (defq begun (. *config* :find :begun)) 0) begun))
	(setq resume_maze (. *config* :find :maze) resume (. *config* :find :at) resume_helped (. *config* :find :helped)
		by_hand (and (= mode +mode_manual) (. *config* :find :by_hand)) help (min +help_most (/ (n2d (. *config* :find :help)) +help_kept))))

(defun training-flip ()
	; (training-flip)
	;to the training rooms, the player's own game kept as it is, or back to it
	(cond
		(training (training-end) (stack-kept))
		(:t (config-save)
			(setq training :t learnt_own learnt index 0 by_hand :nil help +double_0)
			(stack-set "training"))))

(defun stack-begin ()
	; (stack-begin)
	;the stack asked for begun, once its level is there, in place of the last
	(when (and waited (elem-get stack index))
		(each (# (if %0 (look-end render %0))) (list level next_level ahead))
		;the one it is made to begin in, if not said
		(if begun_own (setq begun_own :nil begun_world (elem-get (elem-get (elem-get stack index) +made_board) +board_world)))
		(setq waited :nil had_powers (list) level (level-at index) next_level :nil ahead :nil
			phase +double_1 eye_seen (whole-seen) eye_at (middle-of))
		(level-begin)
		(setq dark_from (world-look) dark_to dark_from)))

(defun level-ahead ()
	; (level-ahead)
	;the next level's meshes, once it is there, made before they are wanted
	(and (nor waited ahead next_level) (< (inc index) +board_levels) (elem-get stack (inc index))
		(setq ahead (level-at (inc index)))))

(defun switches-left ()
	; (switches-left) -> :nil | num
	;how many switches there are left, :nil if there are as many as wanted
	(if (> (elem-get (board-of level) +board_flips) 0) (elem-get (get :play (try-of level)) +play_flips)))

(defun side-of ()
	; (side-of) -> double
	;how far to a side of the view the ball is, -1 the left to 1 the right,
	;what is heard of it not so far
	(max +double_-1 (min +double_1 (/ (- (first (. (try-of level) :place)) (first eye_at)) eye_seen))))

(defun happened-told (what)
	; (happened-told what)
	(and (= mode +mode_manual) (= 0 (logand learnt (happen-bit what))) (or (not told) (> told_for +told_least)) (defq words (happen-told what))
		(setq learnt (+ learnt (happen-bit what)) told words told_for +double_0)))

(defun happened (what)
	; (happened what)
	;a +hap has: heard, and said if it is the first time for who plays
	(happen-heard what (side-of))
	(happened-told what))

(defun stack-won ()
	; (stack-won)
	;the last level done: a player who did all of it has more experience,
	;up to the most there is, and the next stack is of that
	(setq grown (and by_hand (not training) (< grade (get :maximum *experience*))))
	(if grown (experience-set (inc grade)))
	(happened +hap_cleared)
	(setq bursts 0 skipped :nil party (map (lambda (&ignore) (Particles (list +mesh_spark) +party_life)) *party_colours*))
	(act-set +act_cleared))

(defun begun-look ()
	; (begun-look) -> double
	;which look the world a level is dropped to in has
	(if (= begun_world +side_dark) +double_1 +double_0))

(defun puffs-of (what hard)
	; (puffs-of what hard)
	;what flies as a +hap is, if anything, by the ball, as hard, 0 to 1
	(when (defq row (puff-hap what))
		(defq try (try-of level))
		(puff-burst puffs (first row) (second row) (. try :stands) (. try :vel) hard clock)))

(defun puffs-rolled (from)
	; (puffs-rolled from)
	;what the ball has thrown up as it rolled here from there, by the floor
	;it is on: where it rains only out of a puddle
	(defq try (try-of level) at (. try :place) far (roll-far from at) floor (elem-get (theme-now) +theme_floor))
	(when (and (= act +act_play) (not (. try :aloft?)) (< far +double_1)
			(or (/= floor +floor_rain) (and (happen-pool? at) (not (board-used? (board-of level) (. try :cell))))))
		(bind '(kind many left) (puff-roll floor far puff_left))
		(setq puff_left left)
		(if (> many 0) (puff-burst puffs kind many (. try :stands) (. try :vel) (min +double_1 (/ (vec-length (. try :vel)) (. try :top))) clock))))

(defun trail-left (at)
	; (trail-left at)
	;the light the ball at a place leaves behind it, in a world whose walls glow
	(if (look-spill? (theme-now)) (setq trail (trail-on trail at (- clock behind)))))

(defun heard (said)
	; (heard said)
	;what came to be as the ball rolled: a jump shown, a try lost, a level won
	(defq try (try-of level) on (elem-get (elem-get level +level_on) (. try :cell)) trick (if on (first on)))
	(when (find +said_broke said)
		(happened +hap_broke)
		(puffs-of +hap_broke +double_1)
		;by the weight the player had put on, not a step of the bot's way
		(and helping bot (not (get :pushed bot)) (setq bot :nil asked "")))
	(if (find +said_braced said) (happened +hap_brace))
	(if (find +said_opened said) (happened +hap_unlock))
	(when (find +said_helped said)
		(if (= mode +mode_manual) (setq help (help-more help)))
		(happened +hap_help))
	(cond
		((find +said_won said)
			(happened +hap_hole)
			(defq last_one (= index (dec +board_levels)))
			(cond
				(last_one (stack-won))
				(:t (setq begun_world (. try :world))
					(fade-to (begun-look) +fade_drop)
					(act-set +act_drop))))
		((find +said_lost said)
			(setq help_lost helping)
			(happened (case trick (+trick_trap +hap_trap) (+trick_enemy +hap_enemy) (+trick_crusher +hap_crush) (+trick_laser +hap_burnt) (+trick_furnace (if (play-fits? (. try :play) on) +hap_melt +hap_scorch)) (+trick_trapdoor +hap_door) (:t +hap_gap)))
			(if (eql trick +trick_trapdoor) (set try :dropped (. try :cell)))
			(if (eql trick +trick_crusher) (puffs-of +hap_crush +double_1))
			;gone in motes of the beam's colour
			(when (eql trick +trick_laser)
				(puffs-of +hap_burnt +double_1)
				(setq jump_colour (elem-get *look_colours* +trick_trap)))
			(when (eql trick +trick_furnace)
				(puffs-of +hap_melt +double_1)
				(setq jump_colour (elem-get *look_colours* trick)))
			(act-set +act_again))
		((find +said_jumped said)
			(setq jump_to (cat (. try :place)))
			(defq trick (. try :sent) from (+ (* (n2i (third jump_from)) (first (board-of level))) (n2i (first jump_from))))
			(each (# (if (= (elem-get %0 +item_cell) from) (setq jump_colour (ifn %1 jump_colour))))
				(elem-get (board-of level) +board_items) (elem-get level +level_jumps))
			(cond
				((eql trick +trick_tunnel)
					(happened +hap_tunnel)
					;as long as it is far
					(defq to (roll-at (first (board-of level)) from))
					(setq tunnel_mouth to tunnel_long (max +tunnel_least (min +tunnel_most (/ (vec-length (nums-sub jump_to to)) +tunnel_fast))))
					(act-set +act_tunnel))
				((eql trick +trick_bridge)
					(happened +hap_bridge)
					(setq tunnel_mouth (roll-at (first (board-of level)) from) tunnel_long (/ (vec-length (nums-sub jump_to tunnel_mouth)) +bridge_fast))
					(act-set +act_bridge))
				((eql trick +trick_spring)
					(happened +hap_spring)
					(setq tunnel_mouth jump_from tunnel_long (/ (vec-length (nums-sub jump_to jump_from)) +spring_fast))
					(act-set +act_spring))
				((eql trick +trick_flipper)
					(happened +hap_flipper)
					(set (try-of level) :batted (list from clock))
					(setq tunnel_mouth jump_from tunnel_long (/ (vec-length (nums-sub jump_to jump_from)) +flip_fast))
					(act-set +act_flipper))
				(:t (happened (if (= was_world (. try :world)) +hap_jump +hap_cross))
					(act-set +act_jump)))))
	(when (find +said_refused said)
		(happened (if (> (. try :weight) 0) +hap_sinks +hap_floats)))
	(when (find +said_took said)
		(if (defq what (case trick (+trick_speed +hap_speed) ((+trick_heavy +trick_light) (if (/= 0 (elem-get on +item_uses)) (if (= trick +trick_heavy) +hap_heavy +hap_light))) (+trick_fill +hap_fill) (+trick_drain +hap_drain) (:t :nil))) (happened what))
		(powers-shown)))

(defun stack-next ()
	; (stack-next)
	;the stack after one that is cleared: the same name in a bigger box, or
	;with a number on it once there is none bigger, or for the bot. After the
	;training it is the player's own again
	(defq called name)
	(unless (or grown training)
		(defq words (split name " ") n (catch (str-to-num (last words)) :nil) n (and n (> n 0) (> (length words) 1) n))
		(setq called (if n (join (push (most words) (str (inc n))) " ") (cat name " 2"))))
	(cond
		(training (training-flip))
		(:t (setq index 0 by_hand (= mode +mode_manual))
			(stack-set called))))

(defun tilt-wanted ()
	; (tilt-wanted) -> (x z)
	;what the keys held ask for
	(defq on (lambda (&rest keys) (if (some (# (find %0 held)) keys) +double_1 +double_0)))
	(list (- (on +sc_d +sc_right) (on +sc_a +sc_left)) (- (on +sc_s +sc_down) (on +sc_w +sc_up))))

(defun ask-way ()
	; (ask-way)
	;is there still a way through, asked of the farm when the state of play is
	;another, or the bot has none. Not while speed runs or the ball is in
	;the air, or on the lip of a pit, which is no state the solver knows
	(defq try (try-of level) now (pii-time))
	(when (and (not asking) (= act +act_play) (> (- now asked_at) +ask_every) (not (get :aloft try)) (not (. try :lip?))
			(<= (. try :running +trick_speed) +double_0))
		(defq play (. try :play) state (str play))
		(when (nql state asked)
			(setq asked state asked_at now asking :t)
			(. ways :add (list (ask-solve try_num (. try :board_left) play (. try :had?)))))))

(defun slosh-heard (try)
	; (slosh-heard try)
	;the water of a tank come to the end of its run and turned, heard there,
	;the further it went the louder
	(bind '(east south &rest now) (get :wash try))
	(when (= (elem-get (theme-now) +theme_floor) +floor_water)
		(each (lambda (was fast gone side)
				(and (< (* was fast) +double_0) (> (abs gone) +slosh_least) (happen-heard +hap_slosh side (min +double_1 (abs gone)))))
			was_wash now (list east south) (list (if (> east +double_0) +double_1/2 +double_-1/2) +double_0)))
	(setq was_wash now))

(defun slams-heard (try)
	; (slams-heard try)
	;each crusher of the world the ball is in that shut this step, and each
	;laser that was lit, the less the further off it is
	(defq now (get :clock try) was (- now +roll_dt) w (first (board-of level)) world (. try :world))
	(each (lambda ((trick cell there &ignore))
			(when (and (bits? there world) (< (defq far (roll-far (. try :place) (roll-at w cell))) +slam_far))
				(defq how (if (= trick +trick_crusher) (const crush-shut) (const laser-lit)))
				(and (< (how cell was) +double_1) (= (how cell now) +double_1)
					(happen-heard (if (= trick +trick_crusher) +hap_slam +hap_beam) (side-of) (- +double_1 (/ far +slam_far))))))
		(get :timed try)))

(defun foe-heard (try)
	; (foe-heard try)
	;what the black ball did, heard and said, and the light it leaves
	(when (defq foe (get :foe try))
		(each (lambda (what)
				(defq hap (case what (wind +hap_foe) (shove +hap_shove) ((cross sink rise) +hap_follow) (:t +hap_rid)) at (. foe :stands))
				(happened hap)
				(if (= hap +hap_follow) (setq foe_trail (list)))
				(if (defq row (puff-hap hap)) (puff-burst puffs (first row) (second row) at (. foe :vel) +double_1 clock)))
			(. foe :said))
		(and (not (. foe :gone)) (= (. foe :world) (. try :world)) (look-spill? (theme-now))
			(setq foe_trail (trail-on foe_trail (. foe :stands) (- clock behind))))))

(defun step-heard (try said)
	; (step-heard try said)
	;what is another way from a step ago, or was knocked on, heard and said
	(defq world (. try :world) fast (> (. try :running +trick_speed) +double_0) weight (. try :weight) aloft (. try :aloft?))
	;what flies is of the world it was thrown up in
	(when (/= world was_world) (puff-clear puffs) (setq trail (list) foe_trail (list)))
	(and (/= world was_world) (not (find +said_jumped said)) (not (elem-get level +level_alike)) (happened +hap_switch))
	(and fast (not was_fast) (happened +hap_run))
	;what it weighs is another, but as a wall, a crusher or a trapdoor has had that
	(and (/= weight was_weight) (or (/= weight 0) (nor (find +said_broke said) (find +said_braced said) (trick-at? +trick_trapdoor (elem-get level +level_on) (. try :cell) world)))
		(happened (case weight (1 +hap_weigh) (-1 +hap_float) (:t +hap_even))))
	(and aloft (not was_aloft) (happened +hap_leap))
	(and was_aloft (not aloft) (happened +hap_land))
	(if (. try :blown?) (happened-told +hap_wind))
	(if (defq slope (. try :slope)) (happened-told (if (= (first (play-slope (elem-get level +level_on) (. try :cell) (. try :world))) +trick_slope) +hap_slope +hap_chute)))
	(and (. try :glued?) (not was_glued) (happened +hap_glue))
	(when (> (. try :heat) +double_0)
		(unless was_hot (happen-heard +hap_hot (side-of)))
		(happened-told +hap_hot))
	(and (. try :held?) (not was_held) (progn (happened +hap_magnet) (puffs-of +hap_magnet +double_1)))
	(if (. try :spared?) (happened-told +hap_spared))
	(slosh-heard try)
	(slams-heard try)
	(foe-heard try)
	(if (switches-left) (happened-told +hap_few))
	(when (defq knock (. try :knocked))
		(defq before happen_knocked what (happen-knock (first knock) (second knock) (side-of) (elem-get (theme-now) +theme_knock)))
		(if (/= before happen_knocked) (puffs-of what (min +double_1 (first knock))))
		(happened-told what))
	(setq was_world world was_fast fast was_weight weight was_aloft aloft was_glued (. try :glued?) was_held (. try :held?) was_hot (> (. try :heat) +double_0)))

(defun help-on ()
	; (help-on)
	;is the player to be played for now, H or the glass held and some help
	;left: a way
	;from where the ball is asked for as it begins, and the ball theirs
	;again as it ends
	(defq want (and (= mode +mode_manual) (> help +double_0) (or glass_held (find +sc_h held)) :t))
	(when (nql want helping)
		(setq helping want bot :nil asked "" asked_at 0)
		(when want
			(defq try (try-of level))
			(setq help_from (if (or (. try :danger?) (. try :lip?)) '() (. try :kept)) help_had help
				learnt (logior learnt (happen-bit +hap_hint))))))

(defun played-lean (try)
	; (played-lean try) -> (x z)
	;the tilt while the player is played for: the bot's, and with none yet
	;level, or off the lip of a pit it is on, or back the way the ball came if
	;it is by what ends a try
	(cond
		(bot (if nerve (. nerve :lean bot) (. bot :lean)))
		((. try :lip?) (bot-off try))
		((and (/= off_cell -1) (. try :danger?))
			(bind '(dx & dz) (vec-norm (nums-sub (roll-at (first (board-of level)) off_cell) (. try :place))))
			(list dx dz))
		((list +double_0 +double_0))))

(defun play-on (dt)
	; (play-on dt)
	;the ball rolled on, a step of +roll_dt at a time, till something ends it
	(defq try (try-of level) k (min +double_1 (* dt +lean_ease)))
	(help-on)
	(setq behind (+ behind dt))
	(defq puff_from (cat (. try :place)))
	(bind '(want_x want_z) (tilt-wanted))
	(unless (or helping (= mode +mode_auto))
		(setq lean_x (+ lean_x (* (- want_x lean_x) k)) lean_z (+ lean_z (* (- want_z lean_z) k))))
	(while (and (= act +act_play) (>= behind +roll_dt))
		(setq behind (- behind +roll_dt) jump_from (cat (. try :place)))
		(defq x lean_x z lean_z)
		(when (or helping (= mode +mode_auto))
			;help is used up only as it plays
			(and helping bot (setq help (max +double_0 (- help +roll_dt))))
			(bind '(bx bz) (played-lean try))
			(setq x bx z bz)
			;what is seen of a tilt that jumps about as the bot's does
			(defq far (max +double_1 (sqrt (+ (* x x) (* z z)))) k (* +roll_dt +lean_ease))
			(setq lean_x (+ lean_x (* (- (/ x far) lean_x) k)) lean_z (+ lean_z (* (- (/ z far) lean_z) k))))
		(defq said (. try :step +roll_dt x z) cell (. try :cell))
		(if (/= cell on_cell) (setq off_cell (if (find +said_jumped said) -1 on_cell) on_cell cell))
		(and training (= act +act_play) (< (second (room-lane cell)) 2) (nor (. try :aloft?) (. try :lip?)) (setq room_from (. try :kept)))
		(and bot (list? (. bot :on said +roll_dt)) (setq bot :nil asked ""))
		(if (nempty? said) (heard said))
		(step-heard try said)
		(if (= act +act_play) (trail-left (. try :stands)))
		(if helping (help-on)))
	(puffs-rolled puff_from)
	(ask-way))

(defun way-come (msg)
	; (way-come msg)
	;an answer: the try is over if there is no way, and the bot has one
	(when (= (getf msg +answer_num) try_num)
		(bind '(lost route) (answer-way msg))
		(setq asking :nil)
		(cond
			((/= act +act_play))
			;what was used up is had again only from the start
			(lost (setq room_from '()) (happened +hap_stuck) (act-set +act_again))
			((and route (or helping (= mode +mode_auto)) (not bot))
				;the way is from where the ball was as it was asked, and not over
				;what ends a try
				(if (and (eql asked (str (. (try-of level) :play))) (not (. (try-of level) :danger?)))
					(setq bot (Bot (board-of level) (try-of level) route (if helping +double_0 +bot_rough)))
					(setq asked ""))))))

(defun mode-set (to)
	; (mode-set to)
	;who plays from now on
	(setq mode to bot :nil asked "" held (list))
	(if (= mode +mode_auto) (setq by_hand :nil)))

(defun look-over ()
	; (look-over)
	;the look a level begins with over, at a press of anything
	(and running (= act +act_look) (act-set +act_play)))

(defun look-each ()
	; (look-each) -> secs
	;how long each world of a level is seen, all of it, by this player
	(elem-get *look_each* (min grade (dec (length *look_each*)))))

(defun look-whole ()
	; (look-whole) -> secs
	;how long all of a level is seen: its one world and then its other, if
	;the two are not the same
	(defq each_long (look-each))
	(if (elem-get level +level_alike) each_long (+ each_long +look_fade each_long)))

(defun look-held? ()
	; (look-held?) -> :t | :nil
	;is all of a level seen, and the play held as it is
	(and level (not running) (= act +act_look) (< act_for (look-whole))))

(defun switch-worlds ()
	; (switch-worlds)
	;the ball to the other world, or the look to it where all of a level is
	;held to be looked at
	(and (look-held?) (not (elem-get level +level_alike)) (fade-to (- +double_1 dark_to) +look_fade))
	(look-over)
	(and running (= act +act_play) (= mode +mode_manual) (not helping) (. (try-of level) :switch)))

(defun use-power (power)
	; (use-power power)
	;one of what is had of a power used, by its place on the panel or its key
	(look-over)
	(and running (= act +act_play) (= mode +mode_manual) (not helping) (. (try-of level) :use power)))

(defun party-on (dt)
	; (party-on dt)
	;the bursts whose time has come, each of the next colour: the first out
	;of the hole, the rest over cells anywhere
	(setq burst_for (+ burst_for dt))
	(while (and (< bursts (length *party_at*)) (> act_for (elem-get *party_at* bursts)))
		(defq board (board-of level) w (first board) cell (if (= bursts 0) (elem-get board +board_hole) (random (* w w)))
			at (elem-set (roll-at w cell) 1 +double_1/10) pieces (list))
		(times +party_sparks
			(defq a (* +double_2pi (rnd-unit)) out (* +party_out (sqrt (rnd-unit))) up (* +party_up (+ +double_1/2 (* +double_1/2 (rnd-unit)))))
			(push pieces (particle-piece at (doubles (* out (cos a)) up (* out (sin a))) (rnd-way) +double_0 (* +party_size (+ +double_1/2 (rnd-unit))) clock)))
		(. (elem-get party (% bursts (length party))) :add 0 clock pieces)
		(happened +hap_burst)
		(setq bursts (inc bursts) burst_for +double_0)))

(defun party-low ()
	; (party-low) -> num
	;how much of the light there is, less as a stack is cleared
	(if (= act +act_cleared) (- +double_1 (* +party_dim (eased (min +double_1 (/ act_for (first *party_at*)))))) +double_1))

(defun party-colour ()
	; (party-colour) -> doubles
	;the light of the last burst there was, dying away
	(nums-scale (elem-get *party_colours* (% (max 0 (dec bursts)) (length *party_colours*)))
		(if (= act +act_cleared) (max +double_0 (- +double_1 (/ burst_for +party_glow))) +double_0)))

(defun stir-on (dt)
	; (stir-on dt)
	;the water, the snow and the jelly on, as they are while the ball is
	;played, while it is taken through a pipe or whatever else goes on, and
	;those of the level under it as it drops to that
	(setq behind (+ behind dt))
	(while (>= behind +roll_dt)
		(setq behind (- behind +roll_dt))
		(. (try-of level) :slosh +roll_dt lean_x lean_z)
		(if next_level (. (try-of next_level) :slosh +roll_dt lean_x lean_z))))

(defun act-on (dt)
	; (act-on dt)
	;whatever is going on, on by dt
	(setq act_for (+ act_for dt) told_for (+ told_for dt))
	(if (> told_for +told_long) (setq told :nil))
	(if (/= act +act_play) (stir-on dt))
	(cond
		((= act +act_look) (if (or (> act_for (+ (look-whole) +look_home)) (nempty? held)) (act-set +act_play)))
		((= act +act_play) (play-on dt))
		((= act +act_jump) (if (> act_for +jump_long) (act-set +act_play)))
		((= act +act_tunnel) (if (> act_for (+ tunnel_long +tunnel_down +tunnel_down)) (act-set +act_play)))
		((= act +act_bridge) (if (> act_for tunnel_long) (act-set +act_play)))
		((<= +act_spring act +act_flipper) (when (> act_for tunnel_long)
			(happened +hap_land)
			(act-set +act_play)))
		((= act +act_again) (when (> act_for +again_long)
			(try-again)
			(if (> help +double_0) (happened-told +hap_hint))))
		((= act +act_drop)
			;held at the rim till the next level is there
			(unless next_level (level-ahead) (setq next_level ahead ahead :nil act_for (if next_level act_for +double_0)))
			(when (and (not landed) (> act_for +fall_lands))
				(happened +hap_floor)
				(setq landed :t))
			(when (> act_for +drop_long)
				(look-end render level)
				(setq level next_level next_level :nil index (inc index) dark_from (begun-look) dark_to dark_from phase +double_1)
				(level-show)
				(elem-set eye_at 1 +double_0)
				(level-begin :t)))
		(:t (party-on dt)
			(if (or (> act_for +cleared_long) skipped) (stack-next))))
	(unless (or (= act +act_play) (= act +act_look))
		(defq k (- +double_1 (min +double_1 (* dt +lean_ease))))
		(setq lean_x (* lean_x k) lean_z (* lean_z k)))
	;the look of the world the player is in, in the middle of a jump
	(unless (or (= act +act_drop) (and (= act +act_jump) (< act_for +jump_turn)))
		(if (and (= act +act_look) (<= (look-each) act_for (look-whole)) (not (elem-get level +level_alike)))
			;all of the other world too, before it is played
			(fade-to (- +double_1 (world-look)) +look_fade)
			(fade-to (world-look) +fade_long)))
	(setq phase (min +double_1 (+ phase (/ dt fade_long)))))

(defun ball-fallen (far)
	; (ball-fallen far) -> place
	;where the ball is as it falls, from where it was come to the hole, or a
	;gap, so far down to a floor: on at the speed it came at, to rest over
	;the middle, then down, and a bounce or two
	(defq try (try-of level) from (. try :place) mid (roll-at (first (board-of level)) (. try :cell)) vel (. try :vel)
		s (min +double_1 (/ act_for +fall_settle)) s2 (* s s) s3 (* s2 s)
		k (+ (- (* +double_2 s3) (* +double_3 s2)) +double_1) on (* +fall_settle (+ (- s3 (* +double_2 s2)) s))
		way (# (+ (elem-get mid %0) (* k (- (elem-get from %0) (elem-get mid %0))) (* on (elem-get vel %0))))
		falling (max +double_0 (- act_for +fall_from)) down (* +fall_pull +double_1/2 falling falling)
		;the bounces, each a quarter as high as the last, once it is there
		since (- falling (sqrt (/ (* +double_2 far) +fall_pull))) high +fall_bounce y +double_0)
	(when (> since +double_0)
		(setq down far)
		(times 3
			(defq long (* +double_2 (sqrt (/ (* +double_2 high) +fall_pull))))
			(and (>= since +double_0) (< since long) (setq y (* +fall_pull +double_1/2 since (- long since))))
			(setq since (- since long) high (* high +double_1/4))))
	(doubles (way 0) (+ (- (second from) down) y) (way 2)))

(defun melting? ()
	; (melting?) -> :t | :nil
	;is the ball lost to a furnace, and not there yet
	(and (= act +act_again) (>= (. (try-of level) :heat) +double_1)))

(defun lost-long ()
	; (lost-long) -> double
	;how long the end of a ball that was lost takes before it is said to be:
	;one that cracks or melts is to be seen to
	(cond
		((/= (get :crushed (try-of level)) -1) (+ +crack_from +crack_gone))
		((melting?) +melt_long)
		(+double_1/4)))

(defun ball-now ()
	; (ball-now) -> (place whole beam)
	;where the ball is seen, how much of it, and the beam a jump has it in,
	;(place strong), or :nil
	(defq at (cat (. (try-of level) :place)) whole +double_1 beam :nil)
	(cond
		((= act +act_jump)
			(defq going (< act_for +double_1/2))
			(setq at (cat (if going jump_from jump_to))
				whole (if going (- +double_1 (/ act_for +jump_gone)) (/ (- act_for +jump_back) +jump_gone))
				beam (list (doubles (first at) +double_0 (third at)) (sin (* +double_pi (min +double_1 (* +double_2 (if going act_for (- act_for +double_1/2)))))))))
		((= act +act_tunnel)
			;in at the one mouth, along out of sight, and up out of the other
			(defq far (- act_for +tunnel_down) low (cond ((< far +double_0) (/ act_for +tunnel_down)) ((> far tunnel_long) (- +double_1 (/ (- far tunnel_long) +tunnel_down))) (+double_1))
				k (eased (/ far tunnel_long)) in (min +double_1 (/ act_for (* +tunnel_down +double_1/2))) from (nums-add jump_from (nums-scale (nums-sub tunnel_mouth jump_from) in)))
			(setq at (nums-add from (nums-scale (nums-sub jump_to from) k)))
			(elem-set at 1 (- +ball_radius (* +tunnel_deep low low)))
			(unless (< low +double_1) (setq whole +double_0)))
		((= act +act_bridge)
			;up the ramp, over, and down the other
			(defq k (eased (/ act_for tunnel_long)) over (nums-sub jump_to tunnel_mouth) off (max +double_0 (- +double_1 (/ act_for +bridge_on))) long (vec-length over))
			(setq at (nums-add (nums-add tunnel_mouth (nums-scale over k)) (nums-scale (nums-sub jump_from tunnel_mouth) off)))
			(elem-set at 1 (+ +ball_radius (bridge-ride (* k long) long))))
		((= act +act_spring)
			;thrown, up and down again as it goes
			(defq k (min +double_1 (/ act_for tunnel_long)) over (nums-sub jump_to tunnel_mouth))
			(setq at (nums-add tunnel_mouth (nums-scale over k)))
			(elem-set at 1 (+ +ball_radius (* +double_4 k (- +double_1 k) (+ +spring_high (* +spring_far (vec-length over)))))))
		((= act +act_flipper)
			;fast at first, and slower as it goes
			(defq k (min +double_1 (/ act_for tunnel_long)))
			(setq at (nums-add tunnel_mouth (nums-scale (nums-sub jump_to tunnel_mouth) (* k (- (const (n2d 1.5)) (* k +double_1/2)))))))
		((= act +act_drop)
			(setq at (ball-fallen +drop_far)))
		((and (= act +act_cleared) (= (. (try-of level) :cell) (elem-get (board-of level) +board_hole)))
			(setq at (ball-fallen +ground_far)))
		(:t (cond
				;into a gap, or gone where it is
				((/= act +act_again))
				((and (defq item (elem-get (elem-get level +level_on) (. (try-of level) :cell))) (or (= (first item) +trick_gap) (= (get :dropped (try-of level)) (. (try-of level) :cell))))
					(setq at (ball-fallen +ground_far)))
				((/= (get :crushed (try-of level)) -1)
					(setq whole (- +double_1 (/ (- act_for +crack_from) +crack_gone))))
				((melting?)
					(elem-set at 1 (* +ball_radius (- +double_1 (min +double_1 (/ act_for +melt_long)))))
					(setq whole (- +double_1 (/ (- act_for +melt_long) +double_1/2))))
				((setq whole (- +double_1 (* +double_2 act_for)))))
			;as high as the slope it is on, as it goes too
			(setq at (slope-up at (. (try-of level) :slope)))))
	(list at (max +double_0 (min +double_1 whole)) beam))

(defun eye-on (at dt)
	; (eye-on at dt)
	;the eye after the ball, all of a level seen as it is looked over or
	;dropped into, and never more of what is round it than it must; and as
	;the play is held, close in on the ball
	(defq whole (whole-seen) near (min (if running seen_want seen_held) whole) seen (if (and running (or (= act +act_cleared) (and (= act +act_look) (< act_for (look-whole))) (and (= act +act_drop) (> act_for +fall_eye)))) whole near)
		k (min +double_1 (* dt (if (or (not running) (= act +act_look)) +double_2 +eye_ease))) mid (middle-of))
	(setq eye_seen (+ eye_seen (* (- seen eye_seen) k)))
	(defq room (max +double_0 (* (- whole eye_seen) +double_1/2)))
	(each (lambda (i)
			(defq to (max (- (elem-get mid i) room) (min (+ (elem-get mid i) room) (elem-get at i))))
			(elem-set eye_at i (+ (elem-get eye_at i) (* (- to (elem-get eye_at i)) k))))
		'(0 2))
	;over the hole as the ball goes down it, and then after it
	(when (= act +act_drop)
		(unless (> act_for +fall_eye) (defq k (min +double_1 (* dt +fall_eye_ease)) mid (roll-at (first (board-of level)) (. (try-of level) :cell)))
		(each (# (elem-set eye_at %0 (+ (elem-get eye_at %0) (* k (- (elem-get mid %0) (elem-get eye_at %0)))))) '(0 2)))
		(elem-set eye_at 1 (neg (* +drop_far (eased (/ (- act_for +fall_eye) +fall_eye_long)))))))

(defun slot-box (i)
	; (slot-box i) -> (x y big)
	;where a place of the panel is on the view, pixels, in a row in the middle
	;along its foot
	(bind '(w h) size)
	(defq big (n2i (* (n2d h) +slot_big)) gap (/ big 8) n (length had_powers))
	(list (+ (/ (- w (- (* n (+ big gap)) gap)) 2) (* i (+ big gap))) (- h big (n2i (* (n2d h) +slot_up))) big))

(defun slot-at (x y)
	; (slot-at x y) -> :nil | trick
	;the power whose place on the panel a pixel of the view is in
	(some (lambda (power)
			(bind '(sx sy big) (slot-box (!)))
			(and (<= sx x (+ sx big)) (<= sy y (+ sy big)) power))
		had_powers))

(defun badge-box (right)
	; (badge-box right) -> (x y big)
	;where the badge at a side of the view's foot is, the right or the left
	(bind '(& y big) (slot-box 0))
	(list (if right (- (first size) big (/ big 4)) (/ big 4)) y big))

(defun badge-at? (right x y)
	; (badge-at? right x y) -> :t | :nil
	;is a pixel of the view in that badge
	(bind '(bx by big) (badge-box right))
	(and (<= bx x (+ bx big)) (<= by y (+ by big))))

(defun ball-at? (x y)
	; (ball-at? x y) -> :t | :nil
	;is a pixel of the view on the ball, or as near as a finger may be: half
	;a cell, or so much of the view if all of a level is seen
	(defq at (. (try-of level) :place) wide (n2d (first size)) cells (/ eye_seen wide)
		dx (- (* (- (n2d x) (* wide +double_1/2)) cells) (- (first at) (first eye_at)))
		dz (- (* (- (n2d y) (* wide +double_1/2)) cells) (- (third at) (third eye_at))))
	(< (sqrt (+ (* dx dx) (* dz dz))) (max +double_1/2 (* eye_seen +touch_near))))

(defun over-badge (*canvas* right text colour signs)
	; (over-badge *canvas* right text colour signs)
	;a number at a side of the view's foot, the right or the left, under its
	;sign, paths of places a hundredth of the badge apart, or the sign alone
	;in its middle, text ""
	(bind '(x y big) (badge-box right))
	(defq edge (max 2 (/ big 24)) q (n2q big) down (if (eql text "") (* q 0.23) 0.0))
	(.-> *canvas* (:set_color colour) (:fbox x y big big)
		(:set_color 0xe0141820) (:fbox (+ x edge) (+ y edge) (- big edge edge) (- big edge edge))
		(:set_color colour))
	(each (lambda (ps)
			(defq out (path))
			(each (# (push out (* q (n2q %0) 0.01))) ps)
			(. *canvas* :fpoly (n2q x) (+ (n2q y) down) +winding_none_zero (list out)))
		signs)
	(unless (eql text "")
		(defq paths (font-glyph-paths (create-font +hold_bold (/ big 4)) text))
		(bind '((x0 y0) (x1 y1)) (vec-bounds-2d paths))
		(.-> *canvas* (:set_color +argb_white)
			(:fpoly (- (+ (n2q x) (* q 0.5)) (* (+ x0 x1) 0.5)) (- (+ (n2q y) (* q 0.73)) (* (+ y0 y1) 0.5)) +winding_none_zero paths))))

(defun switch-shown ()
	; (switch-shown) -> :nil | str
	;what the sign of two ways says, how many switches are left, or no more
	;than that there are two worlds, for who plays, once there are
	(defq left (switches-left))
	(cond
		(left (str left))
		((and (= mode +mode_manual) (not (elem-get level +level_alike))) "")))

(defun over-switches (*canvas* left)
	; (over-switches *canvas* left)
	;the sign of two ways, a tap on it a switch, over how many are left if
	;they run out, (switch-shown), red with none
	(over-badge *canvas* :t left (if (eql left "0") 0xffff4a3a 0xff4dff88)
		'((16 15 62 15 62 8 84 20 62 32 62 25 16 25) (84 46 38 46 38 53 16 41 38 29 38 36 84 36))))

(defun help-left ()
	; (help-left) -> :nil | num
	;how many seconds of help there are, :nil if it is not a player's
	(if (= mode +mode_manual) (n2i (+ help (const (n2d 0.99))))))

(defun over-help (*canvas* left)
	; (over-help *canvas* left)
	;how many seconds of help are left, under a glass, grey with none and
	;brighter as it is used
	(over-badge *canvas* :nil (str left) (if (= left 0) 0xff565a64 (if helping 0xffffe08a 0xfff2f2cc)) *help_sign*))

(defun over-edge (wide)
	; (over-edge wide) -> fixed
	;an edge so wide where the view is 700 high, as much of any other
	(max 1.0 (/ (* wide (n2q (second size))) 700.0)))

(defun over-line (words y high)
	; (over-line words y high)
	;a line of plain words on the canvas, white with a dark edge, so it is
	;read over anything, its font so high, the top of its letters at y
	(defq font (hold-fit +hold_bold words high (/ (* (first size) 9) 10)) paths (font-glyph-paths font words))
	(bind '((x0 y0) (x1 &ignore)) (vec-bounds-2d paths))
	(defq x (- (* (n2q (first size)) 0.5) (* (+ x0 x1) 0.5)) y (- (n2q y) y0))
	(.-> *canvas* (:set_color 0xe0101418)
		(:fpoly x y +winding_none_zero (path-stroke-polygons (list) (over-edge 4.0) +join_round paths))
		(:fpoly x y +winding_none_zero paths)
		(:set_color +argb_white) (:fpoly x y +winding_none_zero paths)))

(defun over-write (*canvas* try words under)
	; (over-write *canvas* try words under)
	;the panel, a place for each power with its uses left, in a brighter frame
	;while there are some; words over the view, in chrome, and a line under them;
	;and up the view what is said of a thing the first time
	(. *canvas* :fill 0)
	(each (lambda (power)
			(bind '(x y big) (slot-box (!)))
			(defq edge (max 2 (/ big 24)) uses (. try :uses power) q (n2q big) on (> (. try :running power) +double_0))
			;one that is on is lit
			(.-> *canvas* (:set_color (if on +argb_white (if (> uses 0) 0xffffe08a 0xff8a8f9c))) (:fbox x y big big)
				(:set_color (if on (case power (+trick_speed 0xffb07800) (+trick_heavy 0xff2c62d8) (:t 0xffc04a7c)) 0xe0141820)) (:fbox (+ x edge) (+ y edge) (- big edge edge) (- big edge edge)))
			;its sign, of places a hundredth of it apart
			(defq pts (lambda (&rest ps) (defq out (path)) (each (# (push out (* q (n2q %0) 0.01))) ps) (list out)))
			(. *canvas* :set_color (if on +argb_white (if (= uses 0) 0xff565a64 (case power (+trick_speed 0xffffc21c) (+trick_heavy 0xff8ab4ff) (:t 0xffffa8d0)))))
			(cond
				((= power +trick_speed) (. *canvas* :fpoly (n2q x) (n2q y) +winding_none_zero (pts 52 14 24 52 42 52 32 82 64 42 46 42 58 14)))
				((= power +trick_light)
					;a balloon and its string
					(. *canvas* :fpoly (n2q x) (n2q y) +winding_none_zero (pts 50 14 62 18 69 28 69 40 62 52 53 60 56 65 44 65 47 60 38 52 31 40 31 28 38 18))
					(. *canvas* :fbox (+ x (/ (* big 49) 100)) (+ y (/ (* big 65) 100)) (max 1 (/ (* big 3) 100)) (/ (* big 18) 100)))
				(:t (. *canvas* :fpoly (n2q x) (n2q y) +winding_none_zero (pts 34 34 56 34 68 78 22 78))
					(. *canvas* :fbox (+ x (/ (* big 38) 100)) (+ y (/ (* big 18) 100)) (/ (* big 14) 100) (/ (* big 12) 100))))
			(defq font (create-font +hold_bold (/ big 5)) text (str uses))
			(bind '(tw th) (font-glyph-bounds font text))
			(.-> *canvas* (:set_color +argb_white)
				(:fpoly (n2q (- (+ x big) (* 2 tw) (* 2 edge) 2)) (n2q (- (+ y big) (* 2 edge) 2)) +winding_none_zero (font-glyph-paths font text)))
			;the key that uses it, small, at its other corner
			(defq font (create-font +hold_bold (/ big 7)) text (str (inc (!))))
			(bind '(& th) (font-glyph-bounds font text))
			(.-> *canvas* (:set_color 0xff8a8f9c)
				(:fpoly (n2q (+ x (* 3 edge))) (n2q (+ y th (* 3 edge))) +winding_none_zero (font-glyph-paths font text))))
		had_powers)
	(if (defq left (switch-shown)) (over-switches *canvas* left))
	(if (defq left (help-left)) (over-help *canvas* left))
	;a line is so far under the foot of the chrome it goes with, however
	;big that is; a stack done is all that is said while it is
	(defq high (second size))
	(if words (hold-chrome words (/ (* high 11) 20) (/ high 7) (over-edge 4.0)))
	(if under (over-line under (/ (* high 59) 100) (/ high 20)))
	(when (and told (not under))
		(hold-chrome (first told) (/ (* high 15) 100) (/ high 11) (over-edge 3.0))
		(over-line (second told) (/ (* high 18) 100) (/ high 22)))
	(. *canvas* :swap +swap_write))

(defun over-draws ()
	; (over-draws) -> draws
	;what is written on the view, made again if it says another thing
	(defq try (try-of level) words (cond ((and (= act +act_again) (> act_for (lost-long))) "TRY AGAIN") ((and (= act +act_cleared) (> act_for (first *party_at*))) "WELL DONE"))
		;what a stack cleared has come to
		under (and words (= act +act_cleared) (cat name ", all ten" (if grown (cat ", experience " (str grade)) "")))
		says (str (list size words under told (switch-shown) (help-left) helping (map (# (list %0 (. try :uses %0) (> (. try :running %0) +double_0))) had_powers))))
	(cond
		((and (empty? had_powers) (nor words told (switch-shown) (help-left))) '())
		(:t (when (nql says over_says)
				(bind '(w h) size)
				(unless (and over (eql (. over :pref_size) size)) (setq over (. (ifn (canvas-shared w h 1) (Canvas w h 1)) :set_canvas_flags +canvas_flag_antialias)))
				(over-write over try words under)
				(setq over_says says over_gen (inc over_gen))
				(def over :picture_gen over_gen))
			(list (list +mesh_over '() (list (list 'show +double_1)) (list over) *over_files*)))))

(defun draw-frame (dt)
	; (draw-frame dt)
	;the level as the player sees it, its light's map, and what is seen from
	;the ball
	(bind '(at whole beam) (ball-now))
	;over a bridge, down a pipe or through the air it goes along, and into a gap
	(if (<= +act_tunnel act +act_again) (trail-left at))
	(eye-on at dt)
	(look-waters render level)
	(defq ;up in the room, as the box has it, leaning, and the ways about it
		room_up (vec-norm (doubles (* lean_x (neg +lean_far)) +double_1 (* lean_z (neg +lean_far))))
		right (vec-norm (nums-sub (doubles +double_1 +double_0 +double_0) (nums-scale room_up (first room_up))))
		back (vec-cross-3d right room_up) forward (nums-scale room_up +double_-1) up (nums-scale back +double_-1)
		eye (nums-add eye_at (nums-scale room_up (/ eye_seen (const (* +double_2 +spread)))))
		view (view-matrix (view-lens +spread +spread +near +far) (view-look right up forward) eye)
		;a way as the room has it: asked with each of the ball's pictures' own
		;right as well, so the box's has another name
		room_right right in_room (# (doubles (nums-dot %0 room_right) (nums-dot %0 room_up) (nums-dot %0 back)))
		;how much of the dark world there is, and the light, that swings to the
		;other side for it
		dark (+ dark_from (* (- dark_to dark_from) (eased phase)))
		round (+ (* light_at +double_2pi) (* +double_pi dark))
		sun_room (doubles (* +light_out (cos round)) +light_high (* +light_out (sin round)))
		sun (nums-add (nums-add (nums-scale right (first sun_room)) (nums-scale room_up (second sun_room))) (nums-scale back (third sun_room)))
		;a stack cleared, the lights go down, and each burst lights the box
		low (party-low) sun_light (nums-scale (vec-lerp +day_light +night_light dark) low)
		sky_light (nums-add (nums-scale (vec-lerp +day_sky +night_sky dark) low) (party-colour))
		sun_size (+ (* eye_seen (const (n2d 1.7))) +double_3)
		sun_lens (sun-lens-floor eye_at sun sun_size +sun_deep +sun_texels) casts (list)
		dropping (= act +act_drop) gone (drop-gone)
		;the room is that of the level most seen
		theme (theme-seen dark) room_of (if (next-seen?) next_level level)
		;the light's map is a pass, and only the GPU draws those. What shades
		;is one world or the other, one level or the next: what changes does
		;so half way, when there is no shade, so none is seen to come or go
		gpu (. render :gpu?) sun_pic (if gpu "p sun" sun_blank) half_way (if dropping gone (if (/= dark_from dark_to) (eased phase) +double_0))
		shade (if gpu (abs (- +double_1 (* +double_2 half_way))) +double_0)
		place_in (list (list 'sun_lens sun_lens) (list 'sun_push (/ (* +sun_push sun_size) (n2d +sun_texels))))
		lit_all (list (list 'sun sun) (list 'sun_light sun_light) (list 'sky_light sky_light)
			(list 'sun_on shade) (list 'sun_texels (n2d +sun_texels)) (list 'sun_bias (/ sun_size (* (n2d +sun_texels) +sun_deep))))
		fade_in (list (list 'phase phase) (list 'dark_from dark_from) (list 'dark_to dark_to))
		;the level under it, in the world the ball drops in
		under_dark (begun-look) under_in (list (list 'phase +double_1) (list 'dark_from under_dark) (list 'dark_to under_dark) (list 'lit_up gone))
		ball_in (list 'ball (cat at (doubles (if (> whole +double_1/2) +ball_radius +double_0))))
		none_in (list 'ball (cat at (doubles +double_0)))
		foe (get :foe (try-of level))
		;all there is but the ball, from an eye
		draw (lambda (view eye forward right up casts ball_in near)
			(defq view_in (cat (list (list 'lens view)) place_in) lit_in (cat (list (list 'eye eye) ball_in (list 'seconds clock)) lit_all) under (> gone +double_1/2))
			(cat (if next_level (look-draws next_level eye view_in (cat lit_in under_in) +double_1 under_dark +drop_far :nil clock (if under casts) sun_lens sun_pic near) '())
				(look-draws level eye view_in (cat (list (list 'lit_up +double_1)) lit_in fade_in) (- +double_1 gone) dark +double_0 dropping clock (unless under casts) sun_lens sun_pic near)
				(if foe (look-foe foe view_in (cat (list (list 'lit_up +double_1)) lit_in fade_in) (* (- +double_1 gone) (if (= (. foe :world) +side_dark) dark (- +double_1 dark))) clock (unless under casts) sun_lens sun_pic) '())))
		;the light the ball leaves, after the ball, for it comes up over its back
		left (# (look-trail trail at (> dark +double_1/2) %0 %1 (- +double_1 gone) clock))
		foe_left (# (if (and foe (not (. foe :gone)) (nempty? foe_trail))
			(look-trail foe_trail (. foe :stands) (> dark +double_1/2) %0 %1 (- +double_1 gone) clock (if (get :super foe) *look_super_trail* *look_foe_trail*)) '()))
		;the snow of a globe, after all else but what is seen through too
		snow (lambda (view eye)
			(defq view_in (cat (list (list 'lens view)) place_in) lit_in (cat (list (list 'eye eye)) lit_all))
			(cat (if next_level (look-snow next_level eye view_in (cat lit_in under_in) +double_1 under_dark +drop_far) '())
				(look-snow level eye view_in (cat (list (list 'lit_up +double_1)) lit_in fade_in) (- +double_1 gone) dark +double_0)))
		;what can be seen: about the eye, but as one drops, and about the ball
		main (draw view eye forward right up casts ball_in (unless dropping (list (first eye_at) (third eye_at) (+ (/ eye_seen +double_2) +double_1))))
		faces_slow (> frame_took +faces_slow)
		ball (look-ball at +ball_radius (cat (list (list 'lens view)) place_in)
			(cat (list (list 'eye eye) ball_in (list 'lit_up +double_1)) lit_all fade_in) whole
			(if (and (= act +act_again) (/= (get :crushed (try-of level)) -1)) (min +double_1 (/ act_for +crack_long)) +double_0)
			(if (melting?) (min +double_1 (/ act_for +melt_long)) +double_0)
			(min +double_1 (. (try-of level) :heat)) seen_weight jump_colour clock casts sun_lens sun_pic)
		faces (if (> whole +double_0)
			(look-faces at (lambda (view forward right up)
				(cat (draw view at forward right up :nil none_in (list (first at) (third at) +faces_far)) (left view at) (foe_left view at)
					(look-room room_of theme clock (in_room forward) (in_room right) (in_room up) +double_1 sun_room sun_light dark) (snow view at))) (and faces_slow (> faces_turn +faces_all) faces_turn)) '())
		;what glows over a level so far down, its lamps, its lasers and furnaces
		glows (lambda (level cover dark down)
			(defq view_in (cat (list (list 'lens view)) place_in))
			(cat (look-glows level view_in cover dark down) (look-rays level view_in cover dark down clock)))
		pixel (/ (* +double_2 +spread) (n2d (second size))) try (try-of level))
	(sub-frames-frame render (cat main ball (left view eye) (foe_left view eye)
			(look-room room_of theme clock (in_room forward) (in_room right) (in_room up) +spread sun_room sun_light dark)
			(snow view eye)
			(if (= act +act_cleared) (apply (const cat) (map (lambda (sparks colour)
					(. sparks :draws clock (list (list 'lens view) (list 'eye eye) (list 'right right) (list 'up up) (list 'gravity +party_pull)
							(list 'wrap (const (doubles +double_0 +double_0 +double_0))) (list 'pixel pixel) (list 'pixels +double_1) (list 'long +double_0))
						(list (list 'colour colour) (list 'light colour) (list 'most +double_1) (list 'lit +double_0) (list 'vary +double_0) (list 'hold +double_1)
							(list 'rounded +double_1/2) (list 'soft (const (n2d 0.4)))) '() *spark_files* :none))
				party *party_colours*)) '())
			(glows level (- +double_1 gone) dark +double_0)
			(if next_level (glows next_level gone under_dark +drop_far) '())
			(puff-draws puffs clock (list (list 'lens view) (list 'eye eye) (list 'right right) (list 'up up) (list 'wrap (const (doubles +double_0 +double_0 +double_0)))
				(list 'pixel pixel) (list 'pixels +double_1) (list 'long +double_0)) (nums-add sky_light (nums-scale sun_light (const (n2d 0.6))))
				;a chip off a wall in the light that wall is in
				(cat (look-chip (theme-now) (= (. try :world) +side_dark)) lit_all (look-lit level +double_0 dark)
					(list (list 'sun_lens sun_lens) (list 'eye eye) (list 'right right) (list 'up up)))
				(list sun_pic))
			(if beam (look-beam (first beam) (second beam) (cat (list (list 'lens view)) place_in) jump_colour clock) '())
			;how long speed yet runs, while it does
			(if (<= (. try :running +trick_speed) +double_0) '()
				(charge-bars (list :nil (. try :running +trick_speed))
					+mesh_box +bar_files view eye right up forward pixel +spread +spread +bar_at))
			(over-draws))
		(cat (list (list "sun" +sun_texels +sun_texels :t casts)) faces)
		sub_frames frames +look_sky)
	(++ frames)
	;all of them are drawn again before they go by turns once more
	(setq faces_turn (if faces_slow (inc faces_turn) 0)))

(defun light-on (dt)
	; (light-on dt)
	;the light round by dt, and its slider with it, unless a hand has it
	(when (> (- (pii-time) light_dragged) 1000000)
		(setq light_at (+ light_at (/ dt +light_round)) light_at (- light_at (floor light_at)))
		(defq step (n2i (* light_at (const (n2d +light_steps)))))
		(if (/= step (get :value *light*)) (def (. *light* :dirty) :value step))))

(defun config-default ()
	(scatter (Emap) :version +config_version :name name :grade 0 :index 0 :begun 0 :maze 0 :at '() :by_hand :t :mode +mode_manual :zoom 1
		:seen 0 :known 0 :help 5000 :helped '() :light 620 :music :t :gpu_rung +sub_frames_rungs))

(defun config-load ()
	;the defaults with what was kept laid over them,
	;docs/ai_digest/app_configuration.md
	(setq *config* (config-kept +config_file +config_version (config-default))))

(defun making ()
	; (making) -> (what left)
	;the first level there is to show
	(list "the levels" (if level 0 1)))

(defun next-frame ()
	;the next frame, if the last is whole
	(and shown (not (. render :busy)) (show-canvas))
	(unless (. render :busy) (stack-begin))
	(cond
		((. render :busy))
		((hold-on? (const making)) (setq frame_last (pii-time)))
		(:t (defq start (pii-time) dt (min +double_1/10 (/ (n2d (- start frame_last)) +second)))
			(setq frame_last start)
			(new-canvas)
			(when (and running level)
				(setq clock (+ clock dt))
				(if level (setq seen_weight (+ seen_weight (* (min +double_1 (* dt +weight_ease)) (- (n2d (. (try-of level) :weight)) seen_weight)))))
				(light-on dt)
				(unless waited (act-on dt) (level-ahead)))
			;from the one world to the other goes on as the play is held
			(unless running (setq phase (min +double_1 (+ phase (/ dt fade_long)))))
			(when level
				(defq try (try-of level) rolls (and running (not waited) (= act +act_play) (not (. try :aloft?))))
				(bind '(& & east south) (get :wash try))
				;water is heard as it goes, and a little when it does not
				(defq seen_floor (elem-get (theme-seen dark_to) +theme_floor))
				(happen-around seen_floor (if (= seen_floor +floor_water) (min +double_1 (+ (const (n2d 0.12)) (abs east) (abs south)))))
				(happen-heat (if rolls (min +double_1 (. try :heat)) +double_0) (side-of))
				(cond
					((= act +act_tunnel) (happen-roll +floor_pipe +double_1/2 :nil (side-of)))
					((= act +act_bridge) (happen-roll +floor_bridge +double_1/2 :nil (side-of) (first (ball-now))))
					((happen-roll (elem-get (theme-now) +theme_floor) (if rolls (/ (vec-length (. try :vel)) (. try :top)) +double_0) (and rolls (. try :blown?)) (side-of) (. try :place)
						(board-used? (board-of level) (. try :cell))))))
			(and level (not (hold-up?)) (draw-frame dt))
			(setq given start frame_took (- (pii-time) start)))))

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

(defun run-flip ()
	; (run-flip)
	;the play held, or on again: close in on the ball, or all of the level if
	;that is what was seen
	(setq running (not running) seen_held +seen_close)
	(if (look-held?) (setq seen_held (whole-seen)))
	(run-show))

(defun status-text (rate)
	; (status-text rate) -> str
	(defq w (str (first (board-of level))) flips (elem-get (board-of level) +board_flips))
	(cat name (if training (cat ", " (first (elem-get *rooms* index)) ", room ") (cat " " w "x" w ", level ")) (str index) " of " (str (dec +board_levels))
		(if (> flips 0) (cat ", " (str (elem-get (get :play (try-of level)) +play_flips)) " switches left") "")
		", " (str rate) " frames a second, " (. render :how) (sub-frames-status render sub_frames)
		(if (defq song (. music :title)) (cat ", " song) "")))

(defun main ()
	;one of it on this system, ./app.lisp: what is sent to it is not read
	(defq service (mail-declare (mail-mbox) "@Worlds" "Worlds 1.0"))
	(config-load)
	(hold-open "Worlds" "By Chris and Claude" +sizes (. *config* :find :zoom))
	(setq select (task-mboxes +select_size) render (Render-tris *canvas* "apps/demos/worlds/level_vertex.shader" "apps/demos/worlds/wood.shader"))
	(def render :clear +argb_black)
	(look-start render)
	(setq sun_blank (sun-picture 1))
	(.-> render (:mesh +mesh_box (bolt-verts) (first +bar_files)) (:mesh +mesh_over (sky-verts) (first *over_files*))
		(:mesh +mesh_spark (particle-puff-mesh) +particle_vertex))
	;a level each, on nodes of their own, one to a node: two on one would
	;both be late, and the first of them is waited for. What is asked of
	;play has a child to itself, ./child.lisp
	(setq jobs (Jobs (cat *app_root* "child.lisp") (elem-get select +select_task) (elem-get select +select_reply) (list +board_levels 0 1) :t)
		ways (Jobs (cat *app_root* "child.lisp") (elem-get select +select_way_task) (elem-get select +select_way_reply) '(1 1 0) :t)
		ladder (Details 0 +sub_frames_rungs 0 (. *config* :find :gpu_rung) +rate_least +rate_most)
		learnt (ifn (. *config* :find :known) 0)
		music (Music select +select_music) music_on (. *config* :find :music)
		light_at (/ (n2d (. *config* :find :light)) (const (n2d +light_steps)))
		mode (. *config* :find :mode))
	(if (> (defq kept (. *config* :find :seen)) 0) (setq seen_want (max +seen_least (/ (n2d kept) +double_10))))
	(detail-set)
	(. *mode* :set_selected mode)
	(stack-kept)
	(if music_on (. music :start))
	(music-show)
	(run-show)
	(happen-start)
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
			((= idx +select_reply) (if (. jobs :answered msg) (level-come msg)))
			((= idx +select_way_task) (. ways :launched msg))
			((= idx +select_way_reply) (if (. ways :answered msg) (way-come msg)))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_main)
				(defq on_view (= (getf msg +ev_msg_target_id) (. *canvas* :get_id)))
				(cond
					((= (setq id (view-event msg +event_run)) +event_close)
						(setq id :nil))
					((= id +event_max) (set-zoom +sizes (inc zoom)))
					((= id +event_min) (set-zoom +sizes (dec zoom)))
					;the GUI resized, the size it is set to fitted again, (view-room)
					((= id +event_layout) (set-zoom +sizes zoom))
					((= id +event_name)
						(defq typed (get :clear_text *name*))
						(if (nempty? (rnd-name-key typed)) (stack-typed typed)))
					((= id +event_experience)
						;turned up or back by hand: the stack of that name for it
						(defq to (get :value *experience*))
						(when (/= to grade)
							(if training (training-end))
							;back to the first game of all is a new player
							(if (= to 0) (setq learnt 0))
							(setq grade to help +double_0 index 0 by_hand (= mode +mode_manual))
							(stack-set name)))
					((= id +event_level)
						(if (/= (defq to (get :value *level*)) index) (level-pick to)))
					((= id +event_run) (run-flip))
					((= id +event_train) (training-flip))
					((= id +event_mode) (mode-set (. *mode* :get_selected)))
					((= id +event_light)
						(setq light_dragged (pii-time) light_at (/ (n2d (get :value *light*)) (const (n2d (inc +light_steps))))))
					((= id +event_prev) (. music :move -1))
					((= id +event_next) (. music :move 1))
					((= id +event_music) (music-flip))
					;what is typed in the name is the name's alone
					((. *window* :typing msg)
						(. *window* :event msg))
					((= (defq type (getf msg +ev_msg_type)) +ev_type_key_down)
						(defq key (getf msg +ev_msg_key_scode))
						(unless (find key held)
							(push held key)
							;one held as the ball fell is not a press
							(and (= act +act_cleared) (> act_for +party_skip) (setq skipped :t))
							(cond
								((= key +sc_space) (switch-worlds))
								;the panel's places by number, the left one 1
								((<= +sc_1 key +sc_9) (if (< (defq at (- key +sc_1)) (length had_powers)) (use-power (elem-get had_powers at))))
								((= key +sc_z) (setq seen_want +seen_near seen_held +seen_close))))
						(. *window* :event msg))
					((= type +ev_type_key_up)
						(if (defq at (find (getf msg +ev_msg_key_scode) held)) (setq held (erase held at (inc at))))
						(. *window* :event msg))
					((and on_view level (= type +ev_type_wheel))
						(defq turns (getf msg +ev_msg_wheel_y))
						;none of it for a sweep to the side; held, it is of the look
						;taken then, and not kept
						(when (/= turns 0)
							(defq to (if running seen_want seen_held) step (if (> turns 0) (recip +seen_step) +seen_step))
							(times (min 8 (abs turns)) (setq to (* to step)))
							(setq to (max (if running +seen_least +seen_close) (min (whole-seen) to)))
							(if running (setq seen_want to) (setq seen_held to))))
					((and on_view (= type +ev_type_mouse))
						;a press of the right the other world, and of the left on the
						;ball or the sign of two ways; on the glass help, while it is
						;held; on the panel a use of what is there; anywhere else uses
						;nothing, and only ends the look at a new level
						(defq buttons (getf msg +ev_msg_mouse_buttons) mx (getf msg +ev_msg_mouse_rx) my (getf msg +ev_msg_mouse_ry))
						(and (= pressed 0) (/= buttons 0)
							(setq buttons (case buttons (2 +button_middle) (3 +button_right) (:t +button_left))))
						(cond
							((= buttons 0) (setq glass_held :nil))
							((or (/= pressed 0) (not level)))
							((bits? buttons +button_right) (switch-worlds))
							((defq power (slot-at mx my)) (use-power power))
							((badge-at? :nil mx my) (look-over) (setq glass_held :t))
							((or (and (badge-at? :t mx my) (switch-shown)) (ball-at? mx my)) (switch-worlds))
							((bits? buttons +button_left) (look-over)))
						(setq pressed buttons)
						(. *window* :event msg))
					((. *window* :event msg))))
			(:t ;the timer, a frame a tick, if the last frame is not still out
				(defq start (pii-time))
				(next-frame)
				(defq took (- (pii-time) start))
				(frame-tick took +pace ladder (elem-get select +select_timer))
				(if (hold-up?) (setq frames 0 since (pii-time)))
				(when (>= (- (defq now (pii-time)) since) 1000000)
					(defq rate (/ (* frames 1000000) (- now since)))
					(and (< (* frame_took rate) +rate_lisp) (. ladder :fit rate) (detail-set))
					(if level (. *status* :set_text (status-text rate)))
					(setq frames 0 since now)
					(. jobs :refresh +patience_level)
					(. ways :refresh +patience_way)))))
	(config-save)
	(happen-end)
	(. music :stop)
	(. jobs :close)
	(. ways :close)
	(. render :close)
	(setq service :nil)
	(. *window* :close))
