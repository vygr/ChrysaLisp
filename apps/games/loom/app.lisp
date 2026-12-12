(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/math/matrix.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/consts/scodes.inc")
(import "lib/consts/numbers.inc")
(import "./bake.inc")
(import "./fetch.inc")
(import "./walk.inc")
(import "./movers.inc")
(import "./sounds.inc")
(import "./hunt.inc")
(import "./weapons.inc")
(import "apps/media/jukebox/music.inc")

;Loom, the levels of a game of its kind, read from its WAD and drawn by
;our own engine, the GPU through shaders of our own language, or the
;nodes of this machine where there is none, (Render-tris) of
;lib/gpu/render_farm.inc. Not a port of the game: its files are read,
;apps/games/loom/wad.inc, each level baked, bake.inc, into the one mesh of
;its walls, floors and ceilings and an atlas of its pictures, and drawn
;as the game had them, each pixel an index of the palette, darker as it
;is further off, level_lit.shader.
;
;The levels are Freedoom's, freedoom.github.io, under its BSD licence:
;freedoom1.wad and freedoom2.wad, fetched the first time by a child,
;fetch_child.lisp, and kept under downloads/freedoom/. A WAD of the
;user's own put there is read too.
;
;Walked, or flown through: the mouse dragged over the picture looks
;about, the left button clicked fires, its wheel goes back and forward
;and to the side looks that way, and the keys move, W A S D or the
;arrows, and flying R up and F down; the space fires too. E or the right
;button uses what is in front: a door, a switch. Walking is a world of
;lib/physics, walk.inc: the player bounced off the lines in its way, on
;the floor under it.

(enums +event +event_user
	(enum prev next wad mode gpu song_prev music song_next pause step))

;the timer is last, what is first in the list is what is read first; the
;music's three, apps/media/jukebox/music.inc
(enums +select 0
	(enum main tip task reply music music_song music_tick timer))

;the frame's two sizes, the min and max buttons
(defq +small ''(640 480) +large ''(1024 768))

(defq +timer_rate (/ 1000000 60) +second (n2d 1000000)
	+vertex (cat *app_root* "level_vertex.shader") +lit (cat *app_root* "level_lit.shader")
	sprite_files (list (cat *app_root* "sprite_vertex.shader") +lit)
	;the meshes: the square a thing is drawn on, a level's, a new number
	;each level from the first, and of its sectors that move, a new number
	;each time they do
	+mesh_sprite 0 +mesh_level 1 +mesh_moving 1000000 +mesh_sky 2000000
	;the sky's box round the eye, so far each way from it, inside the far
	;plane at its corners, and the eye at its middle
	+sky_box (n2d 9000) +sky_eye (doubles +double_0 +double_0 +double_0)
	;the frame's width at a distance of 1, the game's view of 90 degrees
	;across, how near and far it sees
	+spread_x +double_1 +near +double_4 +far (n2d 16384)
	;how high the eye is over the floor, how fast it goes and turns, a
	;second, how far a turn of the wheel takes it, and a turn of it to the
	;side turns it, and how much a pixel the mouse is dragged turns it, how
	;far up or down it may look
	+eye_high (n2d 41) +speed (n2d 480) +climb (n2d 320) +turn (n2d 2.2)
	+wheel_step (n2d 64) +wheel_turn (n2d 0.05) +drag_turn (n2d 0.005) +pitch_most (n2d 1.4)
	;the degrees of a half turn, and a sector's light made 0 to 1
	+half_turn (n2d 180) +light_scale (/ +double_1 (n2d 255))
	;the floats of a vertex of a level, bake.inc, three a triangle
	+vertex_floats (* 3 15)
	;how long the child that fetches is given, a fetch of 24MB
	+fetch_patience 300000000
	select :nil id :t render :nil frames 0 since (pii-time) given 0 moved (pii-time)
	;the game's seconds, which a pause holds still, whether it is paused,
	;whether a step of it is wanted, and a step, a tic of the game's
	clock +double_0 paused :nil stepping :nil +tic (/ +double_1 (n2d 35))
	;the WADs there are and which, its levels and which, and what of it
	;is baked: the mesh's number, a new one each level, the atlas and the
	;palette's maps as pictures, and the atlas's size
	wads (list) wad_at 0 wad :nil levels (list) level_at 0 baked :nil
	mesh_id :nil moving_id :nil moving_verts (doubles) movers :nil sky_id :nil
	atlas_picture :nil palette_picture :nil atlas_size :nil sky_top +double_0 sky_bottom +double_0 tris 0
	;the WAD's sounds, sounds.inc, and the middle of each sector, x y of the
	;map, where its sounds are heard from
	sounds :nil middles (list)
	;the things of the level, each its spot, how lit, the rotations of
	;each of its frames, the way it faces, whether it is taken by walking
	;over it, the rotations of the frames it falls by, if it moves, and
	;when it was shot, the seconds of (seconds-now), or :nil; those not
	;taken, and all of them, by their number; the turn of a rotation, how
	;near it is taken, and how many frames a second its frames go round
	;and it falls by
	things (list) all_things (list) +rotation (/ +double_pi +double_4) +rotation_half (/ +double_pi +double_8)
	+take_near (n2d 32) +take_high (n2d 64) +frame_rate (n2d 4) +fall_rate (n2d 8)
	;how far a shot goes, and how far the mouse may go between its
	;button's press and let go for a click, not a drag, and the press
	+shot_far (n2d 4096) +click_slop 4 pressed :nil firing :nil mouse_held (list)
	;how far across the way the eye faces a thing may be and be aimed at,
	;the width of one that moves, and up or down how much of how far, the
	;game's 100 over its lens of 160
	+aim_wide (n2d 20) +aim_slope (n2d 0.625)
	;the hunt of the level, hunt.inc; how far one that moves sees and hears
	;the player, how often those asleep look, when they look next, where
	;the middle of one is over its feet, its frames a second walking, the
	;part of its aim the last frame of it shows; the player's weapons, its
	;ammo and its health, weapons.inc, and whether it has died
	hunt :nil +wake_sight (n2d 2048) +look_share 16 look_turn 0
	;the level's sectors as a noise goes between them, (hunt-links), and
	;the numbers of the things that wake only by seeing the player
	noise_links (list) deaf (Fset 31)
	+thing_middle (n2d 40) +walk_rate (n2d 6) +aim_last (n2d 0.2)
	weapons (weapons-make) died :nil +thousand (n2d 1000)
	;the powers the player has, each to when, of the game's seconds, the
	;map's as long as the level; how much likelier one that moves hits a
	;player half invisible; and the floors that hurt, by their sector's
	;special, how much, every 32 of the game's tics, when next
	powers (Fmap 7) +forever (n2d 1000000) +invis_aim +double_1/4
	;the level a line has ended this one for, :exit or :secret, gone to
	;after the frame; when a crusher next hurts, and how much, 10 every
	;4 of the game's tics as the game had it
	attacks_of (list) exiting :nil crush_next +double_0 +crush_hurt 10 +crush_every (/ +double_4 (n2d 35))
	;the sectors the player has been in, the automap's, whether it shows,
	;its canvas, and how many of its pixels a unit of the map is, how wide
	;its lines, its back and the colours of its lines: of one side, a step,
	;a ceiling's height, one only the computer map shows, and the player
	visited (Fset 101) mapping :nil *automap* :nil +map_scale (n2d 0.4) +map_line (n2d 0.8)
	+map_back 0xff000000 +map_walls 0xffff3030 +map_steps 0xffc08040 +map_ceilings 0xffffe040 +map_known 0xff909090
	+map_player 0xffffffff +map_secret 32
	+floor_hurts ''((5 10) (7 5) (16 20) (4 20) (11 20)) +floor_every (/ (n2d 32) (n2d 35)) floor_next +double_0
	;how long ago a thing fell that fell before the game was gone on with
	+long_ago (n2d 1000)
	;the kind of thing a teleport sends the player to
	+teleport_thing 14 +teleport_touch (n2d 24)
	;the gun: when it last fired, the seconds of (seconds-now), its frames
	;of firing a second, how long its flash shows; and what a shot has
	;left, a puff or blood, each (spot keys when), and their frames a second
	;what flies, each (at velocity flight born), weapons.inc, how far in
	;front of the eye it starts, how long it flies at most, and how much a
	;burst hurts the player for each unit nearer than its reach
	flights (list) +flight_start (n2d 24) +flight_most (n2d 10) +burst_hurt +double_1/2
	;how far ahead of one that moves its missile starts, past its body
	+missile_start (n2d 32)
	shot_at :nil +gun_rate (n2d 12) +flash_for (n2d 0.1) marks (list) +mark_rate (n2d 10)
	;the gun is drawn as the game drew it on a screen 320 by 200, its
	;pixels taller than wide, in front of the eye, nearer than any wall;
	;the middle of that screen across and down, its height over the
	;screen's top, and its full light
	+gun_screen (n2d 160) +gun_middle (n2d 100) +gun_tall (n2d 1.2) +gun_near (/ (n2d 8) (n2d 160)) +gun_top 32
	+gun_lit +double_1 +gun_right (doubles +double_1 +double_0 +double_0) +gun_eye (doubles +double_0 +double_0 +double_0)
	;the status bar a little nearer than the gun, so in front of it, the
	;bar and the weapons' box behind what is on them, as one at the same
	;depth is not drawn over another; the keys picked up, and the way the
	;face looks and till when
	;the game's view of 168 rows over its bar of 32, its middle 84 of 200:
	;how far over and under its middle the frame reaches, of its half
	+view_above (n2d 0.84) +view_below (n2d 1.16)
	+hud_screen (n2d 150) +hud_bar (n2d 150.2) +hud_box (n2d 150.1) keys_had (list) face_look 0 face_until +double_0
	;the keys, the cards and the skulls, by their sprites, in the order of
	;the status bar's pictures of them
	+hud_keys ''("BKEY" "YKEY" "RKEY" "BSKU" "YSKU" "RSKU") +key_colours ''(:blue :yellow :red)
	;the eye, where it is in the world, the way it faces round, from the
	;map's x round to its y, and how far up it looks
	eye (doubles +double_0 +double_0 +double_0) yaw +double_0 pitch +double_0
	;the farm of one that fetches the WADs, while it does, and why the
	;last fetch kept none
	jobs :nil fetch_why :nil
	;walking or flying, and the walk, walk.inc, of the level
	mode :walk walk :nil +walk_speed (n2d 350) +step_most +double_1/20
	;the keys held, where a drag of the mouse was last, and how far the
	;wheel has the eye go yet, forward or back
	held (list) drag :nil nudge +double_0
	;the size wanted, the size of the canvas drawn on, and the canvas still
	;on show till a frame of a new one is whole
	want +small size +small shown :nil
	*config* :nil +config_version 100 +config_file (cat (get :home *env*) "loom.tre")
	;the choices of the toolbar's and the window's kept as each is made
	kept_events (list +event_max +event_min +event_prev +event_next +event_gpu +event_mode +event_wad +event_music)
	;the user's Jukebox favourites played behind it, and whether they are
	music :nil music_on :t)

(defun make-canvas (size)
	; (make-canvas size) -> canvas
	;only ever shown, every frame of it the render's, so it has no pixmap
	(bind '(w h) size)
	(.-> (Canvas w h 1 +canvas_flag_free)
		(:set_flags +view_flag_opaque +view_flag_opaque)))

(ui-window *window* (:resizable :nil)
	(ui-title-bar *title* "Loom" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-tool-bar *levels* ()
			(ui-buttons (+sym_media_start +sym_media_end) +event_prev))
		(ui-tool-bar *wads* (:paper :paper_toolbar2)
			(ui-buttons (+sym_load) +event_wad))
		(. (ui-radio-bar *mode* ("Walk" "Fly") (:font :font_body)) :connect +event_mode)
		;what draws it, the nodes, a strip each, or the GPU
		(. (ui-radio-bar *gpu* ("CPU" "GPU") (:paper :paper_toolbar2 :font :font_body)) :connect +event_gpu)
		;the music, the song before, play or pause, the song after; and the
		;game's time, paused or going, and a step of it, paused: each a grid
		;of one row, its buttons as wide as its widest, so one whose symbol
		;changes fits each and nothing moves
		(ui-grid *music* (:grid_height 1 :paper :paper_toolbar :font :font_symbol)
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_song_prev))
		(ui-grid *time* (:grid_height 1 :paper :paper_toolbar2 :font :font_symbol)
			(ui-buttons (+sym_pause +sym_step) +event_pause))
		(ui-label *status* (:text "..." :font :font_body)))
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first +small) :min_height (second +small))
		(ui-element *canvas* (make-canvas +small))))

(ui-tool-tips *levels* '("level before" "level after"))
(ui-tool-tips *wads* '("next WAD, or fetch Freedoom"))
(ui-tool-tips *music* '("song before" "play the music" "song after"))
(ui-tool-tips *time* '("pause the game" "step the game"))

(defun picture-of (w h pixels)
	; (picture-of w h pixels) -> canvas
	;a picture of pixels, 4 bytes each, in shared memory if the host has
	;it, so the nodes that draw a strip each all read the one copy
	(defq canvas (ifn (canvas-shared w h 1) (Canvas w h 1)) pixmap (getf canvas +canvas_pixmap 0))
	(ifn (defq block (pixmap-buf pixmap))
		(pixmap-read pixmap (string-stream pixels) 32)
		(buf-set block 0 (length pixels) pixels))
	(. canvas :swap +swap_write))

(defun walk-start ()
	; (walk-start) -> walk
	;the level walked from where the eye is, what has been shot not in the
	;way
	(defq out (walk-make (. baked :find :level) (. baked :find :leaf_sectors) (. baked :find :moving)
		(. baked :find :things) (first eye) (neg (third eye))))
	(each (lambda ((spot & & & & & fell & hunter &ignore))
			(cond
				(fell (walk-gone out (!)))
				;one awake moving again from where it is
				(hunter (walk-wake out (!) (first spot) (neg (third spot)))
					(def (first hunter) :walk out))))
		all_things)
	out)

(defun teleport-to (tag)
	; (teleport-to tag) -> :nil | (x y angle)
	;where a teleport sends to: the place of the first thing of the
	;teleport's kind in a sector of its tag, and its way
	(bind '(things sectors bsp) (gather (. baked :find :level) :things :sectors :bsp))
	(defq leaf_sectors (. baked :find :leaf_sectors))
	(some! (lambda ()
			(defq at (* (!) 5) x (n2d (elem-get things at)) y (n2d (elem-get things (inc at))))
			(and (= (elem-get things (+ at 3)) +teleport_thing)
				(= (last (elem-get sectors (elem-get leaf_sectors (bsp-leaf bsp x y)))) tag)
				(list x y (elem-get things (+ at 2)))))
		'() :nil 0 (/ (length things) 5)))

(defun teleport (tag)
	; (teleport tag)
	;the player sent where a teleport says, (teleport-to), facing its way,
	;heard there, and the fog where it is; nowhere, if there is none
	(when (defq to (teleport-to tag))
		(bind '(x y angle) to)
		(setq eye (walk-place walk x y) yaw (/ (* (n2d angle) +double_pi) +half_turn))
		(push marks (list (doubles x (- (second eye) +eye_high) (neg y)) (. baked :find :fog) (seconds-now)))
		(sounds-play sounds :teleport x y x y yaw)))

(defun far-of (a b)
	; (far-of a b) -> double
	(sqrt (nums-dot (defq d (nums-sub b a)) d)))

(defun wake (thing at)
	; (wake thing at)
	;a thing that moves, of all_things at its number, awake and hunting,
	;what it does as it hunts with it, (hunt-attack), heard from where it is
	(bind '(spot & & angle &ignore) thing)
	(elem-set thing 8 (cat (hunt-wake hunt walk at spot (doubles (cos angle) +double_0 (neg (sin angle))))
		(list (if (< at (length attacks_of)) (elem-get attacks_of at)))))
	(sounds-play sounds :wake (first spot) (neg (third spot)) (first eye) (neg (third eye)) yaw))

(defun power? (kind)
	; (power? kind) -> :t | :nil
	;the player has a power now
	(> (ifn (. powers :find kind) +double_0) clock))

(defun power-list ()
	; (power-list) -> ((kind seconds) ...)
	;the powers the player has, each the whole seconds left of it, -1 for
	;as long as the level, as (tree-save) keeps them
	(defq out (list))
	(. powers :each (lambda (kind until)
		(if (> until clock) (push out (list kind (if (>= until +forever) -1 (n2i (- until clock))))))))
	out)

(defun frame-pvals (at &optional plain)
	; (frame-pvals at [plain]) -> ((name val) ...)
	;the pixel shader's inputs, the eye at a place, the player's powers but
	;if plain, the status bar's
	(list (list 'atlas_size atlas_size) (list 'eye at) (list 'time clock) (list 'sky_top sky_top)
		(list 'sky_bottom sky_bottom)
		(list 'amp (if (and (not plain) (power? :lightamp)) +double_1 +double_0))
		(list 'invul (if (and (not plain) (power? :invuln)) +double_1 +double_0))))

(defun automap-line (out ax ay bx by)
	; (automap-line out ax ay bx by)
	;a line of the automap, pixels, a thin quad of it put in out
	(defq dx (- bx ax) dy (- by ay) len (sqrt (+ (* dx dx) (* dy dy))))
	(when (> len +double_0)
		(defq nx (* (/ (neg dy) len) +map_line) ny (* (/ dx len) +map_line))
		(push out (path (n2q (+ ax nx)) (n2q (+ ay ny)) (n2q (+ bx nx)) (n2q (+ by ny))
			(n2q (- bx nx)) (n2q (- by ny)) (n2q (- ax nx)) (n2q (- ay ny))))))

(defun automap-canvas (w h)
	; (automap-canvas w h) -> canvas
	;the automap's canvas, w by h, in front of the view: made again, and put
	;in front again, if the view is another size, as a new canvas of the
	;view, made at a new size, goes in front of the old
	(unless (and *automap* (eql (. *automap* :get_size) (list w h)))
		(if *automap* (. *automap* :sub))
		(setq *automap* (.-> (Canvas w h 1) (:set_canvas_flags +canvas_flag_antialias)))
		(. *backdrop* :add_front *automap*)
		(. *automap* :change 0 0 w h))
	*automap*)

(defun automap-draw ()
	; (automap-draw)
	;the automap over the view, north up, the player in the middle of the
	;view: the lines of each sector the player has been in, of one side or
	;flagged secret red, a step brown, a ceiling's height yellow; with the
	;computer map every other line grey; and the player an arrow its way
	(bind '(w h) size)
	(setq h (/ (* h 168) 200))
	(bind '(lines sides sectors corners) (gather (. baked :find :level) :lines :sides :sectors :corners))
	(defq c (automap-canvas w h) cx (n2d (/ w 2)) cy (n2d (/ h 2)) px (first eye) py (neg (third eye))
		full (power? :map) walls (list) steps (list) ceilings (list) known (list) far (n2d (+ w h)))
	(each! (lambda ()
			(defq at (* (!) 7) v1 (* 2 (elem-get lines at)) v2 (* 2 (elem-get lines (inc at)))
				flags (elem-get lines (+ at 2)) right (elem-get lines (+ at 5)) left (elem-get lines (+ at 6))
				ax (+ cx (* (- (elem-get corners v1) px) +map_scale)) ay (- cy (* (- (elem-get corners (inc v1)) py) +map_scale))
				bx (+ cx (* (- (elem-get corners v2) px) +map_scale)) by (- cy (* (- (elem-get corners (inc v2)) py) +map_scale)))
			;only what is on the view, or near it
			(unless (or (and (< ax (neg far)) (< bx (neg far))) (and (> ax far) (> bx far))
					(and (< ay (neg far)) (< by (neg far))) (and (> ay far) (> by far)))
				(defq fs (if (< right (length sides)) (last (elem-get sides right)))
					bs (if (< left (length sides)) (last (elem-get sides left)))
					seen (or (and fs (. visited :find fs)) (and bs (. visited :find bs))))
				(cond
					((and seen (or (not fs) (not bs) (/= 0 (logand flags +map_secret))))
						(automap-line walls ax ay bx by))
					(seen
						(bind '(ff fc &ignore) (elem-get sectors fs))
						(bind '(bf bc &ignore) (elem-get sectors bs))
						(cond
							((/= ff bf) (automap-line steps ax ay bx by))
							((/= fc bc) (automap-line ceilings ax ay bx by))))
					(full (automap-line known ax ay bx by)))))
		'() 0 (/ (length lines) 7))
	(. c :fill 0)
	(. c :set_color +map_back)
	(. c :fbox 0 0 w h)
	(each (lambda (paths colour)
			(when (nempty? paths)
				(. c :set_color colour)
				(. c :fpoly 0.0 0.0 +winding_none_zero paths)))
		(list known ceilings steps walls) (list +map_known +map_ceilings +map_steps +map_walls))
	;the player, an arrow its way
	(defq fx (cos yaw) fy (neg (sin yaw)) tip +double_10 back +double_6)
	(. c :set_color +map_player)
	(. c :fpoly 0.0 0.0 +winding_none_zero (list (path
		(n2q (+ cx (* fx tip))) (n2q (+ cy (* fy tip)))
		(n2q (- cx (* fx back) (* fy back))) (n2q (+ (- cy (* fy back)) (* fx back)))
		(n2q (+ (- cx (* fx back)) (* fy back))) (n2q (- cy (* fy back) (* fx back))))))
	(. c :swap +swap_write))

(defun automap-show (show)
	; (automap-show show)
	;the automap shown in place of the view, black, as the game had it, a
	;canvas of the part over the status bar, (automap-canvas), or put away
	(setq mapping show)
	(cond
		(show (automap-draw))
		(*automap* (. *automap* :sub) (setq *automap* :nil))))

(defun hurt (n)
	; (hurt n)
	;the player shot, so much health less, heard; none left, dead, the
	;level begun again at the next step, (move)
	(unless (power? :invuln)
		(defq left (weapons-hurt weapons n))
		(sounds-play sounds (if (> left 0) :pain :death) (first eye) (neg (third eye)) (first eye) (neg (third eye)) yaw)
		(if (<= left 0) (setq died :t))))

(defun hunting (dt)
	; (hunting dt)
	;those that move: one awake hunts, (hunt-step), its place and the way
	;it faces from it, its route asked again tries a door in front of it,
	;its shot heard and the player hurt; one asleep looks for the player,
	;and wakes seeing it: a share of them a frame, in turn, so the casts of
	;sight are spread over the frames, each looking every +look_share
	(defq now (seconds-now) player (walk-at walk) level (. baked :find :level))
	(setq look_turn (% (inc look_turn) +look_share))
	(each (lambda (thing)
			(bind '(spot & & & & & fell moves hunter &ignore) thing)
			(cond
				((or fell (empty? moves)))
				(hunter
					(when (defq at (walk-at walk (!)))
						;a teleport it crossed, from its last place to this, takes it
						(when (defq tag (movers-monster-walk level (first spot) (neg (third spot)) (first at) (neg (third at)) +teleport_touch))
							(when (defq to (teleport-to tag))
								(bind '(tx ty &ignore) to)
								(walk-run-place walk (!) tx ty)
								(setq at (walk-at walk (!)))
								(push marks (list (doubles tx (- (second at) +thing_middle) (neg ty)) (. baked :find :fog) now))
								(sounds-play sounds :teleport tx ty (first eye) (neg (third eye)) yaw)))
						(setq spot (doubles (first at) (- (second at) +thing_middle) (third at)))
						(elem-set thing 0 spot)
						(bind '(angle event) (hunt-step walk hunter (!) at spot now dt player
							(if (power? :invis) +invis_aim +double_1)))
						(elem-set thing 3 angle)
						(cond
							((eql event :route)
								(movers-use movers level (first at) (neg (third at)) (cos angle) (sin angle) '(1)))
							((num? event)
								(sounds-play sounds (if (defq attack (last hunter)) (elem-get attack 4) :shot)
									(first at) (neg (third at)) (first eye) (neg (third eye)) yaw)
								(if (> event 0) (hurt event)))
							((eql (first event) :melee)
								(bind '(& harm sound) event)
								(sounds-play sounds sound (first at) (neg (third at)) (first eye) (neg (third eye)) yaw)
								(hurt harm))
							((eql (first event) :missile)
								(bind '(& kind sound) event)
								(when (defq flight (hunt-missile kind))
									(sounds-play sounds sound (first at) (neg (third at)) (first eye) (neg (third eye)) yaw)
									(defq d (nums-sub player at) way (nums-scale d (recip (max (sqrt (nums-dot d d)) +double_1))))
									(push flights (list (nums-add at (nums-scale way +missile_start))
										(nums-scale way (n2d (elem-get flight 3))) flight now :monster)))))))
				((and (= (% (!) +look_share) look_turn)
						(hunt-sees? walk (doubles (first spot) (+ (second spot) +thing_middle) (third spot)) player +wake_sight))
					(wake thing (!)))))
		all_things))

(defun seconds-now ()
	; (seconds-now) -> double
	;the game's seconds, the time of the frames, (draw-frame)
	clock)

(defun time-show ()
	; (time-show)
	;the pause button a play while paused, to go on
	(defq button (first (. *time* :children)))
	(. button :set_text (num-to-utf8 (if paused +sym_play +sym_pause)))
	(def button :tip_text (if paused "play the game" "pause the game")))

(defun aim ()
	; (aim) -> :nil | doubles
	;the way of length 1 to the middle of the nearest thing that moves the
	;shot would pass, as the game aimed for its player: one in front, no
	;further across from the way the eye faces round than it is wide, up
	;or down no more than +aim_slope of how far, seen from the eye; :nil
	;if there is none
	(defq cy (cos yaw) sy (sin yaw) best :nil near +shot_far)
	(each (lambda ((spot & & & & falls fell &ignore))
			(when (and (nempty? falls) (not fell))
				(defq mid (doubles (first spot) (+ (second spot) +thing_middle) (third spot))
					d (nums-sub mid eye) ahead (- (* (first d) cy) (* (third d) sy))
					across (abs (+ (* (first d) sy) (* (third d) cy))))
				(and (> ahead +double_0) (< ahead near) (< across +aim_wide)
					(< (abs (second d)) (* ahead +aim_slope))
					(walk-sees walk eye mid)
					(setq best mid near ahead))))
		all_things)
	(if best (nums-scale (defq d (nums-sub best eye)) (recip (sqrt (nums-dot d d))))))

(defun topple (at now)
	; (topple at now)
	;a thing that moves, of all_things at its number, hit: it falls, heard
	;from where it is, and is in the way no longer, and what it drops lies
	;where it fell, to be picked up; nothing if it cannot fall, or has
	(defq thing (elem-get all_things at))
	(when (and (nempty? (elem-get thing 5)) (not (elem-get thing 6)))
		(elem-set thing 6 now)
		(walk-gone walk at)
		(when (defq drop (elem-get thing 9))
			(defq dropped (list (cat (first thing)) (second thing)
				(list (. (. baked :find :frames) :find (cat drop "A"))) (elem-get thing 3) drop '() :nil '() :nil :nil))
			(push things dropped)
			(push all_things dropped))
		(sounds-play sounds :fall (first (first thing)) (neg (third (first thing))) (first eye) (neg (third eye)) yaw)))

(defun burst (at flight thing now)
	; (burst at flight thing now)
	;what flies bursting at a place of the world, having hit a thing by its
	;number, or :nil: its frames there, its sound, the thing hit falling,
	;and in reach of its burst each thing that moves seen from it falling
	;too, and the player hurt the nearer the more, but for the BFG's
	(bind '(kind & bursts & reach sound) flight)
	(push marks (list at bursts now))
	(sounds-play sounds sound (first at) (neg (third at)) (first eye) (neg (third eye)) yaw)
	(if thing (topple thing now))
	(when (> reach 0)
		(defq far (n2d reach))
		(each (lambda ((spot & & & & falls fell &ignore))
				(when (and (nempty? falls) (not fell))
					(defq mid (doubles (first spot) (+ (second spot) +thing_middle) (third spot)))
					(and (< (far-of mid at) far) (walk-sees walk at mid) (topple (!) now))))
			all_things)
		(and (nql kind :bfg) (< (defq near (far-of at eye)) far) (walk-sees walk at eye)
			(hurt (n2i (* (- far near) +burst_hurt))))))

(defun missile-burst (at flight hit now)
	; (missile-burst at flight hit now)
	;what one that moves fired bursting at a place of the world: its frames
	;and sound there, the player hurt if hit, as much as it takes, and in
	;reach of a burst the nearer the more; those that move it passes
	(bind '(kind & bursts & reach sound least most) flight)
	(push marks (list at bursts now))
	(sounds-play sounds sound (first at) (neg (third at)) (first eye) (neg (third eye)) yaw)
	(if hit (hurt (+ least (random (inc (- most least))))))
	(and (> reach 0) (< (defq near (far-of at eye)) (defq far (n2d reach))) (walk-sees walk at eye)
		(hurt (n2i (* (- far near) +burst_hurt)))))

(defun flying (dt)
	; (flying dt)
	;each thing flying on by its velocity for a time: what it meets first on
	;the way, a wall or a thing, or the floor or the ceiling under or over
	;where it would be, it bursts at, (burst); one flying longer than
	;+flight_most is gone
	(defq now (seconds-now) level (. baked :find :level) sectors (. level :find :sectors) bsp (. level :find :bsp)
		leaf_sectors (. baked :find :leaf_sectors))
	(setq flights (filter (lambda (flight)
			(bind '(at v kind born &optional owner) flight)
			(defq speed (sqrt (nums-dot v v)) step (* speed dt) way (nums-scale v (recip speed))
				to (nums-add at (nums-scale v dt))
				sector (elem-get sectors (elem-get leaf_sectors (bsp-leaf bsp (first to) (neg (third to))))))
			(cond
				((> (- now born) +flight_most) :nil)
				;one that moves fired it: walls and the player, past the others
				((and owner (defq hit (walk-missile walk at way step)))
					(missile-burst (nums-add at (nums-scale way (- (second hit) +double_2))) kind (eql (first hit) :player) now)
					:nil)
				((and (not owner) (defq hit (walk-shot walk at way step)))
					(burst (nums-add at (nums-scale way (- (second hit) +double_2))) kind (first hit) now)
					:nil)
				((or (< (second to) (n2d (first sector))) (> (second to) (n2d (second sector))))
					(if owner (missile-burst at kind :nil now) (burst at kind :nil now))
					:nil)
				(:t (elem-set flight 0 to) :t)))
		flights)))

(defun pellet (way spread reach now)
	; (pellet way spread reach now)
	;one pellet of a shot, its way turned round at random either way by as
	;much as spread, as far as reach: what it meets first, a puff there, or
	;blood, and a thing that moves falls, heard from where it is, and is in
	;the way no longer
	(defq turn (* spread (- (* +double_2 (/ (n2d (random 1000)) +thousand)) +double_1))
		ct (cos turn) st (sin turn)
		way (doubles (+ (* (first way) ct) (* (third way) st)) (second way) (- (* (third way) ct) (* (first way) st))))
	(when (defq hit (walk-shot walk eye way reach))
		(bind '(at along) hit)
		(defq spot (nums-add eye (nums-scale way (- along +double_2))))
		(push marks (list spot (. baked :find (if at :blood :puff)) now))
		(if at (topple at now))))

(defun fire ()
	; (fire)
	;a shot of the weapon held, heard, if it may fire again yet and has the
	;ammo: at what (aim) finds, the way the game aimed, else the way the eye
	;looks, its pellets, (pellet), or what it fires that flies, from just in
	;front of the eye, (flying)
	(bind '(& & & & sound gap pellets spread reach & & kind &ignore) (weapons-of (first weapons)))
	(defq now (seconds-now))
	(when (and (or (not shot_at) (>= (- now shot_at) (/ (n2d gap) +thousand))) (weapons-spend weapons))
		(defq ex (first eye) ey (neg (third eye)) cy (cos yaw) sy (sin yaw) cp (cos pitch)
			way (if walk (aim)))
		(unless way (setq way (doubles (* cp cy) (sin pitch) (neg (* cp sy)))))
		(setq shot_at now)
		(sounds-play sounds sound ex ey ex ey yaw)
		;a line of a shot its way sets going, a shot not of what flies
		(when (and walk (not kind))
			(defq flat (sqrt (+ (* (first way) (first way)) (* (third way) (third way)))))
			(if (> flat +double_0)
				(movers-shoot movers (. baked :find :level) ex ey (/ (first way) flat) (/ (neg (third way)) flat) (n2d reach))))
		(when walk
			(if kind
				(push flights (list (nums-add eye (nums-scale way +flight_start))
					(nums-scale way (n2d (elem-get (defq flight (weapons-flight kind)) 3))) flight now))
				(times pellets (pellet way (/ (n2d spread) +thousand) (n2d reach) now)))))
	;those asleep it reaches hear it, and wake: the sectors the noise goes
	;to from the player's, (hunt-noise), the deaf not
	(when walk
		(defq level (. baked :find :level) bsp (. level :find :bsp) leaf_sectors (. baked :find :leaf_sectors)
			heard (hunt-noise level noise_links (elem-get leaf_sectors (bsp-leaf bsp (first eye) (neg (third eye))))))
		(each (lambda (thing)
				(bind '(spot & & & & & fell moves hunter &ignore) thing)
				(and (not fell) (not hunter) (nempty? moves) (not (. deaf :find (!)))
					(. heard :find (elem-get leaf_sectors (bsp-leaf bsp (first spot) (neg (third spot)))))
					(wake thing (!))))
			all_things)))

(defun gun-picture (out key lit)
	; (gun-picture out key lit)
	;a frame of the gun's pictures as an instance of the square, where the
	;game put it on its screen of 320 by 200: its left at 1 less its left
	;offset, its top at +gun_top less its top offset, the middle of the
	;screen 0 0, the gun's own units its pixels, (draw-frame) making them
	;the screen's
	(when (defq pic (first (. (. baked :find :frames) :find key)))
		(bind '(left top w h &ignore) (map (const n2i) pic))
		(push out (doubles (- (n2d (- 1 left)) +gun_screen) (- +gun_middle (n2d (- +gun_top top))) (neg +gun_screen))
			(doubles +double_0 +double_0 (third pic) (elem-get pic 3)) (slice pic 4 8) lit (last pic))))

(defun hud-picture (out name x y &optional far)
	; (hud-picture out name x y [far])
	;a picture of the status bar as an instance of the square, at x y of the
	;game's screen of 320 by 200, less its offsets, as the game drew it, at
	;full light, so far in front of the eye, +hud_screen if not said
	(when (defq pic (. (. baked :find :hud) :find name))
		(bind '(left top &ignore) (map (const n2i) pic))
		(push out (doubles (- (n2d (- x left)) +gun_screen) (- +gun_middle (n2d (- y top))) (neg (ifn far +hud_screen)))
			(doubles +double_0 +double_0 (third pic) (elem-get pic 3)) (slice pic 4 8) +gun_lit +double_0)))

(defun hud-number (out font n right y &optional digits)
	; (hud-number out font n right y [digits])
	;a number of a font of digits, "STTNUM" or "STYSNUM", its right at
	;right, no more than digits of it, 3 if not said
	(defq s (str (max 0 n)) s (slice s (max 0 (- (length s) (ifn digits 3))) -1)
		w (n2i (third (. (. baked :find :hud) :find (cat font "0")))) x (- right (* w (length s))))
	(each (lambda (c) (hud-picture out (cat font c) (+ x (* w (!))) y)) s))

(defun hud-seen (seconds)
	; (hud-seen seconds) -> floats
	;the status bar, as the game laid it out: the held weapon's ammo, the
	;health and its percent, the weapons had of 2 to 7, yellow, and not,
	;grey, the face, hurt as the health is low and looking round now and
	;then, the armour, the keys had, and each ammo and its most
	(defq out (doubles) health (weapons-stock weapons :health)
		ammo (elem-get (weapons-of (first weapons)) 9))
	(hud-picture out "STBAR" 0 168 +hud_bar)
	(if ammo (hud-number out "STTNUM" (weapons-stock weapons ammo) 44 171))
	(hud-number out "STTNUM" health 90 171)
	(hud-picture out "STTPRCNT" 90 171)
	(hud-picture out "STARMS" 104 168 +hud_box)
	(each! (lambda ()
			(hud-picture out (cat (if (nempty? (weapons-of-key weapons (+ (!) 2))) "STYSNUM" "STGNUM") (str (+ (!) 2)))
				(+ 111 (* (% (!) 3) 12)) (+ 172 (* (/ (!) 3) 10))))
		'() 0 6)
	(when (>= seconds face_until)
		(setq face_look (random 3) face_until (+ seconds +double_1 (/ (n2d (random 1000)) +thousand))))
	(hud-picture out (if (> health 0) (cat "STFST" (str (max 0 (min 4 (/ (* (- 100 health) 5) 101)))) (str face_look)) "STFDEAD0")
		143 168)
	(hud-number out "STTNUM" (weapons-stock weapons :armour) 221 171)
	(hud-picture out "STTPRCNT" 221 171)
	(each (lambda (k) (if (find k keys_had) (hud-picture out (cat "STKEYS" (str (!))) 239 (+ 171 (* 10 (% (!) 3))))))
		+hud_keys)
	(each (lambda (what y)
			(hud-number out "STYSNUM" (weapons-stock weapons what) 288 y)
			(hud-number out "STYSNUM" (weapons-most weapons what) 314 y))
		'(:bullets :shells :rockets :cells) '(173 179 185 191))
	(nums-convert out (floats)))

(defun gun-seen (seconds)
	; (gun-seen seconds) -> floats
	;the gun, its frame now, its first or, just fired, those after it in
	;turn, and its flash for a moment as it fires, at full light, else in
	;the light of the sector the eye is in
	(bind '(& held flash &ignore) (weapons-of (first weapons)))
	(defq sprites (. baked :find :sprites) out (doubles) keys (. sprites :find held)
		since (if shot_at (- seconds shot_at) +shot_far)
		at (inc (n2i (* since +gun_rate)))
		lit (if (< since +flash_for) +gun_lit
			(* (n2d (elem-get (elem-get (. (. baked :find :level) :find :sectors)
				(elem-get (. baked :find :leaf_sectors) (bsp-leaf (. (. baked :find :level) :find :bsp) (first eye) (neg (third eye))))) 4))
				+light_scale)))
	;a WAD may lack a weapon's pictures, the super shotgun's not of the first
	(if keys (gun-picture out (elem-get keys (if (< at (length keys)) at 0)) lit))
	(and flash (< since +flash_for)
		(gun-picture out (elem-get (defq fk (. sprites :find flash)) (min (dec (length fk)) (n2i (* since +gun_rate)))) +gun_lit))
	(nums-convert out (floats)))

(defun sky-box ()
	; (sky-box) -> floats
	;a box round the eye, every face of it the sky, each way round: the
	;game had no top to its sky, it was what a column showed over what
	;was drawn, so here what nothing nearer covers is the sky, past the
	;sky's ceilings, over the walls round them, and above the far off
	(bind '(px py pw ph &optional pn) (. baked :find :sky_place))
	(defq out (doubles) h +sky_box
		corners (map (lambda ((x y z)) (doubles (* (n2d x) h) (* (n2d y) h) (* (n2d z) h)))
			'((-1 -1 -1) (1 -1 -1) (1 1 -1) (-1 1 -1) (-1 -1 1) (1 -1 1) (1 1 1) (-1 1 1))))
	(each (lambda ((a b c d))
			(each (lambda (i)
					(push out (elem-get corners i) (const (doubles +double_0 +double_0))
						(doubles (n2d px) (n2d py) (n2d pw) (n2d ph)) +double_1 +double_1
						(n2d (ifn pn 1)) +double_1 +double_0 +double_0))
				(list a b c a c d c b a d c a)))
		'((0 1 2 3) (4 5 6 7) (0 1 5 4) (3 2 6 7) (0 3 7 4) (1 2 6 5)))
	(nums-convert out (floats)))

(defun moving-mesh ()
	; (moving-mesh)
	;the mesh of the sectors that may move, as they are now, a new one
	(if moving_id (. render :unmesh moving_id))
	(setq moving_id (if moving_id (inc moving_id) +mesh_moving) moving_verts (bake-moving baked))
	(if (nempty? moving_verts) (. render :mesh moving_id (nums-convert moving_verts (floats)))))

(defun use-front ()
	; (use-front)
	;what is in front of the eye used, a door or a switch, a door of a key
	;if the key of its colour is held, a card or a skull
	(if baked (movers-use movers (. baked :find :level) (first eye) (neg (third eye)) (cos yaw) (sin yaw)
		:nil (map (# (elem-get +key_colours (% (find %0 +hud_keys) 3))) keys_had))))

(defun sector-middles ()
	; (sector-middles) -> ((x y) ...)
	;of each sector the middle of the middles of its cells
	(defq n (length (. (. baked :find :level) :find :sectors))
		xs (fill (doubles) n +double_0) ys (fill (doubles) n +double_0) counts (fill (nums) n 0))
	(each (lambda (cell s)
			(when (nempty? cell)
				(defq k (/ (length cell) 2) cx +double_0 cy +double_0)
				(each! (lambda () (setq cx (+ cx (elem-get cell (* (!) 2))) cy (+ cy (elem-get cell (inc (* (!) 2))))))
					'() 0 k)
				(elem-set xs s (+ (elem-get xs s) (/ cx (n2d k))))
				(elem-set ys s (+ (elem-get ys s) (/ cy (n2d k))))
				(elem-set counts s (inc (elem-get counts s)))))
		(. baked :find :cells) (. baked :find :leaf_sectors))
	(map (lambda (x y c) (if (> c 0) (list (/ x (n2d c)) (/ y (n2d c))) (list x y))) xs ys counts))

(defun take ()
	; (take)
	;the things the player walks over that are taken gone, with a sound
	(defq ex (first eye) ez (third eye) ey (- (second eye) +eye_high))
	(when (some (lambda ((spot & & & taken &ignore))
			(and taken (< (abs (- (first spot) ex)) +take_near) (< (abs (- (third spot) ez)) +take_near)
				(< (abs (- (second spot) ey)) +take_high))) things)
		(setq things (filter (lambda ((spot & & & taken &ignore))
				(cond
					((and taken (< (abs (- (first spot) ex)) +take_near) (< (abs (- (third spot) ez)) +take_near)
							(< (abs (- (second spot) ey)) +take_high))
						(if (find taken +hud_keys) (push keys_had taken))
						;a weapon, a power kept to when it ends, or the rest
						(defq got (weapons-pickup weapons taken))
						(sounds-play sounds (cond
								((eql got :weapon) :weapon)
								((list? got) (bind '(power seconds) got)
									(. powers :insert power (+ clock (if (= seconds 0) +forever (n2d seconds))))
									:power)
								(:taken))
							ex (neg ez) ex (neg ez) yaw)
						:nil)
					(:t)))
			things))))

(defun heard ()
	; (heard)
	;what the movers did, each sound from its sector's middle, a switch's
	;from the eye
	(defq ex (first eye) ey (neg (third eye)))
	(each (lambda ((what sector))
			(cond
				((find what '(:exit :secret)) (setq exiting what))
				((eql what :crush)
					(when (>= clock crush_next)
						(setq crush_next (+ clock +crush_every))
						(hurt +crush_hurt)))
				(:t (bind '(x y) (if sector (elem-get middles sector) (list ex ey)))
					(sounds-play sounds what x y ex ey yaw))))
		(movers-heard movers)))

(defun level-after (name how)
	; (level-after name how) -> str
	;the level after one by its name, as the game went on: ExMy to the
	;next of the episode, after 8 the next episode's first, a secret exit
	;to ExM9 and from 9 back to where the game went, M4, M6, M7 or M3 of
	;episodes 1 to 4; MAPxx to the next, a secret exit from 15 to 31 and
	;31 to 32, and from either back to 16
	(cond
		((and (= (length name) 4) (eql (first name) "E") (eql (third name) "M"))
			(defq e (str-to-num (second name)) m (str-to-num (elem-get name 3)))
			(cond
				((eql how :secret) (cat "E" (str e) "M9"))
				((= m 9) (cat "E" (str e) "M" (str (elem-get '(4 6 7 3) (dec (max 1 (min e 4)))))))
				((= m 8) (cat "E" (str (inc e)) "M1"))
				((cat "E" (str e) "M" (str (inc m))))))
		((starts-with "MAP" name)
			(defq m (str-to-num (slice name 3 -1)))
			(defq to (cond
				((and (eql how :secret) (= m 15)) 31)
				((and (eql how :secret) (= m 31)) 32)
				((find m '(31 32)) 16)
				((inc m))))
			(cat "MAP" (if (< to 10) "0" "") (str to)))
		(name)))

(defun level-next (how)
	; (level-next how) -> :t | :nil
	;the level a line ended this one for gone to, :exit or :secret, the
	;next in the WAD if that one is not in it; the weapons, ammo, health
	;and armour taken on, the keys and powers not, as the game had it
	(defq at (find (level-after (elem-get levels level_at) how) levels))
	(setq level_at (if at at (% (inc level_at) (length levels))) powers (Fmap 7))
	(level-load))

(defun level-load ()
	; (level-load)
	;the level that is wanted baked, its mesh and pictures given to the
	;render, the old let go of, and the eye where the player starts
	(defq name (elem-get levels level_at))
	(when (setq baked (bake-level wad name))
		(bind '(verts atlas colormap start) (gather baked :verts :atlas :colormap :start))
		(bind '(aw ah pixels) atlas)
		(if mesh_id (. render :unmesh mesh_id))
		(if sky_id (. render :unmesh sky_id))
		(setq sky_id (if (. baked :find :sky_place) (+ +mesh_sky (ifn mesh_id 0)) :nil))
		(if sky_id (. render :mesh sky_id (sky-box)))
		(setq mesh_id (if mesh_id (inc mesh_id) +mesh_level) tris (/ (length verts) +vertex_floats)
			atlas_picture (picture-of aw ah pixels) palette_picture (picture-of 256 34 colormap)
			atlas_size (doubles (n2d aw) (n2d ah)) sky_top (n2d (. baked :find :sky_top))
			sky_bottom (n2d (. baked :find :sky_bottom)))
		(. render :mesh mesh_id (nums-convert verts (floats)))
		(defq frames (. baked :find :frames))
		(setq things (map (lambda ((x y z light keys angle & taken falls moves gone &ignore))
				(list (doubles (n2d x) (n2d z) (neg (n2d y))) (* (n2d light) +light_scale)
					;one taken, by the name of its sprite, weapons.inc
					(map (# (. frames :find %0)) keys) (/ (* (n2d angle) +double_pi) +half_turn)
					(if taken (slice (first keys) 0 4))
					;one gone after its fall is nothing, its last
					(cat (map (# (. frames :find %0)) falls) (if gone '(:nil) '())) :nil
					(map (# (. frames :find %0)) moves) :nil
					;what it drops as it falls, weapons.inc
					(weapons-drop (slice (first keys) 0 4))))
			(. baked :find :things))
			all_things (cat things) keys_had (list) visited (Fset 101)
			;the computer map is the level's
			powers (progn (. powers :erase :map) powers)
			hunt (hunt-make (. baked :find :level) (. baked :find :cells) (. baked :find :leaf_sectors))
			noise_links (hunt-links (. baked :find :level)) deaf (Fset 31)
			;what each that moves does, by its sprite, (hunt-attack)
			attacks_of (map (lambda ((& & & & keys &ignore)) (hunt-attack (slice (first keys) 0 4))) (. baked :find :things)))
		(each (lambda ((& & & & & & & & & & & of_deaf)) (if of_deaf (. deaf :insert (!)))) (. baked :find :things))
		(bind '(x y z angle) start)
		(setq eye (doubles (n2d x) (+ (n2d z) +eye_high) (neg (n2d y)))
			yaw (/ (* (n2d angle) +double_pi) +half_turn) pitch +double_0
			walk (walk-start) movers (movers-make) middles (sector-middles))
		(moving-mesh)
		(. *title* :set_text (cat "Loom " name))
		(. *window* :layout)))

(defun wad-load ()
	; (wad-load)
	;the WAD that is wanted opened, and its first level
	(when (and (nempty? wads) (setq wad (wad-open (elem-get wads wad_at))))
		(if sounds (sounds-close sounds))
		(defq name (elem-get wads wad_at))
		(setq levels (wad-levels wad) level_at 0
			sounds (sounds-make wad (slice name (ifn (rfind "/" name) 0) -5)))
		(if (nempty? levels) (level-load))))

(defun wads-found ()
	; (wads-found) -> (path ...)
	;the WADs kept, Freedoom's first
	(bind '(names kinds) (dir-list +loom_wad_folder))
	(defq out (list))
	(each (lambda (name kind)
			(and (eql kind "f") (ends-with ".wad" (to-lower name)) (push out (cat +loom_wad_folder name))))
		names kinds)
	(sort out (const cmp)))

(defun move (dt)
	; (move dt)
	;the eye moved by the keys held, along the way it faces, to its side,
	;up and down, and turned by the arrows to the sides; dead, the level
	;begun again first, at full health
	(when died
		(setq died :nil weapons (weapons-make) flights (list) powers (Fmap 7))
		(level-load))
	(defq fx (cos yaw) fy (sin yaw) go +double_0 side +double_0 rise +double_0 spin +double_0)
	(each (lambda (key)
			(cond
				((or (= key +sc_w) (= key +sc_up)) (setq go (+ go +double_1)))
				((or (= key +sc_s) (= key +sc_down)) (setq go (- go +double_1)))
				((= key +sc_a) (setq side (- side +double_1)))
				((= key +sc_d) (setq side (+ side +double_1)))
				((= key +sc_left) (setq spin (+ spin +double_1)))
				((= key +sc_right) (setq spin (- spin +double_1)))
				((and (= key +sc_r) (eql mode :fly)) (setq rise (+ rise +double_1)))
				((and (= key +sc_f) (eql mode :fly)) (setq rise (- rise +double_1)))))
		held)
	(setq yaw (+ yaw (* spin +turn dt)))
	;the wheel's way to go, at the pace of walking, a part of it a step
	(defq most (* +walk_speed dt) part (max (neg most) (min most nudge)))
	(setq nudge (- nudge part))
	(if (> dt +double_0) (setq go (+ go (/ part most))))
	;the keys and the wheel together no faster than walking, across too
	(defq len (sqrt (+ (* go go) (* side side))))
	(if (> len +double_1) (setq go (/ go len) side (/ side len)))
	;the map's x and y are the world's x and minus z
	(defq level (. baked :find :level) px (first eye) py (neg (third eye)))
	(if (eql mode :walk)
		(progn
			(setq eye (walk-step walk (* +walk_speed (+ (* go fx) (* side fy)))
				(* +walk_speed (- (* go fy) (* side fx))) dt))
			(if (defq tag (movers-walk movers level px py (first eye) (neg (third eye)))) (teleport tag))
			(take)
			;a floor that hurts, every so often, the player on it, unless suited
			(when (>= clock floor_next)
				(setq floor_next (+ clock +floor_every))
				(defq sector (elem-get (. level :find :sectors)
						(elem-get (. baked :find :leaf_sectors) (bsp-leaf (. level :find :bsp) (first eye) (neg (third eye)))))
					hurts (some (# (if (= (first %0) (elem-get sector 5)) (second %0))) +floor_hurts))
				(and hurts (not (power? :suit)) (<= (- (second eye) +eye_high) (+ (n2d (first sector)) +double_1))
					(hurt hurts)))
			;the space held, the weapon fires as often as it may
			(if (or firing (find +sc_space held)) (fire))
			(hunting dt))
		(defq step (* +speed dt))
		(setq eye (doubles (+ (first eye) (* step (+ (* go fx) (* side fy))))
			(+ (second eye) (* rise +climb dt))
			(- (third eye) (* step (- (* go fy) (* side fx)))))))
	;what moves moved on, the player under a door it is in, and if any
	;did, its mesh made again and its walls fixed again
	(when (nempty? (defq moved (movers-step movers level dt
			(elem-get (. baked :find :leaf_sectors) (bsp-leaf (. level :find :bsp) (first eye) (neg (third eye)))))))
		(moving-mesh)
		(walk-moved walk moved))
	;what flies, on
	(if walk (flying dt))
	(heard)
	(when exiting
		(defq how exiting)
		(setq exiting :nil)
		(level-next how)))

(defun things-seen (seconds)
	; (things-seen seconds) -> floats
	;each thing as an instance of the square: its spot, and the picture of
	;its frame now, of the rotation it is seen from, the way from the eye
	;to it against the way it faces, an eighth of a turn each, its front
	;the first
	(defq out (doubles) ex (first eye) ey (neg (third eye)) tick (n2i (* seconds +frame_rate))
		frames_of (. baked :find :frames))
	;what flies, its frames in turn, of the rotation it is seen from, the
	;way it flies, at full light
	(each (lambda ((at v (& flies &ignore) &ignore))
			(defq rots (. frames_of :find (elem-get flies (% tick (length flies))))
				rel (+ (- (atan2 (- (neg (third at)) ey) (- (first at) ex)) (atan2 (neg (third v)) (first v)))
					+double_pi +rotation_half)
				rot (% (+ (% (n2i (floor (/ rel +rotation))) 8) 8) 8)
				pic (ifn (elem-get rots (inc rot)) (first rots)))
			(if pic (push out at (slice pic 0 8) +gun_lit (last pic))))
		flights)
	;what shots have left, each its frames in turn, then gone, at full light
	(setq marks (filter (lambda ((spot keys when))
			(when (< (defq at (n2i (* (- seconds when) +mark_rate))) (length keys))
				(push out spot (slice (first (. frames_of :find (elem-get keys at))) 0 8) +gun_lit +double_0)))
		marks))
	(each (lambda ((spot light frames angle & falls fell moves hunter &ignore))
			;one shot is the frame it has fallen to, and lies on the last, or
			;is nothing; one awake aims by the frames after its first four, the
			;last for the end of its aim, else walks by its first four
			(when (defq rots (cond
					(fell (elem-get falls (min (dec (length falls)) (n2i (* (- seconds fell) +fall_rate)))))
					(hunter (bind '(& mode until &ignore) hunter)
						(defq n (length moves))
						(elem-get moves (if (eql mode :aim)
							(min (dec n) (if (< (- until seconds) +aim_last) 5 4))
							(% (n2i (* seconds +walk_rate)) (min 4 n)))))
					((elem-get frames (% tick (length frames))))))
				(defq rel (+ (- (atan2 (- (neg (third spot)) ey) (- (first spot) ex)) angle) +double_pi +rotation_half)
					rot (% (+ (% (n2i (floor (/ rel +rotation))) 8) 8) 8)
					pic (ifn (elem-get rots (inc rot)) (first rots)))
				(when pic
					(push out spot (slice pic 0 8) light (last pic)))))
		things)
	(nums-convert out (floats)))

(defun draw-frame ()
	; (draw-frame)
	;the level as the eye sees it: forward its way, round and up, right
	;and up of it, the lens of them and the frame's shape
	;the game's time on as the real goes, or still, paused, or a tic of
	;the game's, a step of it
	(defq now (pii-time) dt (cond
		(stepping (setq stepping :nil) +tic)
		(paused +double_0)
		((min +step_most (/ (n2d (- now moved)) +second)))))
	(setq moved now clock (+ clock dt))
	(if (> dt +double_0) (move dt))
	(defq cy (cos yaw) sy (sin yaw) cp (cos pitch) sp (sin pitch)
		forward (doubles (* cp cy) sp (neg (* cp sy)))
		right (doubles sy +double_0 cy)
		up (doubles (neg (* sp cy)) cp (* sp sy))
		look (cat right (const (doubles +double_0)) up (const (doubles +double_0))
			(nums-scale forward +double_-1) (const (doubles +double_0 +double_0 +double_0 +double_0 +double_1)))
		spread_y (/ (* +spread_x (n2d (second size))) (n2d (first size)))
		;the frustum's edges are at its near plane, the frame's at 1 times it;
		;the view's middle not the frame's but that of the part over the
		;status bar, as the game had it, so the bar hides only what is
		;under it, and the status bar's own lens the frame's
		lens (mat4x4-frustum (neg (* +spread_x +near)) (* +spread_x +near) (* spread_y +near +view_above)
			(neg (* spread_y +near +view_below)) +near +far)
		flat (mat4x4-frustum (neg (* +spread_x +near)) (* +spread_x +near) (* spread_y +near) (neg (* spread_y +near)) +near +far)
		view (mat4x4-mul lens (mat4x4-mul look (mat4x4-translate (neg (first eye)) (neg (second eye)) (neg (third eye))))))
	(defq seconds clock pvals (frame-pvals eye) pictures (list atlas_picture palette_picture))
	;the sector the player is in, been in, and the automap, if it shows
	(. visited :insert (elem-get (. baked :find :leaf_sectors)
		(bsp-leaf (. (. baked :find :level) :find :bsp) (first eye) (neg (third eye)))))
	(if mapping (automap-draw))
	(. render :frame (cat
		;the sky's box first, turned with the eye but never nearer
		(if sky_id
			(list (list sky_id (list (list 'lens (mat4x4-mul lens look)))
				(frame-pvals +sky_eye)
				pictures))
			'())
		(list (list mesh_id (list (list 'lens view)) pvals pictures))
		(if (nempty? moving_verts) (list (list moving_id (list (list 'lens view)) pvals pictures)) '())
		(if (or (nempty? things) (nempty? marks))
			(list (list (list +mesh_sprite (things-seen seconds))
				(list (list 'lens view) (list 'right right)) pvals pictures sprite_files :none))
			'())
		;the gun, in front of the eye wherever it looks: its units the
		;pixels of a screen 320 by 200, made the lens's, a pixel taller
		;than wide, and the eye, for how near, where it is
		;the status bar, nearer than the gun, its lens the frame's and as
		;much the wider, so its places are the game's on its screen
		(list (list (list +mesh_sprite (hud-seen seconds))
			(list (list 'lens (mat4x4-mul flat (const (mat4x4-scale (* +gun_near (/ +hud_screen +gun_screen))
					(* +gun_near +gun_tall (/ +hud_screen +gun_screen)) +gun_near))))
				(list 'right +gun_right))
			(frame-pvals +gun_eye :t)
			pictures sprite_files :none))
		(list (list (list +mesh_sprite (gun-seen seconds))
			(list (list 'lens (mat4x4-mul lens (mat4x4-scale +gun_near (* +gun_near +gun_tall) +gun_near)))
				(list 'right +gun_right))
			(frame-pvals +gun_eye)
			pictures sprite_files :none))))
	(++ frames))

(defun set-size (wanted)
	;the window the size of the frame wanted, now; the canvas of it is made
	;when the next frame is given, (new-canvas)
	(bind '(w h) wanted)
	(def *backdrop* :min_width w :min_height h :want_width w :want_height h)
	(bind '(x y) (. *window* :get_pos))
	(bind '(& wh) (. *window* :want_size))
	(bind '(x y ww wh) (view-fit x y (+ w (* 2 (+ (abs (get :border *window*)) (get :shadow *window*)))) wh))
	(. *window* :change_dirty x y ww wh)
	(. (ifn shown *canvas*) :change 0 0 w h)
	(. *window* :layout)
	(setq want wanted))

(defun new-canvas ()
	;a canvas of the size that is wanted, if that is not the size there is,
	;not put on show till a frame of it is whole, (show-canvas)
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

(defun next-frame ()
	;the next frame, if the last is whole and there is a level
	(unless (or (. render :busy) (not baked))
		(if shown (show-canvas))
		(new-canvas)
		(draw-frame)
		(setq given (pii-time))))

(defun music-show ()
	; (music-show)
	;the play button a pause while the music is on, to stop it, its tip
	;what it does
	(defq play (second (. *music* :children)) on (. music :title))
	(. play :set_text (num-to-utf8 (if on +sym_media_pause +sym_media_play)))
	(def play :tip_text (if on "pause the music" "play the music")))


(defun state-of ()
	; (state-of) -> :nil | state
	;the game as it is, to go on with: the level's name, where the eye is
	;and its turn and tilt, a thousandth of a radian, the weapon held, those
	;had and the stock, the keys held, the numbers of the things fallen,
	;taken, and awake with where each is, what fallen things dropped, each
	;(sprite x y z), and the heights of the sectors that move, each (sector
	;floor ceiling); whole numbers, as (tree-save) keeps them
	(when baked
		(defq count (length (. baked :find :things)) dead (list) taken (list) awake (list) drops (list)
			heights (list) stock (list))
		(each (lambda (thing)
				(bind '(spot & & & taken_by & fell & hunter &ignore) thing)
				(defq at (map (const n2i) spot))
				(cond
					((>= (!) count) (if (find thing things) (push drops (cat (list taken_by) at))))
					((not (find thing things)) (push taken (!)))
					(fell (push dead (!)))
					(hunter (push awake (cat (list (!)) at)))))
			all_things)
		(each (lambda ((floor ceiling &ignore) moves) (if (/= moves 0) (push heights (list (!) floor ceiling))))
			(. (. baked :find :level) :find :sectors) (. baked :find :moving))
		(. (third weapons) :each (lambda (what n) (push stock (list what n))))
		(list (elem-get levels level_at) (map (const n2i) eye) (n2i (* yaw +thousand)) (n2i (* pitch +thousand))
			(first weapons) (cat (second weapons)) stock (cat keys_had) dead taken awake drops heights
			(power-list))))

(defun state-restore (state)
	; (state-restore state)
	;the game as (state-of) kept it, if it is of the level there is: the
	;sectors that move at their heights, the eye, the weapons, the keys, the
	;things fallen lying, those taken gone, what was dropped, and the walk's
	;world made again of all that, those awake then awake where they were
	(bind '(name at turn tilt held had stock keys dead taken awake drops heights &optional kept) state)
	(when (and baked (eql name (elem-get levels level_at)))
		(defq sectors (. (. baked :find :level) :find :sectors) frames (. baked :find :frames)
			;a fresh player's stock, what was kept over it, a stock kept before
			;there was more to it whole
			store (third (weapons-make)))
		(each (lambda ((s floor ceiling))
				(defq sector (elem-get sectors s))
				(elem-set sector 0 floor)
				(elem-set sector 1 ceiling))
			heights)
		(moving-mesh)
		(each (lambda ((what n)) (. store :insert what n)) stock)
		(setq eye (apply (const doubles) (map (const n2d) at)) yaw (/ (n2d turn) +thousand) pitch (/ (n2d tilt) +thousand)
			weapons (list held (cat had) store) keys_had (cat keys) powers (Fmap 7))
		(each (lambda ((kind left)) (. powers :insert kind (if (< left 0) +forever (+ clock (n2d left)))))
			(ifn kept '()))
		(each (# (elem-set (elem-get all_things %0) 6 (- clock +long_ago))) dead)
		(setq things (filter (lambda (&ignore) (not (find (!) taken))) things))
		(each (lambda ((sprite x y z))
				(defq dropped (list (doubles (n2d x) (n2d y) (n2d z)) +double_1/2 (list (. frames :find (cat sprite "A")))
					+double_0 sprite '() :nil '() :nil :nil))
				(push things dropped)
				(push all_things dropped))
			drops)
		(setq walk (walk-start))
		(each (lambda ((i x y z))
				(elem-set (defq thing (elem-get all_things i)) 0 (doubles (n2d x) (n2d y) (n2d z)))
				(wake thing i))
			awake)))

(defun config-load ()
	; (config-load)
	;what was kept: the WAD and its level, by name, so a WAD put beside
	;them later is no matter; walking or flying, the GPU or the nodes, the
	;size of the window, and the game as it was, (state-of)
	(setq *config* (config-kept +config_file +config_version
		(scatter (Emap) :version +config_version :wad "" :level "" :mode :walk :gpu :t :music :t :large :nil
			:state :nil))))

(defun config-save ()
	; (config-save)
	(scatter *config* :wad (if (nempty? wads) (elem-get wads wad_at) "")
		:level (if (nempty? levels) (elem-get levels level_at) "")
		:mode mode :gpu (eql (. render :mode) :gpu) :music music_on :large (eql want +large)
		:state (state-of))
	(config-keep +config_file *config*))

(defun config-find (items key)
	; (config-find items key) -> index
	;where what was kept under key is in items, the first if it is not
	(ifn (and (str? (defq kept (. *config* :find key))) (find kept items)) 0))

(defun mouse (msg)
	; (mouse msg)
	;the mouse over the picture: the left button held fires, as often as
	;the weapon may, as the space does; the right dragged turns the eye,
	;round by across and up by down, and clicked, let go where it was
	;pressed, uses what is in front. A press says its button by its
	;number, 1 the left, 2 the middle, 3 the right; a move says those held
	;as bits, 1, 2 and 4; a letting go says none, whichever it was, so
	;those still held are known again at the next move. All come to the
	;picture pressed on, wherever the mouse goes, till let go
	(defq x (getf msg +ev_msg_mouse_rx) y (getf msg +ev_msg_mouse_ry)
		buttons (getf msg +ev_msg_mouse_buttons))
	(cond
		((= (getf msg +ev_msg_mouse_count) 0)
			;a move: the left held fires, the right held turns the eye
			(setq firing (bits? buttons 1)
				mouse_held (filter (# (bits? buttons (<< 1 (dec %0)))) '(1 2 3)))
			(cond
				((not (bits? buttons 4)) (setq drag :nil))
				(drag
					(bind '(dx dy) drag)
					(setq yaw (- yaw (* (n2d (- x dx)) +drag_turn))
						pitch (max (neg +pitch_most) (min +pitch_most (- pitch (* (n2d (- y dy)) +drag_turn))))
						drag (list x y)))
				((setq drag (list x y)))))
		((= buttons 0)
			;let go: a use, if the right was the one held and was let go
			;where it was pressed
			(and pressed (= (length mouse_held) 1) (= (first mouse_held) 3)
				(<= (+ (abs (- x (first pressed))) (abs (- y (second pressed)))) +click_slop)
				(use-front))
			(setq drag :nil pressed :nil firing :nil mouse_held (list)))
		(:t ;a press, of its button
			(unless (find buttons mouse_held) (push mouse_held buttons))
			(cond
				((= buttons 1) (setq firing :t) (fire))
				((= buttons 3) (setq drag (list x y) pressed (list x y)))))))

(defun fetch-start ()
	; (fetch-start)
	;Freedoom fetched by a child, unless it is being
	(unless jobs
		(setq jobs (Jobs (cat *app_root* "fetch_child.lisp")
				(elem-get select +select_task) (elem-get select +select_reply) 1)
			fetch_why :nil)
		(. jobs :add (list (cat (str-alloc +loom_fetch_size) +loom_freedoom)))))

(defun fetch-done (msg)
	; (fetch-done msg)
	;the child's answer: the WADs kept are found, and the first opened, or
	;why none was kept
	(when (and jobs (. jobs :answered msg))
		(setq jobs (jobs-end jobs select +select_task +select_reply))
		(if (= (getf msg +loom_fetched_count) 0)
			(setq fetch_why (slice msg +loom_fetched_why -1))
			(setq wads (wads-found) wad_at 0)
			(wad-load))))

(defun main ()
	(setq select (task-mboxes +select_size)
		render (Render-tris *canvas* +vertex +lit))
	(def render :clear +argb_black)
	;the square of a thing, two triangles of its corners
	(. render :mesh +mesh_sprite (floats +float_0 +float_1 +float_1 +float_1 +float_1 +float_0
		+float_0 +float_1 +float_1 +float_0 +float_0 +float_0) (first sprite_files))
	(config-load)
	(setq mode (if (eql (. *config* :find :mode) :fly) :fly :walk))
	(unless (. *config* :find :gpu) (. render :mode :cpu))
	(setq wads (wads-found) wad_at (config-find wads :wad))
	(if (empty? wads) (fetch-start) (wad-load))
	(when (and wad (> (defq at (config-find levels :level)) 0))
		(setq level_at at)
		(level-load))
	(if (. *config* :find :large) (set-size +large))
	;the game as it was left, if it was of this level
	(if (defq state (. *config* :find :state)) (state-restore state))
	(. *mode* :set_selected (if (eql mode :walk) 0 1))
	(. *gpu* :set_selected (if (eql (. render :mode) :gpu) 1 0))
	(time-show)
	(setq music (Music select +select_music) music_on (. *config* :find :music))
	(if music_on (. music :start))
	(music-show)
	(.-> *canvas* (:fill +argb_black) (:swap +swap_write))
	(def *window* :tip_mbox (elem-get select +select_tip))
	(. *window* :open)
	(mail-timeout (elem-get select +select_timer) +timer_rate 0)
	(while id
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx)
				;a frame that took a tick or more drives the next
				(and (not (. render :busy)) (>= (- (pii-time) given) +timer_rate) (next-frame)))
			((= idx +select_tip) (. *window* :tip msg))
			((. music :mail idx msg))
			((= idx +select_task) (if jobs (. jobs :launched msg)))
			((= idx +select_reply) (fetch-done msg))
			((= idx +select_main)
				;each choice of the toolbar's and the window's kept as it is
				;made, (config-save), as well as at the close
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close)
						(setq id :nil))
					((= id +event_max) (set-size +large))
					((= id +event_min) (set-size +small))
					((= id +event_prev)
						(when (nempty? levels)
							(setq level_at (% (+ level_at (dec (length levels))) (length levels)))
							(level-load)))
					((= id +event_next)
						(when (nempty? levels)
							(setq level_at (% (inc level_at) (length levels)))
							(level-load)))
					((= id +event_gpu)
						(. render :mode (if (= (. *gpu* :get_selected) 1) :gpu :cpu))
						(. *gpu* :set_selected (if (eql (. render :mode) :gpu) 1 0)))
					((= id +event_mode)
						(setq mode (if (= (. *mode* :get_selected) 0) :walk :fly))
						(and (eql mode :walk) baked
							(setq walk (walk-start))))
					((= id +event_song_prev) (. music :move -1))
					((= id +event_song_next) (. music :move 1))
					((= id +event_pause)
						(setq paused (not paused))
						(time-show))
					((= id +event_step) (setq paused :t stepping :t) (time-show))
					((= id +event_music)
						(setq music_on (not (. music :title)))
						(if music_on (. music :start) (. music :stop))
						(music-show))
					((= id +event_wad)
						(cond
							((empty? wads) (fetch-start))
							(:t (setq wad_at (% (inc wad_at) (length wads)))
								(wad-load))))
					((= (defq type (getf msg +ev_msg_type)) +ev_type_key_down)
						(defq key (getf msg +ev_msg_key_scode))
						;each once a press, as a key held down comes again
						;and again: E uses, the space fires, Tab shows the
						;automap or puts it away, a number key chooses the
						;weapon of it, if had
						(unless (find key held)
							(if (= key +sc_e) (use-front))
							(if (= key +sc_space) (fire))
							(if (= key +sc_tab) (automap-show (not mapping)))
							(if (<= +sc_1 key +sc_9) (weapons-choose weapons (inc (- key +sc_1))))
							(push held key)))
					((= type +ev_type_key_up)
						(defq key (getf msg +ev_msg_key_scode))
						(if (defq at (find key held)) (setq held (erase held at (inc at)))))
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id)) (= type +ev_type_mouse))
						(mouse msg)
						(. *window* :event msg))
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id)) (= type +ev_type_wheel))
						;the wheel up goes back and down forward; no more than a
						;turn's way kept to go, so the eye stops soon after the
						;wheel does, and a turn the other way goes that way at once
						(defq way (* (n2d (neg (getf msg +ev_msg_wheel_y))) +wheel_step))
						(setq nudge (max (neg +wheel_step) (min +wheel_step
							(if (< (* way nudge) +double_0) way (+ nudge way))))
							;the wheel to the side looks that way, at once
							yaw (+ yaw (* (n2d (getf msg +ev_msg_wheel_x)) +wheel_turn))))
					((. *window* :event msg)))
				(if (find id kept_events)
					(config-save)))
			(:t ;the timer, a frame a tick if the last is drawn
				(mail-timeout (elem-get select +select_timer) +timer_rate 0)
				(next-frame)
				(. render :tick)
				(if jobs (. jobs :refresh +fetch_patience))
				(when (>= (- (defq now (pii-time)) since) 1000000)
					(. *status* :set_text (cond
						(jobs "fetching Freedoom ...")
						(fetch_why (cat "Freedoom not fetched: " fetch_why))
						((not baked) "no WAD: press the fetch button")
						((cat "health " (str (weapons-stock weapons :health)) ", "
							(elem-get (defq w (weapons-of (first weapons))) 3)
							(if (defq ammo (elem-get w 9)) (cat " " (str (weapons-stock weapons ammo))) "") ", "
							(str (/ (* frames 1000000) (- now since))) " frames a second, "
							(. render :how) ", " (elem-get levels level_at) ", " (str tris) " triangles"
							(if (defq song (. music :title)) (cat ", " song) "")))))
					(music-show)
					(setq frames 0 since now)))))
	(config-save)
	(. music :stop)
	(if jobs (. jobs :close))
	(if sounds (sounds-close sounds))
	(. render :close)
	(. *window* :close))
