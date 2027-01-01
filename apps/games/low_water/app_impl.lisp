(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/collections/tree.inc")
(import "lib/math/matrix.inc")
(import "lib/math/view.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/app_view.inc")
(import "lib/gpu/lights.inc")
(import "lib/gpu/detail.inc")
(import "lib/gui/escape.inc")
(import "lib/consts/scodes.inc")
(import "lib/consts/buttons.inc")
(import "lib/consts/numbers.inc")
(import "./fetch.inc")
(import "./bake.inc")
(import "./walk.inc")
(import "./score.inc")

;Low Water, a sector of Anthony Green's game of that name, walked. Not a
;port of it: its map, its words and its music are fetched the first time
;from his project, fetch.inc, the map read as text, source.inc, and laid
;out, plan.inc; what is seen of it is baked by a child, bake.inc, and it is
;walked on lib/physics, walk.inc.
;
;The mouse dragged over the picture looks about, W A S D and the arrows
;walk, and E or a click works a control that is near: the one that opens
;the gate, and the hatch beyond it, which starts the sector again.

(enums +event +event_size
	(enum gpu prev music next))

;the timer is last, what is first in the list is what is read first; the
;render's own mailboxes are read before it
(enums +select 0
	(enum main tip fetch_task fetch_reply bake_task bake_reply timer))

;the frame's sizes, the min and max buttons
(defq +sizes ''((640 360) (960 540) (1280 720)) +small ''(640 360))

(defq +vertex (cat *app_root* "sector_vertex.shader") +lit (cat *app_root* "sector_lit.shader")
	;the sector there is, by its name in the game
	+sector "FILTER HALL"
	;how much of the frame is seen up and down at a distance of 1, how near
	;and far; how fast one walks and turns, a second, how much a pixel the
	;mouse is dragged turns, and how far up or down one may look
	+spread_y 0.7d +near 0.06d +far 120d +pace 3.4d +turn 1.9d
	+drag_turn 0.005d +pitch_most 1.4d
	;how near a control is worked, how far the mouse may go between press and
	;let go for a click, and how far up the gate goes and how fast
	+reach 2.6d +click_slop 4 +gate_up 2.85d +gate_speed 0.9d
	;how far a lamp reaches, and how high over a tile it is looked for from
	+lamp_reach 11d +lamp_looks 0.5d
	;a theme's look: the damp, how thick it is, the light with no lamp, the
	;concrete, the paint, and the colour of its lamps
	+looks ''((0.010d 0.022d 0.026d 0.040d 0.120d 0.145d 0.155d 0.40d 0.42d 0.42d 0.24d 0.30d 0.24d 3.6d 4.0d 3.8d)
		(0.008d 0.024d 0.024d 0.040d 0.095d 0.145d 0.145d 0.38d 0.42d 0.41d 0.16d 0.27d 0.25d 3.4d 4.3d 3.9d)
		(0.026d 0.016d 0.010d 0.044d 0.150d 0.120d 0.100d 0.42d 0.38d 0.34d 0.32d 0.20d 0.13d 4.7d 3.6d 2.5d))
	;how long a fetch and a bake may take before they are given out again
	+fetch_patience (* 300 +second) +bake_patience (* 60 +second)
	select :nil id :t render :nil frames 0 since (pii-time) given 0 due (pii-time) frame_took 0
	frame_last (pii-time) began (pii-time) held (list)
	want +small size +small shown :nil zoom 1
	;the farms, while each has work, and why the last fetch kept nothing
	fetcher :nil baker :nil why :nil
	;the sector, laid out, walked and baked, and the lamps of each block
	sector :nil plan :nil walk :nil blocks (list) lamps (list)
	;how one looks, where the eye is, where the gate's door is, and if it is
	;opened; where the mouse was last and was pressed
	yaw 0d pitch 0d eye (doubles 0d 0d 0d) door 0d opened :nil
	drag :nil pressed :nil
	score (Score) music_on :t
	*config* :nil +config_version 100 *config_file* (cat (get :home *env*) "low_water.tre"))

(ui-window *window* (:resizable :nil)
	(ui-title-bar *title* "Low Water" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags (bit-mask +flow_flag_right +flow_flag_fillh))
		;what draws it, the nodes, a strip each, or the GPU
		(. (ui-radio-bar *gpu* ("CPU" "GPU") (:font :font_body)) :connect +event_gpu)
		(ui-tool-bar *sound* (:paper :paper_toolbar2)
			(ui-buttons (+sym_media_play) +event_music)))
	(ui-app-view +small))

(defun near-tile? (tile)
	; (near-tile? (column row)) -> :t | :nil
	;is one near enough to work what is on a tile
	(bind '(x z) (apply plan-at tile))
	(bind '(px pz) (walk-place walk))
	(defq dx (- x px) dz (- z pz))
	(< (sqrt (+ (* dx dx) (* dz dz))) +reach))

(defun use-what ()
	; (use-what) -> :nil | :panel | :exit | :terminal
	;what is near enough to work: the control, once, the hatch once the gate
	;is open, or the terminal, for its log
	(enum-bind +plan plan panel exit terminal)
	(cond
		((and (not opened) (near-tile? panel)) :panel)
		((and opened (near-tile? exit)) :exit)
		((and terminal (near-tile? terminal)) :terminal)))

(defun lamps-set ()
	; (lamps-set)
	;the lamps each block is lit by, as (lamps-vals) gives them to a shader:
	;the nearest of those seen from any of its tiles, so none shines through
	;a wall, nor the gate till it is open
	(defq look (elem-get +looks (min (elem-get sector +sector_theme) (dec (length +looks))))
		tone (apply (const doubles) (slice look 13 16))
		all (map (# (list (plan-lamp-at plan %0) +lamp_reach tone)) (elem-get plan +plan_lamps)))
	(setq lamps (map (lambda ((tiles lo hi &ignore))
			(lamps-vals (filter (lambda ((lamp_at & &))
					(some (lambda ((column row))
							(bind '(x z) (plan-at column row))
							(walk-sees? walk lamp_at (doubles x (+ (plan-floor plan column row) +lamp_looks) z)))
						tiles))
				all) (nums-scale (nums-add lo hi) 0.5d)))
		blocks)))

(defun sector-start ()
	; (sector-start)
	;the sector from its start, its gate shut, facing into the room
	(setq walk (walk-make plan) opened :nil door 0d pitch 0d)
	(bind '(dx dz) (plan-wall plan (elem-get plan +plan_start)))
	(setq yaw (atan2 (neg dx) dz) eye (walk-step walk 0d 0d 0d))
	(lamps-set))

(defun use ()
	; (use)
	;what is near is worked
	(when walk
		(case (use-what)
			(:panel (setq opened :t) (walk-open walk) (lamps-set))
			(:exit (sector-start)))))

(defun move (dt)
	; (move dt)
	;one turned and walked as the keys held say, and the gate's door on up
	(defq on-held (lambda (a b) (if (apply app-held? a) (if (apply app-held? b) 0d 1d) (if (apply app-held? b) -1d 0d)))
		ahead (on-held (list +sc_w +sc_up) (list +sc_s +sc_down)) across (on-held (list +sc_d) (list +sc_a)))
	(setq yaw (+ yaw (* (on-held (list +sc_right) (list +sc_left)) +turn dt)))
	(defq far (sqrt (+ (* ahead ahead) (* across across))) pace (if (> far 0d) (/ +pace far) 0d)
		cy (cos yaw) sy (sin yaw))
	(setq eye (walk-step walk (* pace (+ (* ahead sy) (* across cy))) (* pace (- (* across sy) (* ahead cy))) dt)
		door (if opened (min +gate_up (+ door (* +gate_speed dt))) 0d)))

(defun draw-frame ()
	; (draw-frame)
	;the blocks that are in view, each with its lamps, and the gate's door
	;where it is; yaw 0 looks along minus z, and turns to the right
	(bind '(dt seconds) (app-frame-clock :t))
	(move dt)
	(defq cy (cos yaw) sy (sin yaw) cp (cos pitch) sp (sin pitch) spread_x (apply view-spread (cat (list +spread_y) size))
		forward (doubles (* cp sy) sp (neg (* cp cy))) right (doubles cy 0d sy) up (vec-cross-3d right forward)
		view (view-matrix (view-lens spread_x +spread_y +near +far) (view-look right up forward) eye)
		sides (view-sides forward right up spread_x +spread_y)
		look (elem-get +looks (min (elem-get sector +sector_theme) (dec (length +looks))))
		three (lambda (at) (apply (const doubles) (slice look at (+ at 3))))
		pvals (list (list 'eye eye) (list 'haze (three 0)) (list 'damp (elem-get look 3)) (list 'round_light (three 4))
			(list 'concrete (three 7)) (list 'paint (three 10)) (list 'clock seconds))
		lifted (doubles 0d door 0d) still (list (list 'lens view) (list 'shift (const (doubles 0d 0d 0d)))))
	(. render :frame (reduce! (lambda (draws (& lo hi &ignore) lit_by)
			(defq gate (= (!) 0))
			(if (view-box? sides eye lo (if gate (nums-add hi lifted) hi))
				(push draws (list (!) (if gate (list (list 'lens view) (list 'shift lifted)) still) (cat pvals lit_by))))
			draws)
		(list blocks lamps) (list)))
	(++ frames))

(defun next-frame ()
	; (next-frame)
	;the next frame, once there is a sector and the app's name has been up
	(defq now (pii-time))
	(unless (or (. render :busy) (empty? blocks) (hold-on? (const (lambda () '("" 0)))))
		(if shown (app-canvas-show))
		(app-canvas-new)
		(setq given (pii-time))
		(draw-frame)
		(setq frame_took (- (pii-time) now))))

(defun fetch-start (file)
	; (fetch-start file)
	;a file fetched by a child
	(setq why :nil fetcher (Jobs (cat *app_root* "fetch_child.lisp")
		(elem-get select +select_fetch_task) (elem-get select +select_fetch_reply) 1))
	(. fetcher :add (list (fetch-job file))))

(defun sector-load ()
	; (sector-load)
	;the sector read and laid out, and a child set to bake it, if its text has
	;been fetched, else that fetched first
	(cond
		((fetch-kept? +fetch_game)
			(setq sector (source-find (source-sectors (load (fetch-path +fetch_game))) +sector) plan (plan-make sector)
				baker (Jobs (cat *app_root* "bake_child.lisp")
					(elem-get select +select_bake_task) (elem-get select +select_bake_reply) 1))
			(. baker :add (list (cat (str-alloc +bake_ask_size) +sector))))
		(:t (fetch-start +fetch_game)
			(hold-say "Anthony Green's maps" "fetching"))))

(defun music-load ()
	; (music-load)
	;the music, if it has been fetched, else it is, as the game goes on
	(if (fetch-kept? +fetch_music)
		(.-> score (:load (fetch-path +fetch_music)) (:play music_on))
		(fetch-start +fetch_music)))

(defun fetch-done (msg)
	; (fetch-done msg)
	;a file kept, or why not: the maps, and the sector is made of them, or the
	;music, and it plays
	(when (and fetcher (. fetcher :answered msg))
		(setq fetcher (jobs-end fetcher select +select_fetch_task +select_fetch_reply))
		(if (eql (setq why (slice msg +fetch_told_why -1)) "") (setq why :nil))
		(cond
			((not why) (if plan (music-load) (sector-load)))
			((not plan) (hold-show :nil)))))

(defun bake-done (msg)
	; (bake-done msg)
	;the sector's blocks given to the render, and the sector begun; its music
	;then seen to
	(when (and baker (. baker :answered msg))
		(setq baker (jobs-end baker select +select_bake_task +select_bake_reply)
			blocks (tree-load (string-stream (slice msg +bake_told_blocks -1))))
		(each (# (. render :mesh (!) (elem-get %0 +block_verts))) blocks)
		(sector-start)
		(music-load)))

(defun mouse (msg)
	; (mouse msg)
	;a drag looks about, a click works what is near
	(defq x (getf msg +ev_msg_mouse_rx) y (getf msg +ev_msg_mouse_ry) down (/= (getf msg +ev_msg_mouse_buttons) 0))
	(cond
		((and down drag)
			(bind '(dx dy) drag)
			(setq yaw (+ yaw (* (n2d (- x dx)) +drag_turn))
				pitch (max (neg +pitch_most) (min +pitch_most (- pitch (* (n2d (- y dy)) +drag_turn))))
				drag (list x y)))
		(down (setq drag (list x y) pressed (list x y)))
		(:t (and pressed (<= (+ (abs (- x (first pressed))) (abs (- y (second pressed)))) +click_slop)
				(if (and why (not plan)) (sector-load) (use)))
			(setq drag :nil pressed :nil))))

(defun music-show ()
	; (music-show)
	;the music's button, a pause while it is on
	(defq button (first (. *sound* :children)))
	(. button :set_text (num-to-utf8 (if music_on +sym_media_pause +sym_media_play)))
	(def button :tip_text (if music_on "music off" "music on"))
	(. button :dirty_all))

(defun status-text (rate)
	; (status-text rate) -> str
	;what is to be done, or what is near says, and how it goes
	(cond
		((and why (not plan)) (cat "maps not fetched: " why ", click to try again"))
		((not plan) "fetching Anthony Green's maps ...")
		((empty? blocks) "making the sector ...")
		((cat (elem-get sector +sector_label) ": " (case (use-what)
				(:panel (cat "E  " (elem-get sector +sector_prompt)))
				(:exit "E  LEAVE, AND START AGAIN")
				(:terminal (defq says (elem-get sector +sector_log))
					(if (empty? says) "" (elem-get says (% (/ (pii-time) (const (* 4 +second))) (length says)))))
				(:t (elem-get sector (if opened +sector_approach +sector_objective))))
			", " (str rate) " frames a second, " (. render :how)
			(cond (fetcher ", fetching the music") (why (cat ", no music: " why)) (""))))))

(defun config-save ()
	; (config-save)
	(config-keep *config_file* (scatter *config* :gpu (eql (. render :mode) :gpu) :music music_on :zoom zoom :spot (hold-spot))))

(defun main ()
	;one of it on this system, ./app.lisp: what is sent to it is not read
	(defq service (mail-declare (mail-mbox) "@LowWater" "Low Water 2.0"))
	(setq *config* (config-kept *config_file* +config_version
		(scatter (Emap) :version +config_version :gpu :t :music :t :zoom zoom :spot :nil)))
	(hold-open "Low Water" "By Anthony Green, Paul Hammant, Chris and Claude" +sizes (. *config* :find :zoom) (. *config* :find :spot))
	(setq select (task-mboxes +select_size) render (Render-tris *canvas* +vertex +lit) music_on (. *config* :find :music))
	(def render :clear +argb_black)
	(unless (. *config* :find :gpu) (. render :mode :cpu))
	(. *gpu* :set_selected (if (eql (. render :mode) :gpu) 1 0))
	(def *window* :tip_mbox (elem-get select +select_tip))
	(music-show)
	(hold-ready '())
	(sector-load)
	(mail-timeout (elem-get select +select_timer) +app_timer_rate 0)
	(while id
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx)
				;a frame that took a tick or more drives the next
				(if (app-frame-due? frame_took 1) (next-frame)))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_fetch_task) (if fetcher (. fetcher :launched msg)))
			((= idx +select_fetch_reply) (fetch-done msg))
			((= idx +select_bake_task) (if baker (. baker :launched msg)))
			((= idx +select_bake_reply) (bake-done msg))
			((= idx +select_main)
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close) (setq id :nil))
					((= id +event_gpu)
						(. render :mode (if (= (. *gpu* :get_selected) 1) :gpu :cpu))
						(. *gpu* :set_selected (if (eql (. render :mode) :gpu) 1 0)))
					((= id +event_music)
						(setq music_on (not music_on))
						(. score :play music_on)
						(music-show))
					((app-common id +sizes))
					((app-key? msg) (if (eql (app-key-held msg) +sc_e) (use)))
					((app-on-view? msg +ev_type_mouse) (if (or walk why) (mouse msg)) (. *window* :event msg))
					((. *window* :event msg))))
			(:t ;the timer, a frame a tick if the last is drawn
				(mail-timeout (elem-get select +select_timer) +app_timer_rate 0)
				(next-frame)
				(. render :tick)
				(if fetcher (. fetcher :refresh +fetch_patience))
				(if baker (. baker :refresh +bake_patience))
				(when (defq rate (app-frame-rate (hold-up?)))
					(. score :feed)
					(. *status* :set_text (status-text rate))))))
	(config-save)
	(. score :close)
	(if fetcher (. fetcher :close))
	(if baker (. baker :close))
	(. render :close)
	(setq service :nil)
	(. *window* :close))
