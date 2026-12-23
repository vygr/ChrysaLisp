;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, a mission on foot through the machinery of a sea barrier in a
; storm, by Anthony Green, https://github.com/atgreen/low-water, ported
; from his Common Lisp, docs/apps/low_water.md.
;
; This is the window of it, and what is between the rest: keys and mouse to
; controls.inc, time to session.inc, a frame of it from picture.inc and
; pages.inc to the render, and what is heard to sound.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq *app_root* (path-to-file))

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/consts/numbers.inc")
(import "lib/files/config.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/app_view.inc")
(import "lib/gpu/detail.inc")
(import "./controls.inc")
(import "./picture.inc")
(import "./pages.inc")
(import "./sound.inc")
(import "./speaker.inc")
(import "./tracks.inc")
(import "service/audio/app.inc")

(enums +event +event_size
	(enum gpu))

(enums +select 0
	(enum main tip timer))

;the sizes of the picture, and which is the nodes', who draw it themselves
(defq +sizes ''((640 360) (960 540) (1280 720) (1600 900) (1920 1080)) +size_first 2 +size_nodes 0
	;how many times its own time the nodes are given for a frame
	+pace 2
	;the longest step, and the most a frame that was late is made up, in us
	+step_long 50000 +late_most 250000
	+low_file (cat (get :home *env*) "low_water.tre")
	;how much of a frame's size the scene is drawn at, by the rung of the
	;GPU's ladder, all of it at the top
	+scales ''(100 85 70 58 50))

(ui-window *window* (:resizable :nil)
	(ui-title-bar *title* "Low Water" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-radio-bar *gpu* ("CPU" "GPU") (:font :font_body)) :connect +event_gpu)
		(ui-label *status* (:text "..." :font :font_body)))
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first (elem-get +sizes +size_first))
			:min_height (second (elem-get +sizes +size_first)))
		(ui-element *canvas* (make-canvas (elem-get +sizes +size_first)))))

(ui-tool-tips *gpu* '("nodes draw" "GPU draws"))

(defq size (elem-get +sizes +size_first) want size shown :nil zoom +size_first given 0 due 0 render :nil select :nil
	s :nil fx (fx-make) hands (controls-make) ladder (Details 0 (dec (length +scales)))
	;the dressing there is and what it is of, and its mesh's number, a new one
	;each time
	dress :nil dressed :nil dress_mesh +mesh_dressing
	running :nil last 0 frames 0 since 0 drawn :t took 0
	;what is heard: the effects, the score, and its stream
	sounds :nil score :nil speaker :nil)

(defun dress-sector (g)
	; (dress-sector g)
	;the sector of a game dressed, if it is not the one that is: its fixed
	;boxes a mesh of their own, given to the render the once
	(defq now (list (get :mission g) (get :sector g)))
	(unless (eql now dressed)
		(. render :unmesh dress_mesh)
		(setq dressed now dress (apply dressing-make now) dress_mesh (inc dress_mesh))
		(. render :mesh dress_mesh (first dress) (first *box_files*))))

(defun progress-keep ()
	(config-keep +low_file (get :progress s))
	(def s :keep :nil))

(defun effects-loud ()
	(loud-of (. (get :progress s) :find :effects)))

(defun sound-frame (gone)
	; (sound-frame gone)
	;what is heard of the frame, so many us after the last: the menus'
	;sounds, what goes on in the game being played, and the score as
	;things now are
	(each (# (sound-play sounds %0 (effects-loud) +double_0)) (get :says s))
	(def s :says '())
	(sounds-keep sounds (if (playing? s) (shown-game s)) (effects-loud))
	(score-hear score (state-of sounds s (/ (n2d gone) (const (n2d 1000000)))))
	(speaker-feed speaker score gone))

(defun step (dt)
	; (step dt)
	;the session on by so many seconds, and what flies about in it
	(defq was (playing? s))
	(session-step s dt (controls-input hands dt))
	(unless (eql was (playing? s)) (controls-clear hands))
	(defq g (shown-game s))
	(dress-sector g)
	(fx-effects fx g)
	(if (fx-step fx g (if (eql (get :mode s) :paused) +double_0 dt) dress) (sound-play sounds :thunder (effects-loud) +double_0))
	;the last step of a game too
	(if was (sounds-play sounds g (effects-loud))))

(defun catch-up ()
	; (catch-up)
	;the session on by the time since it last was, in steps no longer than
	;it takes, so a slow machine has fewer frames and not a slower game
	(defq now (pii-time) gone (- now last) left (min +late_most gone))
	(setq last now)
	(while (> left 0)
		(step (/ (n2d (min left +step_long)) (const (n2d 1000000))))
		(setq left (- left +step_long)))
	(sound-frame gone)
	(if (get :keep s) (progress-keep)))

(defun frame-shown ()
	(if shown (show-canvas))
	(++ frames))

(defun next-frame ()
	; (next-frame)
	(setq given (pii-time))
	(new-canvas)
	(catch-up)
	(bind '(w h) size)
	(page-new w h)
	(page-draw s)
	(defq scale (elem-get +scales (. (. ladder :gpu) :rung)))
	(bind '(draws passes) (picture-frame s fx dress dress_mesh *ink* size (. render :gpu?) scale))
	(setq drawn (. render :frame draws passes))
	(if drawn (frame-shown))
	(setq took (- (pii-time) given)))

(defun drawer-choose (gpu)
	; (drawer-choose gpu)
	;the GPU draws, or the nodes do, who are given less to
	(. render :mode (if gpu :gpu :cpu))
	(. *gpu* :set_selected (if (. render :gpu?) 1 0))
	(set-zoom +sizes (if (. render :gpu?) +size_first +size_nodes)))

(defun status-show (now)
	(. *status* :set_text (cat (str (/ (* frames 1000000) (- now since))) " frames a second, " (str (. render :how))))
	(. ladder :fit (/ (* frames 1000000) (- now since)))
	(setq frames 0 since now))

(defun canvas-event (msg type)
	; (canvas-event msg type)
	;the pointer over the picture
	(cond
		((= type +ev_type_mouse)
			(controls-mouse hands s (getf msg +ev_msg_mouse_rx) (getf msg +ev_msg_mouse_ry)
				(getf msg +ev_msg_mouse_buttons) (getf msg +ev_msg_mouse_count) size))
		((= type +ev_type_wheel) (controls-wheel hands s (getf msg +ev_msg_wheel_y)))
		((= type +ev_type_exit) (controls-away hands))))

(defun main-event (msg)
	; (main-event msg)
	(defq id (getf msg +ev_msg_target_id) type (getf msg +ev_msg_type))
	(cond
		((= id +event_close) (setq running :nil))
		((= id +event_max) (set-zoom +sizes (inc zoom)))
		((= id +event_min) (set-zoom +sizes (dec zoom)))
		((= id +event_gpu) (drawer-choose (= (. *gpu* :get_selected) 1)))
		((= type +ev_type_key_down) (controls-down hands s (getf msg +ev_msg_key_scode)))
		((= type +ev_type_key_up) (controls-up hands (getf msg +ev_msg_key_scode)))
		((and (= id (. *canvas* :get_id)) (canvas-event msg type)))
		((. *window* :event msg)))
	(if (get :quit s) (setq running :nil)))

(defun main ()
	(defq service (mail-declare (mail-mbox) "@LowWater" "Low Water 1.0"))
	(setq running :t select (task-mboxes +select_size) render (Render-tris *canvas* (first *box_files*) (second *box_files*))
		s (session-make (progress-sound (config-kept +low_file +progress_version (progress-make)))))
	(picture-meshes render)
	(setq sounds (sounds-make (const sfx-load) (const sfx-play) (const sfx-hold) (const sfx-release))
		score (score-make (const track-open) (const track-block))
		speaker (speaker-make (const audio-stream-open-rpc) (const audio-stream-left-rpc)
			(const audio-stream-write-rpc) (const audio-stream-close-rpc)))
	(def *window* :tip_mbox (elem-get select +select_tip))
	(drawer-choose :t)
	(. *window* :open)
	(setq last (pii-time) since last due last)
	(defq timer (elem-get select +select_timer))
	(mail-timeout timer 1 0)
	(while running
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx)
				;a frame that was out is whole, and the next is given if due
				(unless (or drawn (. render :busy)) (setq drawn :t) (frame-shown))
				(if (frame-due? took +pace) (next-frame)))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_main) (main-event msg))
			(:t (unless (. render :busy) (next-frame))
				(frame-tick took +pace ladder timer)
				(if (>= (- (defq now (pii-time)) since) 1000000) (status-show now)))))
	(progress-keep)
	(speaker-close speaker)
	(sounds-each sounds (const sfx-free))
	(. render :close)
	(setq service :nil)
	(. *window* :close))
