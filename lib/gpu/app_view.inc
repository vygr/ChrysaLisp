;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The window of an app whose picture is a (Render-tris)'s, or another
; render's of its kind, lib/gpu/render_farm.inc: the canvas it draws, the
; size of the window up and down, what is made anew when that changes, when
; the next frame is given, the pointer as a stick, Esc as its button that
; runs and holds, and the button of its music. Each is a function an app calls, or has its own in place of; its
; (main), its (next-frame) and what it draws are its own.
;
; They are of the app's own vars, which it has by these names:
;	*window* *backdrop* *canvas*	its ui's, the canvas the backdrop's child
;	render			the render, its canvas *canvas*
;	size want shown zoom	the size there is, the size wanted, the canvas on
;				show till a frame of the new one is whole, or :nil, and
;				which of its sizes it is at
;	given due		when the last frame was given, and the next tick is
;	*music* music music_on	its music's buttons, back, play and on; its (Music),
;				apps/media/jukebox/music.inc; and is it to play
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

(import "gui/lisp.inc")
(import "lib/consts/numbers.inc")
(import "lib/consts/scodes.inc")

;is Esc down, (view-event)
(defq *esc_down* :nil)

;a frame a tick at most, 60 a second
(defq +timer_rate (/ 1000000 60))

(defun make-canvas (size)
	; (make-canvas size) -> canvas
	;only ever shown, every frame of it the render's, so it has no pixmap,
	;+canvas_flag_free; opaque, black till the first
	(bind '(w h) size)
	(.-> (Canvas w h 1 +canvas_flag_free)
		(:set_flags +view_flag_opaque +view_flag_opaque)))

(defun set-size (wanted)
	; (set-size wanted)
	;the window the size of the frame wanted, now; the canvas of it is made
	;when the next frame is given, (new-canvas). No bigger than the screen
	;has room for with the window's title and toolbars, its shape kept,
	;(view-room); its border and shadow may be off the screen
	(bind '(w h) wanted)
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

(defun set-zoom (sizes at)
	; (set-zoom sizes at)
	;the view the size of sizes, ((w h) ...), at, a size up or down, none
	;past the ends
	(setq zoom (max 0 (min (dec (length sizes)) at)))
	(set-size (elem-get sizes zoom)))

(defun new-canvas ()
	; (new-canvas)
	;a canvas of the size wanted, if that is not the size there is, not on
	;show till a frame of it is whole, (show-canvas)
	(unless (eql want size)
		(unless shown (setq shown *canvas*))
		(setq *canvas* (make-canvas want) size want)
		(. render :canvas *canvas*)))

(defun show-canvas ()
	; (show-canvas)
	;a frame of the new canvas is whole: it goes on show, the old let go of
	(.-> shown :sub :free)
	(. *backdrop* :add_child *canvas*)
	(bind '(w h) size)
	(. *canvas* :change 0 0 w h)
	(. *window* :layout)
	(setq shown :nil))

(defun frame-pace (took cpu)
	; (frame-pace took cpu) -> us
	;how long a frame that took so long here is given: that long if the GPU
	;draws it, or cpu times it if the nodes do, so they have the rest
	(if (eql (get :kind render) :gpu) took (* took cpu)))

(defun frame-due? (took cpu)
	; (frame-due? took cpu) -> :t | :nil
	;the last frame is whole, and was given a tick or more ago, or its
	;(frame-pace) if that is more: the next is given at once
	(and (not (. render :busy)) (>= (- (pii-time) given) (max +timer_rate (frame-pace took cpu)))))

(defun frame-tick (took cpu ladder timer)
	; (frame-tick took cpu ladder timer)
	;the timer's tick over, this frame having took so long here: ladder, a
	;(Details), told of it and of what the GPU took, and the next tick, to
	;the mailbox timer, a tick on from when this one was due, so one that
	;is late does not make all after it late, or its (frame-pace) if that
	;is more; and the render's own look round
	(defq long (frame-pace took cpu))
	(. ladder :frame long (get :took render))
	(setq due (max (+ due (max +timer_rate long)) (pii-time)))
	(mail-timeout timer (max 1 (- due (pii-time))) 0)
	(. render :tick))

(defun view-stick (msg)
	; (view-stick msg) -> (x y)
	;where the pointer of a mouse event of the canvas is over it, from its
	;middle, 1 its right edge and its top
	(bind '(w h) size)
	(list (- (/ (n2d (* 2 (getf msg +ev_msg_mouse_rx))) (n2d w)) +double_1)
		(- +double_1 (/ (n2d (* 2 (getf msg +ev_msg_mouse_ry))) (n2d h)))))

(defun view-event (msg event)
	; (view-event msg event) -> id
	;what a message is for, its target, or event, that of the button that
	;runs and holds the app, if it is Esc pressed: once a press, as a key
	;held down comes again and again
	(defq id (getf msg +ev_msg_target_id) type (getf msg +ev_msg_type))
	(when (and (find type (list +ev_type_key_down +ev_type_key_up)) (= (getf msg +ev_msg_key_scode) +sc_escape))
		(defq down (= type +ev_type_key_down))
		(and down (not *esc_down*) (setq id event))
		(setq *esc_down* down))
	id)

(defun music-show ()
	; (music-show)
	;the play button a pause while the music is on, its tip what it does
	(defq play (second (. *music* :children)) on (. music :title))
	(. play :set_text (num-to-utf8 (if on +sym_media_pause +sym_media_play)))
	(def play :tip_text (if on "pause" "play")))

(defun music-flip ()
	; (music-flip)
	;the play button pressed: the music on if it was off, or off
	(setq music_on (not (. music :title)))
	(if music_on (. music :start) (. music :stop))
	(music-show))

;module
(export-symbols '(+timer_rate make-canvas set-size set-zoom new-canvas show-canvas
	frame-pace frame-due? frame-tick view-stick view-event *esc_down* music-show music-flip))
(env-pop)
