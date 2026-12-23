;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The window of an app whose picture is a (Render-tris)'s, or another
; render's of its kind, lib/gpu/render_farm.inc: the canvas it draws, the
; size of the window up and down, what is made anew when that changes, when
; the next frame is given, the pointer as a stick, and the button of its
; music. Each is a function an app calls, or has its own in place of; its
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

(import "lib/math/random.inc")
(import "./star.inc")

;module
(env-push)

(import "gui/lisp.inc")
(import "lib/consts/numbers.inc")

;a frame a tick at most, 60 a second
(defq +timer_rate (/ 1000000 60))

;(hold-say)'s fonts, how long it waits for the GUI to show it, how
;soon it may say more, and how long the name is up at the least, us
(defq +hold_bold "fonts/OpenSans-Bold.ctf" +hold_plain "fonts/OpenSans-Regular.ctf" +hold_shown 20000 +hold_least 100000 +hold_name_least 1500000
	;the name's sky, its horizon and its sand, and its edge, down it
	*hold_chrome* '((0.0 0xff0b2f8c) (0.3 0xff3d8fe6) (0.5 0xfff0faff) (0.52 0xff24120a) (0.58 0xff7a4a14) (0.8 0xffe6b03a) (1.0 0xfffff0b8))
	*hold_edge* '((0.0 0xffffffff) (0.5 0xff8ea4c0) (0.52 0xff3a2410) (1.0 0xffc89a50)))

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

(defun hold-line (font text y argb)
	; (hold-line font text y argb)
	;a line of text on the canvas, in the middle across it, its foot at y,
	;twice the font's size, as the outlines a font gives are
	(bind '(w &ignore) (font-glyph-bounds font text))
	(.-> *canvas* (:set_color argb)
		(:fpoly (n2q (- (>> (first size) 1) w)) (n2q y) +winding_none_zero (font-glyph-paths font text))))

(defun hold-chrome (name y high edge)
	; (hold-chrome name y high edge)
	;a name on the canvas, its font so high, its foot at y, in the chrome
	;of old titles: a sky over sand in it, the horizon a dark band
	;between, its edge, so wide, light at the top and dark at its foot
	(defq font (create-font +hold_bold high) paths (font-glyph-paths font name))
	(bind '((x0 y0) (x1 y1)) (vec-bounds-2d paths))
	(defq x (- (* (n2q (first size)) 0.5) (* (+ x0 x1) 0.5)) y (n2q y) top (+ y y0) foot (+ y y1))
	(.-> *canvas* (:set_linear 0.0 (- top edge) 0.0 (+ foot edge) *hold_edge*)
		(:fpoly x y +winding_none_zero (path-stroke-polygons (list) edge +join_round paths))
		(:set_linear 0.0 top 0.0 foot *hold_chrome*)
		(:fpoly x y +winding_none_zero paths)))

(defun hold-canvas ()
	; (hold-canvas) -> canvas
	;one with a pixmap, to say what is being made on, (hold-say), the size
	;there is, black
	(bind '(w h) size)
	(.-> (Canvas w h 1 +canvas_flag_antialias) (:set_flags +view_flag_opaque +view_flag_opaque)
		(:fill +argb_black) (:swap +swap_write)))

(defun hold-show (what)
	; (hold-show what)
	;the app's name on the view, over stars, who it is by under it, and
	;what is being made and to wait under that if what is not :nil, and
	;the GUI let show it. All of it is drawn each time, the stars the
	;same ones, the name their seed
	(bind '(w h) size)
	(. *canvas* :fill +argb_black)
	(stars-view *canvas* w h (rnd-name-seed (defq name (get :hold_name *canvas*))))
	(hold-chrome name (/ (* h 9) 20) (/ h 7) 4.0)
	(defq font (create-font +hold_plain (/ h 26)))
	(if (defq by (get :hold_by *canvas*)) (hold-chrome by (/ (* h 23) 40) (/ h 27) 1.25))
	(when what
		(hold-line font (cat "making " what) (/ (* h 14) 20) +argb_grey12)
		(hold-line font "please wait" (/ (* h 31) 40) +argb_grey8))
	(. *canvas* :swap +swap_write)
	(task-sleep +hold_shown))

(defun hold-say (what)
	; (hold-say what)
	;the view, before there is a frame to show, says what is being made,
	;and to wait, under the app's name, (hold-show). Said in what
	;makes a thing, so not at all if that was kept, (cache-made). Nothing
	;once the canvas has no pixmap, (hold-done), but after (hold-again),
	;when one that has goes on show in place of it; nor again within a
	;tenth of a second, as each waits for the GUI
	(when (get :hold_again *window*)
		(setq shown *canvas* *canvas* (hold-canvas))
		(def *canvas* :said_at 0 :opened_at 0)
		(def *window* :hold_again :nil)
		(. render :canvas *canvas*)
		(show-canvas))
	(when (and (getf *canvas* +canvas_pixmap 0) (> (- (pii-time) (get :said_at *canvas*)) +hold_least))
		(hold-show what)
		(def *canvas* :said_at (pii-time))))

(defun hold-open (name by sizes at)
	; (hold-open name by sizes at)
	;the window opened, the view the size of sizes at, the app's name on
	;it and who it is by, or :nil, before what the app draws is made, so
	;there is something to see at once: its canvas has a pixmap for
	;(hold-say), till (hold-done). To be called before the render is made,
	;of this canvas
	(set-zoom sizes at)
	(setq shown *canvas* size want *canvas* (hold-canvas))
	;the window's, as its canvas is another with each size of it
	(def *window* :hold_name name :hold_by by :hold_again :nil)
	(def *canvas* :said_at 0 :opened_at (pii-time))
	(show-canvas)
	(. *window* :open)
	(hold-show :nil))

(defun hold-again ()
	; (hold-again)
	;an app that is running may have more to make, as what it draws is to be
	;another thing: till (hold-done), what (hold-say) says is on show in
	;place of its last frame, if anything is. To be called between frames,
	;the render not busy, and no canvas waiting to be shown
	(def *window* :hold_again :t))

(defun hold-done ()
	; (hold-done)
	;all is made, and the name has been up +hold_name_least, however soon
	;it was made: the canvas lets go of its pixmap, what it said still on
	;show, its texture, till the first frame of the render's takes its
	;place, and it is only ever shown from then on, as (make-canvas)'s.
	;Nothing if it has none, as nothing was said after (hold-again)
	(def *window* :hold_again :nil)
	(when (getf *canvas* +canvas_pixmap 0)
		(if (> (defq left (- (+ (get :opened_at *canvas*) +hold_name_least) (pii-time))) 0) (task-sleep left))
		(. *canvas* :free)))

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
	+hold_bold +hold_plain +hold_shown +hold_least +hold_name_least *hold_chrome* *hold_edge* hold-line hold-chrome hold-canvas hold-show hold-say hold-open hold-again hold-done
	frame-pace frame-due? frame-tick view-stick music-show music-flip))
(env-pop)
