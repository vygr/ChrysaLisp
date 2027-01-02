;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The window of an app whose picture is a (Render-tris)'s, or another
; render's of its kind, lib/gpu/render_farm.inc: the canvas it draws, the
; size of the window up and down, what is made anew when that changes, when
; the next frame is given, the pointer as a stick, and the button of its
; music, and what is asked of all of them by a button or a key. Each is a function an app calls, or has its own in place of; its
; (main), its (next-frame) and what it draws are its own.
;
; They are of the app's own vars, which it has by these names:
;	*window* *backdrop* *canvas* *status*	its ui's, the last three made by
;				(ui-app-view), the canvas the backdrop's child
;	render			the render, its canvas *canvas*
;	size want shown zoom	the size there is, the size wanted, the canvas on
;				show till a frame of the new one is whole, or :nil, and
;				which of its sizes it is at
;	given due		when the last frame was given, and the next tick is
;	frame_took		how long the last frame took here, us, set as it is given
;	frames since	how many were given, and since when, (app-frame-rate)
;	frame_last began	when the last was drawn, and when the clock of what is
;				drawn began, (app-frame-clock)
;	held		the keys held down, (app-key-held)
;	kept kept_at	the place last kept, a str, and when, (app-place-keep)
;	*music* music music_on	its music's buttons, back, play and on, made by
;				(ui-app-music); its (Music),
;				apps/media/jukebox/music.inc; and is it to play
;	stick pressed	where the pointer is over the picture, or :nil, and its
;				buttons held, (app-pointer)
;	ladder sub_frames shadows	its (Details), how many sub-frames a frame
;				is the mean of, and its (Shadows), (app-detail-set)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/random.inc")
(import "././gui/touch.inc")
(import "./star.inc")
(import "./sub_frames.inc")

;module
(env-push)

(import "gui/lisp.inc")
(import "././consts/numbers.inc")
(import "./day.inc")

;a frame a tick at most, 60 a second, the rate said each second, and how
;often a place that has changed is kept
(defq +app_timer_rate (/ +second 60) +rate_every +second +app_keep_every (* 5 +second)
	;how many times as long as a frame took the next one waits if the nodes draw
	+app_nodes_pace 4
	;how long frames are given after an app is held, or something of it
	;held has changed, and till when they are, (app-wake)
	+app_awake +second app_awake 0)

;(hold-say)'s fonts, how long it waits for the GUI to show it, how
;soon it may say more, and how long the name is up at the least, us; how
;long (hold-on?) is asked before it says what is being made, so what is
;only read back is not said, how long it waits for what does not come, and
;how long the GPU is at a shader before the seconds of it are said
(defq +hold_bold "fonts/OpenSans-Bold.ctf" +hold_plain "fonts/OpenSans-Regular.ctf" +hold_shown 20000 +hold_least 100000 +hold_name_least +second +hold_quiet 250000 +hold_stuck (* 20 +second) +hold_long (* 2 +second) +hold_no_gpu "It needs a GPU, and there is none here"
	;the name's sky, its horizon and its sand, and its edge, down it
	*hold_chrome* '((0.0 0xff0b2f8c) (0.3 0xff3d8fe6) (0.5 0xfff0faff) (0.52 0xff24120a) (0.58 0xff7a4a14) (0.8 0xffe6b03a) (1.0 0xfffff0b8))
	*hold_edge* '((0.0 0xffffffff) (0.5 0xff8ea4c0) (0.52 0xff3a2410) (1.0 0xffc89a50)))

(defun app-canvas (size)
	; (app-canvas size) -> canvas
	;only ever shown, every frame of it the render's, so it has no pixmap,
	;+canvas_flag_free; opaque, black till the first
	(bind '(w h) size)
	(.-> (Canvas w h 1 +canvas_flag_free)
		(:set_flags +view_flag_opaque +view_flag_opaque)))

(defmacro ui-app-view (small &rest x)
	; (ui-app-view small [body])
	;the last of the window of such an app, under its bars of tools: its
	;picture, small the least size of it, with what else is over that, and its
	;line of status under it, *backdrop*, *canvas* and *status*. The words
	;of the line never make the window wider, (Status), and it is as tall as
	;they are, so all the rest is the picture's
	(static-qqp (ui-flow _ (:flow_flags +flow_up_fill)
		(ui-status *status* (:text "..." :font :font_body))
		(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first ,small) :min_height (second ,small))
			(ui-element *canvas* (app-canvas ,small)) ~x))))

(defmacro ui-app-bars (&rest x)
	; (ui-app-bars [body])
	;the bars of tools of such an app, *bars*, side by side in one row, or in as many as it takes for them to be no
	;wider than its picture is to be, (app-bars-fold), so that they never hold that wider than its shape
	(static-qqp (ui-flow *bars* (:flow_flags +flow_down)
		(ui-flow _ (:flow_flags +flow_right) ~x))))

(defmacro ui-app-music (&optional p e)
	; (ui-app-music [props event])
	;the buttons of the music of such an app, *music*: the song before, play or
	;pause, and the song after, connected to event and the two after it, +event_prev
	;if none is said. A grid of one row, each as wide as the widest, so
	;as play turns to pause nothing moves
	(ui-props p
		:grid_height 1 :paper :paper_toolbar2 :font :font_symbol)
	(setq e (ifn e '+event_prev))
	(static-qqp (ui-grid *music* ,p
		(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) ,e
			(:tip_text (elem-get '("prev" "play" "next") (!)))))))

(defmacro ui-app-day (&optional e)
	; (ui-app-day [event])
	;the slider of a (Day)'s, *day*, lib/gpu/day.inc, with its event, +event_day if not said
	(setq e (ifn e '+event_day))
	(static-qqp (. (ui-slider *day* (:value 0 :maximum (const (n2i +day_steps)) :portion 1 :min_height 12)) :connect ,e)))

(defun app-canvas-new ()
	; (app-canvas-new)
	;a canvas of the size wanted, if that is not the size there is, not on
	;show till a frame of it is whole, (app-canvas-show)
	(defq other (notevery (const =) want size))
	(setq size want)
	(when other
		(unless shown (setq shown *canvas*))
		(setq *canvas* (app-canvas size))
		(. render :canvas *canvas*)))

(defun app-canvas-show ()
	; (app-canvas-show)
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

(defun hold-fold (font parts most)
	; (hold-fold font parts most) -> (line ...)
	;parts of a text as lines, as many on each as are no wider than most,
	;one that is wider by itself on its own
	(reduce (lambda (lines part)
			(defq both (if (nempty? lines) (cat (last lines) " " part)))
			(cond
				((and both (<= (* 2 (first (font-glyph-bounds font both))) most))
					(elem-set lines -2 both))
				((push lines part)))) parts (list)))

(defun hold-lines (font text most)
	; (hold-lines font text most) -> (line ...)
	;a text as lines no wider than most, broken at its commas if that will
	;do, a part of it yet too wide between its words
	(defq parts (map (const trim) (split text ",")) end (dec (length parts)))
	(reduce (lambda (lines line)
			(cat lines (if (<= (* 2 (first (font-glyph-bounds font line))) most) (list line)
				(hold-fold font (split line " ") most))))
		(hold-fold font (map (# (if (< (!) end) (cat %0 ",") %0)) parts) most) (list)))

(defun hold-fit (path text high most)
	; (hold-fit path text high most) -> font
	;a font so high, or as much smaller as a text of it wants to be no
	;wider than most
	(defq wide (* 2 (first (font-glyph-bounds (defq font (create-font path high)) text))))
	(if (> wide most) (create-font path (/ (* high most) wide)) font))

(defun hold-chrome (name y high edge)
	; (hold-chrome name y high edge)
	;a name on the canvas, its font so high, or less if it is too wide for
	;it, (hold-fit), its foot at y, in the chrome
	;of old titles: a sky over sand in it, the horizon a dark band
	;between, its edge, so wide, light at the top and dark at its foot
	(defq font (hold-fit +hold_bold name high (/ (* (first size) 9) 10)) paths (font-glyph-paths font name))
	(bind '((x0 y0) (x1 y1)) (vec-bounds-2d paths))
	(defq x (- (* (n2q (first size)) 0.5) (* (+ x0 x1) 0.5)) y (n2q y) top (+ y y0) foot (+ y y1))
	(.-> *canvas* (:set_linear 0.0 (- top edge) 0.0 (+ foot edge) *hold_edge*)
		(:fpoly x y +winding_none_zero (path-stroke-polygons (list) edge +join_round paths))
		(:set_linear 0.0 top 0.0 foot *hold_chrome*)
		(:fpoly x y +winding_none_zero paths)))

(defun hold-up? ()
	; (hold-up?) -> :t | :nil
	;is the app's name up, or to be if there is more to make, (hold-open),
	;(hold-again), till (hold-done): no frame is given, so none is counted
	(if (or (get :hold_again *window*) (getf *canvas* +canvas_pixmap 0)) :t))

(defun hold-start (again)
	; (hold-start again)
	;the window's own of a hold, what (hold-on?) goes by: when it was first
	;asked, how many were left and since when, and what the GPU is building
	(def *window* :hold_building :nil :hold_again again :hold_from :nil :hold_left :nil :hold_at 0 :hold_what :nil :hold_doing :nil))

(defun hold-canvas ()
	; (hold-canvas) -> canvas
	;one with a pixmap, to say what is being made on, (hold-say), the size
	;there is, black
	(bind '(w h) size)
	(.-> (Canvas w h 1 +canvas_flag_antialias) (:set_flags +view_flag_opaque +view_flag_opaque)
		(:fill +argb_black) (:swap +swap_write)))

(defun hold-events ()
	; (hold-events)
	;an app busy making what it draws reads no events, so till its loop runs,
	;(hold-on?), (hold-done), what is done to its window is done here: it is dragged by its
	;title, its buttons are pressed, it goes a size up or down, and it is hidden
	;if it is closed, the app then told as its loop starts. All else that has
	;come is left, in its order, for the app
	(when (defq sizes (get :hold_sizes *window*))
		(defq mbox (task-mbox) left (list))
		(while (mail-poll (list mbox))
			(defq msg (mail-read mbox) type (if msg (getf msg +ev_msg_type)) id (if msg (getf msg +ev_msg_target_id)))
			(cond
				((not msg))
				((and (= type +ev_type_action) (= id +event_max)) ((get 'app-zoom-set) sizes (inc zoom)))
				((and (= type +ev_type_action) (= id +event_min)) ((get 'app-zoom-set) sizes (dec zoom)))
				((and (find type (const (nums +ev_type_mouse +ev_type_enter +ev_type_exit))) (/= id (. *canvas* :get_id))) (. *window* :event msg))
				(:t (and (= type +ev_type_action) (= id +event_close) (. *window* :hide))
					(push left msg))))
		(each (# (mail-send mbox %0)) left)))

(defun hold-show (what &optional doing)
	; (hold-show what [doing])
	;the app's name on the view, over stars, who it is by under it, and
	;what is being made, or doing, "fetching" say, and to wait under that
	;if what is not :nil, in as many lines as its width wants,
	;(hold-lines), and the GUI let show it. All of it is drawn each time,
	;the stars the same ones, the name their seed. What was said is the
	;window's, for (hold-resize)
	(bind '(w h) size)
	(def *window* :hold_what what :hold_doing doing)
	(. *canvas* :fill +argb_black)
	(stars-view *canvas* w h (rnd-name-seed (defq name (get :hold_name *canvas*))))
	;room between the two for the tail of a p or a g
	(hold-chrome name (/ (* h 17) 40) (/ h 7) 4.0)
	(defq font (create-font +hold_plain (/ h 26)))
	(if (defq by (get :hold_by *canvas*)) (hold-chrome by (/ (* h 24) 40) (/ h 27) 1.25))
	(when what
		(defq y (/ (* h 28) 40) step (/ (* h 3) 40))
		(each (lambda (line) (hold-line font line y +argb_grey12) (setq y (+ y step)))
			(hold-lines font (cat (ifn doing "making") " " what) (/ (* w 9) 10)))
		(hold-line font "please wait" y +argb_grey8))
	(. *canvas* :swap +swap_write)
	(task-sleep +hold_shown)
	(hold-events))

(defun hold-made ()
	; (hold-made)
	;nothing is being made now, the name only up till it has been long enough:
	;what was being made is taken off, or it is taken for what takes the time
	(if (get :hold_what *window*) (hold-show :nil)))

(defun hold-resize ()
	; (hold-resize)
	;the size wanted is another, (app-size-set), and the app's name is up: a
	;canvas of that size on show in place of the one it is on, the
	;render's from then on, what that said drawn on it, up as long as that
	;has been. Nothing if a frame of the render's is on show, or a canvas
	;waits to be
	(when (and (not shown) (getf *canvas* +canvas_pixmap 0) (notevery (const =) want size))
		(defq said (get :said_at *canvas*) opened (get :opened_at *canvas*))
		(setq shown *canvas* size want *canvas* (hold-canvas))
		(def *canvas* :said_at said :opened_at opened)
		(. render :canvas *canvas*)
		(app-canvas-show)
		(hold-show (get :hold_what *window*) (get :hold_doing *window*))))

;a bar, with the label before it, that are kept together: how wide, does it begin a row if there is to be more than
;one, and what it is of
(enums +app_bars 0
	(enum wide starts views))

(defun app-bars-wide (row)
	; (app-bars-wide (group ...)) -> num
	(reduce (# (+ %0 (elem-get %1 +app_bars_wide))) row 0))

(defun app-bars-rows (groups wide)
	; (app-bars-rows (group ...) wide) -> ((group ...) ...)
	;some bars in rows, each row all there is room for
	(reduce (lambda (rows group)
			(if (or (empty? rows) (> (+ (app-bars-wide (last rows)) (elem-get group +app_bars_wide)) wide)) (push rows (list)))
			(push (last rows) group)
			rows) groups (list)))

(defun app-bars-best (groups wide)
	; (app-bars-best (group ...) wide) -> ((group ...) ...)
	;one row if it goes in that. Else a new one at each that says it begins one, if those go in it. And else as few
	;as do, and those as near as wide as each other as they can be: no wider than the widest of them, and then less
	;than that for as long as it takes no more rows, and one of them is not as wide by itself
	(defq rows (app-bars-rows groups wide) many (length rows) widest (# (reduce (const max) (map (const app-bars-wide) %0)))
		said (reduce (lambda (rows group)
			(if (or (empty? rows) (elem-get group +app_bars_starts)) (push rows (list)))
			(push (last rows) group)
			rows) groups (list)))
	(cond
		((= many 1) rows)
		((and (> (length said) 1) (every (# (<= (app-bars-wide %0) wide)) said)) said)
		(:t (while (and (= (length (defq less (app-bars-rows groups (dec (widest rows))))) many) (< (widest less) (widest rows)))
				(setq rows less))
			rows)))

(defun app-bars-fold (wide)
	; (app-bars-fold wide)
	;the bars of tools, if they are (ui-app-bars)'s, in rows no wider than that, if it can be, (app-bars-best). What a
	;label is of stays by it, and a bar, or the label of one, that is :row_start begins a row if there is to be more
	;than one
	(when (get '*bars*)
		(defq was (. *bars* :children) groups (list) joined (list 0 :nil (list)))
		(. *bars* :constraints)
		(each (lambda (row)
				(each (lambda (bar)
						(bind '(wide starts views) joined)
						(setq joined (list (+ wide (first (. bar :get_constraint))) (or starts (def? :row_start bar)) (push views bar)))
						(unless (Label? bar) (push groups joined) (setq joined (list 0 :nil (list)))))
					(. row :children)))
			was)
		(defq rows (map (# (apply (const cat) (map (const third) %0))) (app-bars-best groups wide)))
		(unless (every (const =) (map (const length) rows) (map (# (length (. %0 :children))) was))
			(each (# (each (# (. %0 :sub)) (. %0 :children)) (. %0 :sub)) was)
			(each (lambda (bars)
					(def (defq row (Flow)) :flow_flags +flow_right)
					(each (# (. row :add_child %0)) bars)
					(. *bars* :add_child row))
				rows)
			;them alone, as it may be before the rest of the window is ready to be
			(. *bars* :constrain :t))))

(defun app-size-set (wanted)
	; (app-size-set wanted)
	;the window the size of the frame wanted, now; the canvas of it is made
	;when the next frame is given, (app-canvas-new). No bigger than the screen
	;has room for with the window's title and toolbars, its shape kept,
	;(view-room); its border and shadow may be off the screen. Where the
	;toolbars hold the window wider than that, it is as wide as they do. The app's
	;name, if it is up, is drawn again to fit it, (hold-resize)
	(bind '(w h) wanted)
	(defq edge (+ (abs (get :border *window*)) (get :shadow *window*)))
	(def *backdrop* :min_width w :min_height h :want_width w :want_height h)
	(app-bars-fold w)
	(bind '(& wh) (. *window* :want_size))
	(bind '(w h) (view-room w h 0 (- wh h edge edge)))
	(def *backdrop* :min_width w :min_height h :want_width w :want_height h)
	(bind '(x y) (. *window* :get_pos))
	(bind '(ww wh) (. *window* :want_size))
	(setq w (max w (- ww edge edge)))
	(bind '(x y ww wh) (view-fit x y (+ w edge edge) wh edge))
	(. *window* :change_dirty x y ww wh)
	(. (ifn shown *canvas*) :change 0 0 w h)
	(. *window* :layout)
	(setq want (if (and (= w (first wanted)) (= h (second wanted))) wanted (list w h)))
	(hold-resize))

(defun app-zoom-set (sizes at)
	; (app-zoom-set sizes at)
	;the view the size of sizes, ((w h) ...), at, a size up or down, none
	;past the ends
	(setq zoom (max 0 (min (dec (length sizes)) at)))
	(app-size-set (elem-get sizes zoom)))

(defun hold-say (what &optional doing)
	; (hold-say what [doing])
	;the view, before there is a frame to show, says what is being made,
	;or what else is being done with it, doing,
	;and to wait, under the app's name, (hold-show). Said in what
	;makes a thing, so not at all if that was kept, (cache-made). Nothing
	;once the canvas has no pixmap, (hold-done), but after (hold-again),
	;when one that has goes on show in place of it; nor again within a
	;tenth of a second, as each waits for the GUI. Its window can be moved
	;meanwhile, as often as this is called, (hold-events), and the others of
	;its node, the GUI, have their turn: what makes a thing calls this as it
	;goes and does not give way itself
	(task-slice)
	(when (get :hold_again *window*)
		(setq shown *canvas* *canvas* (hold-canvas))
		(def *canvas* :said_at 0 :opened_at 0)
		(def *window* :hold_again :nil)
		(. render :canvas *canvas*)
		(app-canvas-show))
	(when (getf *canvas* +canvas_pixmap 0)
		(cond
			((> (- (pii-time) (get :said_at *canvas*)) +hold_least)
				(hold-show what doing)
				(def *canvas* :said_at (pii-time)))
			((hold-events)))))

(defun hold-spot ()
	; (hold-spot) -> (x y)
	;where the window is, for an app to keep and give to (hold-open) the next time
	(. *window* :get_pos))

(defun hold-open (name by sizes at &optional spot)
	; (hold-open name by sizes at [spot])
	;the window opened, the view the size of sizes at, the app's name on
	;it and who it is by, or :nil, before what the app draws is made, so
	;there is something to see at once: its canvas has a pixmap for
	;(hold-say), till (hold-done). To be called before the render is made,
	;of this canvas. With a spot, (hold-spot)'s, it is there, or as near as the
	;screen has room for all of it, else about the pointer
	(app-zoom-set sizes at)
	(setq shown *canvas* size want *canvas* (hold-canvas))
	;the window's, as its canvas is another with each size of it
	(def *window* :hold_name name :hold_by by :hold_sizes sizes)
	(hold-start :nil)
	(def *canvas* :said_at 0 :opened_at (pii-time))
	(app-canvas-show)
	(cond
		(spot
			(bind '(x y) spot)
			(bind '(w h) (. *window* :want_size))
			(bind '(x y w h) (view-fit x y w h (+ (abs (get :border *window*)) (get :shadow *window*))))
			(. *window* :change x y w h)
			(. *window* :open :here))
		(:t (. *window* :open)))
	(hold-show :nil))

(defun hold-again ()
	; (hold-again)
	;an app that is running may have more to make, as what it draws is to be
	;another thing: till (hold-done), what (hold-say) says is on show in
	;place of its last frame, if anything is. To be called between frames,
	;the render not busy, and no canvas waiting to be shown, or before
	;(hold-on?) is asked between them. Nothing if it is held already
	(unless (hold-up?) (hold-start :t)))

(defun hold-done ()
	; (hold-done)
	;all is made, and the name has been up +hold_name_least, however soon
	;it was made: the canvas lets go of its pixmap, what it said still on
	;show, its texture, till the first frame of the render's takes its
	;place, and it is only ever shown from then on, as (app-canvas)'s.
	;Nothing if it has none, as nothing was said after (hold-again). That
	;frame is waited for however long the GPU's driver takes to build its
	;shaders the first time, the name up all the while: the nodes do not
	;draw meanwhile, :parks, as a big scene's shaders may be more than can
	;be made as native code
	(def *window* :hold_again :nil :hold_sizes :nil)
	(def render :parks :nil)
	(when (getf *canvas* +canvas_pixmap 0)
		(when (> (defq left (- (+ (get :opened_at *canvas*) +hold_name_least) (pii-time))) 0)
			(hold-made)
			(task-sleep left))
		(. *canvas* :free)))

(defun hold-ready (pairs)
	; (hold-ready pairs)
	;the pairs of shaders the app will draw with, each (vfile pfile [cull])
	;as (. render :ready) takes them, to be built while its name is up, by
	;(hold-on?), as what it makes is made: all of them, those of what is
	;only seen later most of all, a shot, a night, another level's look, as
	;the first frame with one not built yet halts till it is. That of the
	;mean of the sub-frames is with them, as the rungs of detail come to it,
	;and the render's own. To be called once there is a render, whose frames are
	;from here on the GPU's alone: one it does not give is asked of it again,
	;and with no GPU there are none, (hold-on?) says so. They are never drawn
	;by the nodes, too slow to be of use, but for an app with a button for
	;that, which puts :gpu_only back after this
	(def render :parks :nil :gpu_only :t)
	(def *window* :hold_pairs (cat (list (. render :files) +sub_frames_files) pairs)))

(defun hold-culled (cull &rest files)
	; (hold-culled cull files ...) -> ((vfile pfile cull) ...)
	;for (hold-ready), those of what is drawn with a cull that is not the
	;render's, :none for a puff or a beam, seen from either side, :front for
	;a sun's map of the faces turned from it: a pair is built for the one
	(map (# (push (copy %0) cull)) files))

(defun app-frame-clock (going)
	; (app-frame-clock going) -> (dt seconds)
	;how long since the last frame, a tenth of a second at the most, and what
	;the clock says, a frame begun. Held, not going, nothing moves, dt is 0,
	;and the clock waits
	(defq now (pii-time) dt (min 0.1d (/ (n2d (- now frame_last)) +double_second)))
	(unless going (setq began (+ began (- now frame_last)) dt 0d))
	(setq frame_last now)
	(list dt (/ (n2d (- now began)) +double_second)))

(defun hold-on? (to_make)
	; (hold-on? to_make) -> :t | :nil
	;for an app whose farm makes what it draws, its loop running all the
	;while, so a (next-frame) asks this in place of (hold-done): is the
	;name to stay up, and no frame given. (to_make) -> (what left), what is
	;being made now and how many are left of all the first frame wants, not
	;what comes and goes as the app runs. It stays till none are, said if
	;they are not soon here, the last said left up, and till it has been up
	;long enough; not for
	;one that has not come in +hold_stuck, the app then as it is without
	;it. :nil once it is done, and at once, (to_make) not asked, if nothing
	;is held. To be asked with the render not busy, and no canvas waiting
	;to be shown. With no GPU to draw it is never done, and says why, (hold-ready).
	;The clock of what is drawn waits meanwhile, (app-frame-clock), so it begins
	;with the first frame
	(def *window* :hold_sizes :nil :hold_building :nil)
	(cond
		((not (hold-up?)) :nil)
		;nothing to draw with: said in place of who it is by, the once, and up till the app is closed
		((and (get :gpu_only render) (not (. render :gpu?)))
			(when (nql (get :hold_by *window*) +hold_no_gpu)
				(def *window* :hold_by +hold_no_gpu)
				(hold-show :nil))
			:t)
		(:t (app-frame-clock :nil)
			(bind '(what left) (to_make))
			(defq now (pii-time) from (ifn (get :hold_from *window*) now))
			(def *window* :hold_from from)
			(if (nql left (get :hold_left *window*)) (def *window* :hold_left left :hold_at now))
			(cond
				;the shaders as the farm makes the rest, the one no wait for the
				;other
				((nempty? (defq pairs (ifn (get :hold_pairs *window*) '())))
					;not how many: they are built together, so that would stand still till all of them are
					(defq said "the shaders")
					(if (> (- now from) +hold_quiet) (hold-say said))
					;the render is busy till those are built, so nothing asks here: (hold-wait) says it
					(def *window* :hold_building said :hold_pairs (. render :ready pairs))
					:t)
				((and (> left 0) (< (- now (get :hold_at *window*)) +hold_stuck))
					(if (> (- now from) +hold_quiet)
						(hold-say (if (> left 1) (cat what ", " (str left) " to go") what)))
					;the child that has them is not to go for want of work
					(if (> (- now (get :last render)) +second) (. render :ready (list (. render :files))))
					:t)
				((and (getf *canvas* +canvas_pixmap 0) (< (- now (get :opened_at *canvas*)) +hold_name_least)) (hold-made) :t)
				(:t (hold-done) :nil)))))

(defun hold-wait ()
	; (hold-wait)
	;the GPU is building the shaders (hold-on?) asked for, and a big one it has not met
	;is many seconds: said, once they are not soon here, and then for how long it has been so far,
	;as it is seen to go on by that alone. A driver does not say how long there is still to go
	(when (and (defq said (get :hold_building *window*)) (> (defq took (- (pii-time) (get :hold_from *window*))) +hold_quiet))
		(if (> took +hold_long) (setq said (cat said ", the first time only, " (str (/ took +second)) " s so far")))
		(if (nql said (get :hold_what *window*)) (hold-say said))))

(defun app-frame-pace (took)
	; (app-frame-pace took) -> us
	;how long a frame that took so long here is given: that long if the GPU
	;draws it, or +app_nodes_pace times it if the nodes do, so they have the rest
	(if (eql (get :kind render) :gpu) took (* took +app_nodes_pace)))

(defun app-frame-due? ()
	; (app-frame-due?) -> :t | :nil
	;the last frame is whole, and was given a tick or more ago, or its
	;(app-frame-pace) if that is more: the next is given at once
	(and (not (. render :busy)) (>= (- (pii-time) given) (max +app_timer_rate (app-frame-pace frame_took)))))

(defun app-frame-rate (waiting)
	; (app-frame-rate waiting) -> :nil | rate
	;how many frames were given a second, once a second, else :nil. None are
	;counted while waiting, as the app's name is up, (hold-up?), and what the GPU is
	;building then is said, (hold-wait)
	(defq now (pii-time))
	(when waiting
		(setq frames 0 since now)
		(hold-wait))
	(when (>= (- now since) +rate_every)
		(defq rate (/ (* frames +second) (- now since)))
		(setq frames 0 since now)
		rate))

(defun app-wake ()
	; (app-wake)
	;something of what is seen has changed, or may have: frames are given for
	;a while, though the app is held
	(setq app_awake (+ (pii-time) +app_awake)))

(defun app-frame-whole? ()
	; (app-frame-whole?) -> :t | :nil
	;the last frame is whole, and if it is of a new size that goes on show. What an
	;app asks before it changes what it draws, as nothing reads the last then
	(unless (. render :busy)
		(if shown (app-canvas-show))
		:t))

(defun app-still? (going)
	; (app-still? going) -> :t | :nil
	;held, and nothing of it changed for a while: no frame is to be given, the
	;clock waiting, (app-frame-clock), and the render lets its farm go if that
	;is long, (:tick), the next frame making it again. Never while the app's
	;name is up, (hold-up?), so one that opens held has its first frame
	(app-frame-whole?)
	(if (or going (hold-up?)) (app-wake))
	(when (> (pii-time) app_awake)
		(app-frame-clock :nil)
		:t))

(defun app-place-keep (place saved)
	; (app-place-keep place saved)
	;(saved) called if the place is not the one kept, +app_keep_every after that
	;was, so where one is and what is seen are kept as it goes, and not only
	;as the app quits. (saved) sets kept and kept_at
	(when (> (- (pii-time) kept_at) +app_keep_every)
		(if (eql (str place) kept) (setq kept_at (pii-time)) (saved))))

(defun app-frame (frame_making frame_going frame_draw)
	; (app-frame making going draw) -> :t | :nil
	;the next frame, if there is to be one: the last is whole, all that the first
	;wants is made, (making), (hold-on?), and the app goes, or something of it
	;has changed, (app-still?). The new canvas if another size is wanted, and it
	;drawn, (draw), how long that took kept. :t if there was one
	(unless (or (. render :busy) (hold-on? frame_making) (app-still? frame_going))
		(defq frame_began (pii-time))
		(app-canvas-new)
		(frame_draw)
		(setq given frame_began frame_took (- (pii-time) frame_began))
		:t))

(defun app-music-show ()
	; (app-music-show)
	;the play button a pause while the music is on, its tip what it does
	(defq play (second (. *music* :children)) tip (if (. music :title) "pause" "play"))
	(unless (eql (get :tip_text play) tip)
		(. play :set_text (num-to-utf8 (if (eql tip "pause") +sym_media_pause +sym_media_play)))
		(def play :tip_text tip)))

(defun app-music-status ()
	; (app-music-status) -> str
	;the song that is on, for the end of a status line, "" if none is, and the
	;play button as that is, as the music may have ended by itself
	(app-music-show)
	(if (defq song (. music :title)) (cat ", " song) ""))

(defun app-tick-next (took)
	; (app-tick-next took)
	;the timer's tick over, it having took so long here: the next, a tick on from
	;when this one was due, so one that is late does not make all after it late, or
	;its (app-frame-pace) if that is more; and the render's own look round
	(setq due (max (+ due (max +app_timer_rate (app-frame-pace took))) (pii-time)))
	(mail-timeout (get :tick_mbox *window*) (max 1 (- due (pii-time))) 0)
	(. render :tick))

(defun app-tick (going ladder began_at said &optional ladder_set)
	; (app-tick going ladder began said [ladder_set]) -> :nil | rate
	;the timer's tick over, (app-tick-next), that began then. The ladder, a (Details) or
	;a (Smooth), if it has one, is told how long the last frame took here, and what the GPU took, and
	;not of the tick, that makes none if each comes as the last is whole. Held, it is
	;at its best, as there is no rate to keep up, and (ladder_set) called for the app to
	;draw by that, and again as it goes on. Once it is
	;still, what is said of that is in the line of status, if anything, and the song.
	;The frames given a second, once a second, for the app to go by and say
	(when ladder
		(. ladder :frame (app-frame-pace frame_took) (get :took render))
		(when (. ladder :best (not going))
			(ladder_set)
			(app-wake)))
	(app-tick-next (- (pii-time) began_at))
	(defq still (app-still? going))
	(and still said (. *status* :set_text (cat said (if (and ladder (. ladder :best?)) ", max quality" "") (app-music-status))))
	(app-frame-rate (or still (hold-up?))))

(defun app-key? (msg)
	; (app-key? msg) -> :t | :nil
	;is it a key gone down or let go
	(<= +ev_type_key_down (getf msg +ev_msg_type) +ev_type_key_up))

(defun app-key-held (msg)
	; (app-key-held msg) -> :nil | key
	;held as a key gone down or let go leaves it, and the key, if it is one
	;that was not held before: one held down comes again and again, and does
	;its work the once
	(defq key (getf msg +ev_msg_key_scode) at (find key held))
	(cond
		((= (getf msg +ev_msg_type) +ev_type_key_up)
			(if at (setq held (erase held at (inc at)))) :nil)
		(at :nil)
		((push held key) key)))

(defun app-held? (&rest keys)
	; (app-held? key ...) -> :nil | :t
	;is any of these keys held
	(if (some (# (find %0 held)) keys) :t))

(defun app-on-view? (msg type)
	; (app-on-view? msg type) -> :t | :nil
	;is an event of this type, +ev_type_mouse say, and of the picture
	(and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id)) (= (getf msg +ev_msg_type) type)))

(defun app-stick (msg)
	; (app-stick msg) -> (x y)
	;where the pointer of a mouse event of the canvas is over it, from its
	;middle, 1 its right edge and its top
	(bind '(w h) size)
	(list (- (/ (n2d (* 2 (getf msg +ev_msg_mouse_rx))) (n2d w)) 1d)
		(- 1d (/ (n2d (* 2 (getf msg +ev_msg_mouse_ry))) (n2d h)))))

(defun app-pointer (msg)
	; (app-pointer msg) -> :nil | (fresh buttons)
	;an event of the pointer over the picture: where it is, stick, and off it none, its
	;buttons held, pressed, as it is then none of them. What is newly pressed, and
	;what is held, for the app to do what those do. :nil if it is no such event
	(when (or (defq over (app-on-view? msg +ev_type_mouse)) (app-on-view? msg +ev_type_exit))
		(defq buttons (if over (getf msg +ev_msg_mouse_buttons) 0) fresh (logand buttons (lognot pressed)))
		(setq stick (if over (app-stick msg)) pressed buttons)
		(. *window* :event msg)
		(list fresh buttons)))

(defun app-detail-set ()
	; (app-detail-set)
	;what the GPU's rung of the ladder says, of an app with shadows of its own and no more to
	;draw less of: the sub-frames first, then the shade's
	(defq rung (. (. ladder :gpu) :rung))
	(setq sub_frames (sub-frames-rung rung))
	(. shadows :rung (sub-frames-past rung)))

(defun app-run-show (bar on)
	; (app-run-show bar on)
	;the first button of a bar an arrow stopped at a wall while what the app
	;plays goes, to hold it, and one gone through it while it is held: not
	;the music's play and pause. The toolbar's row is laid out again, as a symbol is as wide
	;as it is
	(defq button (first (. bar :children)))
	(. button :set_text (num-to-utf8 (if on +sym_run_hold +sym_run_go)))
	(def button :tip_text (if on "pause, Esc" "play, Esc"))
	(.-> *window* :layout :dirty_all))

(defun app-music-flip ()
	; (app-music-flip)
	;the play button pressed: the music on if it was off, or off
	(setq music_on (not (. music :title)))
	(if music_on (. music :start) (. music :stop))
	(app-music-show))

(defun app-loop-open (tip tick)
	; (app-loop-open tip tick)
	;all is ready for the loop: the music on if it was, the tips of its window
	;told to one mailbox and the first tick to the other, (app-tick)
	(when music
		(if music_on (. music :start))
		(app-music-show))
	(def *window* :tip_mbox tip :tick_mbox tick)
	(setq due (+ (pii-time) +app_timer_rate))
	(mail-timeout tick +app_timer_rate 0))

(defun app-loop-close ()
	; (app-loop-close)
	;the loop is over, and all the app has of its own let go of
	(if music (. music :stop))
	(. render :close)
	(setq service :nil)
	(. *window* :close))

(defun app-common (id sizes)
	; (app-common id sizes) -> :t | :nil
	;what every such app does of an event of its window: a size up or down,
	;the GUI resized, when the size it is set to is fitted again,
	;(view-room), and the music's buttons. :nil if it is none of these
	(cond
		((= id +event_max) (app-zoom-set sizes (inc zoom)) (app-wake) :t)
		((= id +event_min) (app-zoom-set sizes (dec zoom)) (app-wake) :t)
		((= id +event_layout) (app-zoom-set sizes zoom) (app-wake) :t)
		((= id +event_prev) (. music :move -1) :t)
		((= id +event_next) (. music :move 1) :t)
		((= id +event_music) (app-music-flip) :t)))

;module
(export-symbols '(+app_timer_rate app-canvas ui-app-view ui-app-bars ui-app-music ui-app-day app-bars-fold app-size-set app-zoom-set app-canvas-new app-canvas-show
	+hold_bold +hold_plain +hold_shown +hold_least +hold_name_least +hold_quiet +hold_stuck +hold_long +hold_no_gpu *hold_chrome* *hold_edge* hold-line hold-fit hold-chrome hold-spot hold-up? hold-fold hold-lines hold-start hold-canvas hold-events hold-show hold-resize hold-say hold-open hold-again hold-done hold-ready hold-culled hold-on? hold-wait
	+app_nodes_pace app-frame-pace app-frame-due? app-frame-whole? app-frame app-tick-next app-tick app-loop-open app-loop-close app-frame-rate app-frame-clock +app_awake app_awake app-wake app-still? +app_keep_every app-place-keep app-common app-key? app-key-held app-held? app-on-view? app-stick app-pointer app-detail-set app-run-show app-music-status app-music-show app-music-flip))
(env-pop)
