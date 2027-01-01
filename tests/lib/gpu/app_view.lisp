(report-header "GPU: the window of an app a render draws, lib/gpu/app_view.inc")

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/consts/scodes.inc")
(import "lib/gpu/app_view.inc")

;a render, busy or not, drawing with the GPU or the nodes, and a ladder
;that keeps what it is told. It was last given work a good while from now,
;so that is not asked for till a test says, however slow the machine is
(defclass Av-render () :nil
	(def this :kind :gpu :out :nil :took 700 :ticks 0 :last (+ (pii-time) (* 600 +second)) :got (list))
	(defmethod :files () '("v" "p"))
	(defmethod :ready (pairs) (push (get :got this) (length pairs)) (slice pairs (min 2 (length pairs)) -1))
	(defmethod :busy () (get :out this))
	(defmethod :gpu? () (eql (get :kind this) :gpu))
	(defmethod :canvas (canvas) (def this :on canvas) this)
	(defmethod :tick () (def this :ticks (inc (get :ticks this))) this))
(defclass Av-ladder () :nil
	(def this :on :nil)
	(defmethod :best (on) (unless (eql on (get :on this)) (def this :on on) :t))
	(defmethod :best? () (get :on this))
	(defmethod :frame (cpu gpu) (def this :told (list cpu gpu)) this))
(defq render (Av-render) av_ladder (Av-ladder) given 0 due 0 size '(640 480))

;how long a frame is given
(assert-eq "as long as it took, the GPU drawing it" 1000 (app-frame-pace 1000))
(def render :kind :cpu)
(assert-eq "four times it, the nodes drawing it" 4000 (app-frame-pace 1000))

;when the next is due
(defq frame_took 1000)
(def render :out :t)
(assert-true "not while it is out" (not (app-frame-due?)))
(def render :out :nil)
(setq given (+ (pii-time) +second) frame_took 0)
(assert-true "nor before its tick" (not (app-frame-due?)))
(setq given (- (pii-time) (* 2 +app_timer_rate)))
(assert-true "two ticks on it is" (app-frame-due?))
(setq frame_took 1000000)
(assert-true "but not if it takes longer than that" (not (app-frame-due?)))

;the tick
(defq av_timer (mail-mbox) av_at (+ (pii-time) (* 10 +second)) *window* (env 1))
(def *window* :tick_mbox av_timer)
(setq due av_at)
(app-tick-next 1000)
(assert-list-eq "the next is a tick on from when this one was due, and the render looks round" (list (+ av_at +app_timer_rate) 1) (list due (get :ticks render)))
(app-tick-next 1000000)
(assert-eq "or as long as the frame is given" (+ av_at +app_timer_rate 4000000) due)
(setq due 0)
(app-tick-next 0)
(assert-true "one late is not made up for" (<= 0 (- (pii-time) due) +second))
(mail-timeout av_timer 0 0)

;the pointer as a stick
(defun av-stick (x y)
	(app-stick (setf-> (str-alloc +ev_msg_mouse_size) (+ev_msg_mouse_rx x) (+ev_msg_mouse_ry y))))
(assert-list-eq "the middle is none, the top left is -1 1" (list (list 0d 0d) (list -1d 1d)) (list
	(av-stick 320 240)
	(av-stick 0 0)))

;an event of the picture, of a type
(defclass Av-canvas () :nil (defmethod :get_id () 77))
(defq *canvas* (Av-canvas))
(defun av-event (type id) (setf-> (str-alloc +ev_msg_mouse_size) (+ev_msg_type type) (+ev_msg_target_id id)))
(assert-list-eq "on-view?: of the picture and of that type, or not" '(:t :nil :nil)
	(list (app-on-view? (av-event +ev_type_mouse 77) +ev_type_mouse) (app-on-view? (av-event +ev_type_mouse 78) +ev_type_mouse)
		(app-on-view? (av-event +ev_type_exit 77) +ev_type_mouse)))

;a hand on the picture: pressed, held as it moves, another button too, and off it
(defclass Av-window () :nil (defmethod :event (msg) this))
(defq *window* (Av-window) stick :nil pressed 0 av_hand (lambda (type buttons)
	(defq handed (app-pointer (setf-> (av-event type 77) (+ev_msg_mouse_buttons buttons) (+ev_msg_mouse_rx 320) (+ev_msg_mouse_ry 240))))
	(cat handed (list (if stick :t) pressed))))
(assert-list-eq "what is newly pressed and what is held, where it is, and off the picture none of it" '((1 1 :t 1) (0 1 :t 1) (4 5 :t 5) (0 0 :nil 0))
	(list (av_hand +ev_type_mouse +button_left) (av_hand +ev_type_mouse +button_left) (av_hand +ev_type_mouse (+ +button_left +button_right)) (av_hand +ev_type_exit 0)))

;the keys held
(defun av-key (type key) (setf-> (str-alloc +ev_msg_key_size) (+ev_msg_type type) (+ev_msg_key_scode key)))
(assert-list-eq "key-event?: a key down, a key up, the pointer" '(:t :t :nil)
	(list (app-key? (av-key +ev_type_key_down +sc_w)) (app-key? (av-key +ev_type_key_up +sc_w)) (app-key? (av-event +ev_type_mouse 77))))
(defq held (list))
(assert-list-eq "a key does its work as it goes down, not as it comes again, nor let go"
	(list +sc_w :nil +sc_m :nil +sc_w) (map (lambda ((type key)) (app-key-held (av-key type key)))
		(list (list +ev_type_key_down +sc_w) (list +ev_type_key_down +sc_w) (list +ev_type_key_down +sc_m)
			(list +ev_type_key_up +sc_w) (list +ev_type_key_down +sc_w))))
(assert-list-eq "held?: any of them" '(:t :t :nil) (list (app-held? +sc_m) (app-held? +sc_a +sc_w) (app-held? +sc_a +sc_s)))
(app-key-held (av-key +ev_type_key_up +sc_m))
(app-key-held (av-key +ev_type_key_up +sc_a))
(assert-list-eq "one let go is not, and one that never was does nothing" (list +sc_w) held)

;how many a second
(defq frames 30 since (- (pii-time) 500000))
(assert-true "not said within the second" (not (app-frame-rate :nil)))
(setq since (- (pii-time) (* 2 +second)))
(assert-true "30 in two seconds, 15 a second" (<= 14 (app-frame-rate :nil) 15))
(assert-list-eq "and counted from none again" '(0 :t) (list frames (< (- (pii-time) since) +second)))

;the clock of what is drawn
(defun av-ms (seconds) (n2i (* seconds 1000d)))
(defq began (- (pii-time) (* 5 +second)) frame_last (- (pii-time) 50000))
(bind '(av_dt av_now) (app-frame-clock :t))
(assert-true "how long since the last frame, and the clock" (and (<= 50 (av-ms av_dt) 100) (<= 4990 (av-ms av_now) 6000)))
(setq frame_last (- (pii-time) (* 3 +second)))
(assert-eq "a tenth of a second at the most" 0.1d (first (app-frame-clock :t)))
(defq av_was (second (app-frame-clock :t)))
(setq frame_last (- frame_last 1000000) began (- began 1000000))
(bind '(av_dt av_now) (app-frame-clock :nil))
(assert-list-eq "held, nothing moves, and the clock waits" (list 0d :t) (list
	av_dt
	(< (abs (- (av-ms av_now) (av-ms av_was))) 10)))

;the place kept as it goes
(defq kept "(1 2)" kept_at (pii-time) av_saves 0)
(defun av-save () (setq av_saves (inc av_saves) kept_at (pii-time)))
(app-place-keep '(3 4) (const av-save))
(assert-eq "not so soon" 0 av_saves)
(setq kept_at (- (pii-time) +app_keep_every 1))
(app-place-keep '(1 2) (const av-save))
(assert-list-eq "nor if it is where it was, and looked at again as long after" '(0 :t) (list av_saves (< (- (pii-time) kept_at) +second)))
(setq kept_at (- (pii-time) +app_keep_every 1))
(app-place-keep '(3 4) (const av-save))
(assert-eq "moved, it is kept" 1 av_saves)

;the music's button, of a music with songs
(enums +event +event_size (enum prev music next))
(defclass Av-music () :nil
	(def this :song :nil)
	(defmethod :title () (get :song this))
	(defmethod :start () (def this :song "a song") this)
	(defmethod :move (by) (def this :moved by) this)
	(defmethod :stop () (def this :song :nil) this))
(defclass Av-button () :nil
	(defmethod :set_text (text) (def this :text text) this))
(defclass Av-buttons () :nil
	(def this :kids (list (Av-button) (Av-button) (Av-button)))
	(defmethod :children () (get :kids this)))
(defq music (Av-music) *music* (Av-buttons) music_on :nil av_play (second (. *music* :children)))
(defun av-shows () (list (get :tip_text av_play) (get :text av_play) music_on))
(assert-eq "no song, nothing said of it" "" (app-music-status))
(assert-list-eq "the buttons every one has: the song before, the next, and none of another" '(:t -1 :t 1 :nil)
	(list (app-common +event_prev '()) (get :moved music) (app-common +event_next '()) (get :moved music) (app-common -1 '())))
(app-music-show)
(app-music-flip)
(assert-eq "a song on is said" ", a song" (app-music-status))
(assert-list-eq "pressed, it pauses" (list "pause" (num-to-utf8 +sym_media_pause) :t) (av-shows))
(app-music-flip)
(assert-list-eq "and again, it plays" (list "play" (num-to-utf8 +sym_media_play) :nil) (av-shows))
(app-music-flip)
(. music :stop)
(app-music-status)
(assert-eq "nor is it a pause once the music has ended by itself" "play" (first (av-shows)))

;what the canvas has on it, and what an app says it is making
(defun av-pixels ()
	; (av-pixels) -> str
	(canvas-save *canvas* "tests/scratch/av_hold.cpm" 32)
	(load "tests/scratch/av_hold.cpm"))

(defun av-making ()
	; (av-making) -> (what left)
	(setq av_asked (inc av_asked))
	(list "the things" av_left))

;what is up till the first frame needs a texture to be on show from, that a host with
;no GUI has none of
(cond
	((not ((ffi "service/gui/lisp_info")))
		(test-skip "the app's name up till there is a frame" "this host has no GUI"))
	(:t
		;the view before there is a frame: a canvas with a pixmap, drawn on, till
		;all is made
		(defq *window* (Window) *backdrop* (Backdrop) *canvas* (Canvas 320 180 1) size '(320 180) want size shown :nil)
		(. *window* :add_child (. *backdrop* :add_child *canvas*))
		(def *window* :border 0 :shadow 0 :paper +argb_black :hold_again :nil)
		(def *canvas* :hold_name "Av" :hold_by :nil :said_at 0)
		(. *canvas* :fill +argb_black)
		(defq av_black (av-pixels))
		(hold-show :nil)
		(defq av_named (av-pixels))
		(assert-true "its name is on it first" (nql av_named av_black))
		(hold-show :nil)
		(assert-true "drawn again it is the same, each star where it was" (eql (av-pixels) av_named))
		(def *canvas* :hold_by "By us")
		(hold-show :nil)
		(assert-true "and who it is by" (nql (setq av_named (av-pixels)) av_black))
		(def *canvas* :hold_by :nil)
		(hold-show :nil)
		(assert-true "or not" (nql (av-pixels) av_named))
		(def *canvas* :hold_by "By us")
		(hold-say "a thing")
		(defq av_said (av-pixels))
		(assert-true "then what is being made" (nql av_said av_named))
		;just said, however long this machine took to look at it
		(def *canvas* :said_at (pii-time))
		(hold-say "another thing")
		(assert-true "not again so soon" (eql av_said (av-pixels)))
		(def *canvas* :said_at 0)
		(hold-say "another thing")
		(assert-true "but then what is made now" (nql av_said (av-pixels)))

		;what is done to its window while it is busy, its loop not running yet: a size up
		;and down, by its title's buttons, and all else left for the app, in its order
		(defq zoom 0 av_sizes '((320 180) (480 270)) av_press (lambda (id) (mail-send (task-mbox) (setf-> (str-alloc +ev_msg_action_size) (+ev_msg_type +ev_type_action) (+ev_msg_target_id id))))
			av_left (lambda () (defq out (list)) (while (mail-poll (list (task-mbox))) (push out (getf (mail-read (task-mbox)) +ev_msg_target_id))) out))
		(def *window* :hold_name "Av" :hold_by "By us" :hold_sizes av_sizes)
		(def *canvas* :said_at 5 :opened_at 7)
		(each av_press (list +event_size +event_max +event_close))
		(hold-say "another thing")
		(assert-list-eq "a size up, asked for as it makes a thing, the rest is there for the app" (list '(1 480 270) (list +event_size +event_close)) (list
			(cat (list zoom) size)
			(av_left)))
		;its window held wider than the size down, as by a toolbar
		(def *window* :min_width 400)
		(av_press +event_min)
		(hold-events)
		(assert-list-eq "and down, the view as wide as the window is" '(0 400 180) (cat (list zoom) size))
		(undef *window* :min_width)
		(def *window* :hold_sizes :nil)
		(av_press +event_max)
		(hold-events)
		(assert-list-eq "but once its loop runs, that has them all" (list +event_max) (av_left))

		;the size changed while it is up: a canvas of the new size, all that was
		;said on it, up since the first was
		(defq av_last *canvas* av_big '(480 270))
		;its name and who it is by the window's, as (hold-open) has them
		(def *window* :hold_name "Av" :hold_by "By us")
		(def *canvas* :said_at 5 :opened_at 7)
		(setq want av_big)
		(hold-resize)
		(assert-list-eq "a canvas of the new size, the size there is, on show, the last gone, the render's, up since the first was" (list av_big av_big :t '(5 7)) (list
			(slice (. *canvas* :get_bounds) 2 4)
			size
			(and (not shown) (nql *canvas* av_last) (eql (get :on render) *canvas*)
			(= (length (. *backdrop* :children)) 1) (eql (first (. *backdrop* :children)) *canvas*) :t)
			(list (get :said_at *canvas*) (get :opened_at *canvas*))))
		(defq av_grown (av-pixels))
		;swapped, as a canvas saved is left other than one drawn on
		(.-> *canvas* (:fill +argb_black) (:swap +swap_write))
		(hold-show "another thing")
		(assert-true "what was said drawn to fit it" (eql av_grown (av-pixels)))
		(setq av_last *canvas*)
		(hold-resize)
		(assert-true "the same size, nothing" (eql *canvas* av_last))
		(setq want '(320 180))
		(hold-resize)
		(defq av_from (pii-time))
		(def *canvas* :opened_at (- (+ av_from 100000) +hold_name_least))
		(hold-done)
		(assert-list-eq "its name is up a while, however soon all is made, and no word of what was being made, as nothing is, all made, it has no pixmap" '(:t :t :t) (list
			(>= (- (pii-time) av_from) 100000)
			(not (get :hold_what *window*))
			(not (getf *canvas* +canvas_pixmap 0))))
		(setq want av_big av_last *canvas*)
		(hold-resize)
		(assert-true "nor is it made again of another size" (eql *canvas* av_last))
		(setq want size)
		(def *canvas* :said_at 0)
		(hold-say "nothing")
		(assert-eq "and says no more" 0 (get :said_at *canvas*))

		;running, it may have more to make
		(setq av_last *canvas*)
		(def *window* :hold_name "Av" :hold_by "By us")
		(hold-again)
		(hold-done)
		(assert-true "nothing made, its last frame stays" (eql *canvas* av_last))
		(hold-say "nothing")
		(assert-true "nor is there more to say after" (eql *canvas* av_last))
		(hold-again)
		(hold-say "more")
		(assert-list-eq "something made, a canvas to say it on, the render's from then on, on show, the last gone, the size there is" (list :t :t :t size) (list
			(and (nql *canvas* av_last) (getf *canvas* +canvas_pixmap 0) :t)
			(eql (get :on render) *canvas*)
			(and (not shown) (= (length (. *backdrop* :children)) 1) (eql (first (. *backdrop* :children)) *canvas*) :t)
			(slice (. *canvas* :get_bounds) 2 4)))
		(def *canvas* :said_at 0)
		(hold-say "another thing")
		(assert-true "as at its start, the name of the app its own" (nql (av-pixels) av_black))
		(setq av_from (pii-time))
		(hold-done)
		(assert-true "all made, no wait and no pixmap" (and (< (- (pii-time) av_from) 100000) (not (getf *canvas* +canvas_pixmap 0))))

		;held, and nothing changed: frames for a while, then none, the clock waiting
		(setq app_awake 0 began (- began +second) frame_last (- frame_last +second) av_was (- frame_last began))
		(assert-list-eq "a while on, it is still, and its clock has not moved" (list :t av_was) (list (app-still? :nil) (- frame_last began)))
		(app-wake)
		(assert-true "something changed, frames are given again" (not (app-still? :nil)))
		(setq app_awake 0)
		(assert-true "let go, it is not still" (not (app-still? :t)))
		;a frame of a new size that took longer than that while, and the same size again
		(setq want '(400 300))
		(app-canvas-new)
		(defq av_new *canvas*)
		(setq want (list 400 (+ 299 1)) app_awake 0)
		(app-canvas-new)
		(assert-list-eq "held, it goes on show as it comes, and the size there is makes no other" '(:t :t :t) (list
			(app-still? :nil)
			(eql *canvas* av_new)
			(and (not shown) (eql (first (. *backdrop* :children)) av_new) :t)))

		;a turn of the loop, the nodes drawing: the ladder is told what the last frame took on both sides and not the
		;tick, what is held is at its best, and is said once it is still, with the song
		(defq av_sets 0 av_drawn 0 frame_took 2000 due 0 *status* (Av-button) av_turn (lambda (going)
			(list (app-frame (# (list "" 0)) going (# (++ av_drawn))) (app-tick going av_ladder (pii-time) "held" (# (++ av_sets))) (get :text *status*))))
		(def *window* :tick_mbox av_timer)
		(. music :start)
		(setq app_awake 0 given 0 frames 0 since (pii-time))
		(av_turn :nil)
		(assert-list-eq "held, it is to be drawn at its best, so there are frames for a while" '(1 :t) (list av_sets (> app_awake 0)))
		(setq app_awake 0)
		(assert-list-eq "and still, no frame, and it is said" '((:nil :nil "held, max quality, a song") 0 1 (8000 700)) (list (av_turn :nil) av_drawn av_sets (get :told av_ladder)))
		(def render :out :t)
		(assert-list-eq "going, none while the last is out, and one when it is not" '(:nil :t 1) (list (first (av_turn :t)) (progn (def render :out :nil) (first (av_turn :t))) av_drawn))
		(assert-eq "and it is as it was before it was held, the once" 2 av_sets)
		(assert-true "it was given then, and how long it took is kept" (and (> given 0) (< frame_took 2000)))
		(. music :stop)
		(mail-timeout av_timer 0 0)

		;an app whose farm makes what it draws: (hold-on?) asked before each frame,
		;no wait in it, what is being made now and how many are left its to say
		(defq av_left 3 av_asked 0)
		(assert-true "nothing held, a frame is given, what is made not asked" (and (not (hold-up?)) (not (hold-on? (const av-making))) (= av_asked 0)))
		(setq av_last *canvas*)
		(hold-again)
		(setq began (- began +second) frame_last (- frame_last +second) av_was (- frame_last began))
		(assert-list-eq "held, none is, and the clock waits" (list :t av_was) (list (and (hold-up?) (hold-on? (const av-making))) (- frame_last began)))
		(setq app_awake 0)
		(assert-true "nor is it still, so it has its first frame though it opened held" (not (app-still? :nil)))
		(assert-true "its last frame still up, as it may all be kept" (eql *canvas* av_last))
		(def *window* :hold_from (- (pii-time) +hold_quiet 1))
		(assert-list-eq "not soon here, so said, on a canvas of its own" '(:t :t) (list
			(if (hold-on? (const av-making)) :t)
			(and (nql *canvas* av_last) (getf *canvas* +canvas_pixmap 0) :t)))
		(setq av_said (av-pixels) av_left 2 av_last *canvas*)
		(def *canvas* :said_at 0)
		(assert-list-eq "still held, with how many are left now" '(:t :t) (list
			(if (hold-on? (const av-making)) :t)
			(nql av_said (av-pixels))))
		(hold-again)
		(hold-say "another thing")
		(assert-true "held again while held is the one hold" (eql *canvas* av_last))
		(setq av_left 0)
		(def *canvas* :opened_at (pii-time))
		(assert-true "all come, its name is up a while yet" (hold-on? (const av-making)))
		(def *canvas* :opened_at 0)
		(assert-list-eq "then a frame is given, the hold over" '(:t :t) (list
			(not (hold-on? (const av-making)))
			(not (hold-up?))))
		(hold-again)
		(setq av_left 1)
		(hold-on? (const av-making))
		(def *window* :hold_at (- (pii-time) +hold_stuck 1))
		(assert-list-eq "no shaders were listed, none asked for" '() (get :got render))
		(def render :kind :gpu)
		(hold-ready '(("a" "b") ("c" "d" :none)))
		(assert-list-eq "a pair with the cull it is drawn with" '(("a" "b" :none)) (hold-culled :none '("a" "b")))
		(defq av_held (hold-on? (const av-making)))
		;the render busy with them, the timer alone still runs
		(def *window* :hold_from (- (pii-time) +hold_quiet 1))
		(setq frames 30 since (- (pii-time) (* 2 +second)))
		(assert-list-eq "none counted while waiting" '(:nil 0) (list (app-frame-rate (hold-up?)) frames))
		(assert-eq "what the GPU is building is said while it builds it" "the shaders, 4 to go" (get :hold_what *window*))
		(assert-true "held for its shaders" (and av_held (hold-on? (const av-making))))
		(assert-list-eq "all asked for, with the render's own and the mean's, some at a time" '(4 2) (get :got render))
		(def render :last (- (pii-time) +second 1))
		(def *window* :hold_at (pii-time))
		(hold-on? (const av-making))
		(assert-list-eq "and the child kept at work while there is more to make" '(4 2 1) (get :got render))
		(def *window* :hold_at (- (pii-time) +hold_stuck 1))
		(assert-list-eq "nor does one that never comes hold it for ever, and it is over" '(:t :t) (list
			(not (hold-on? (const av-making)))
			(not (hold-up?))))
		;no GPU, and nothing left to make
		(def render :kind :cpu)
		(hold-again)
		(hold-say "a last thing")
		(setq av_left 0 av_said (av-pixels))
		(def *canvas* :opened_at 0)
		(assert-list-eq "with no GPU it is held for good, and said why" '(:t :t) (list
			(if (hold-on? (const av-making)) :t)
			(nql av_said (av-pixels))))))

;a name too wide for the view in a smaller font, one that is not as asked
(defun av-fits (text high most)
	; (av-fits text high most) -> width
	(* 2 (first (font-glyph-bounds (hold-fit +hold_bold text high most) text))))
(assert-list-eq "a name there is room for, its font as asked, one too wide, as wide as there is room for, near enough" (list (av-fits "Av" 40 10000) :t) (list
	(av-fits "Av" 40 (av-fits "Av" 40 10000))
	(<= 180 (av-fits "By us and all of them" 40 200) 200)))

;what is being made in as many lines as its width wants, broken at a comma
;first, then between words
(defq av_font (create-font "fonts/OpenSans-Regular.ctf" 20) av_text "making the road, the trees and the land, 291 to go")
(defun av-wide (text)
	; (av-wide text) -> width
	(* 2 (first (font-glyph-bounds av_font text))))
(assert-list-eq "room for it all, one line, not quite, broken at its last comma, a part of it too wide, between words, a word too wide, on its own" (list (list av_text) '("making the road, the trees and the land," "291 to go") '("making the" "road," "the trees" "and the" "land," "291 to go") '("a" "making" "a")) (list
	(hold-lines av_font av_text (av-wide av_text))
	(hold-lines av_font av_text (dec (av-wide av_text)))
	(hold-lines av_font av_text (av-wide "making the"))
	(hold-lines av_font "a making a" (av-wide "mak"))))

;the bars of tools, a label and what it is of, and others, one of which likes to begin a row, over a list that has not
;been told yet what its items are
(defun av-rows (&rest wides)
	; (av-rows wide ...) -> ((num ...) ...)
	(map (lambda (wide) (app-bars-fold wide) (map (# (length (. %0 :children))) (. *bars* :children))) wides))
(ui-window *window* ()
	(ui-app-bars
		(ui-label _ (:text "" :min_width 100))
		(ui-flow _ (:min_width 50 :min_height 10))
		(ui-flow _ (:min_width 150 :min_height 10))
		(ui-flow _ (:min_width 150 :min_height 10))
		(ui-flow av_likes (:min_width 150 :min_height 10)))
	(ui-items _ ()))
(assert-list-eq "one row if it fits, no more than it needs and those as wide as each other, a label by what it is of, and one again" '((5) (3 2) (2 1 1 1) (5))
	(av-rows 1000 460 290 1000))
(def av_likes :row_start :t)
(assert-list-eq "broken where it is liked, if that is wide enough" '((5) (4 1) (3 2)) (av-rows 1000 460 310))
