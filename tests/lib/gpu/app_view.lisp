(report-header "GPU: the window of an app a render draws, lib/gpu/app_view.inc")

(import "gui/lisp.inc")
(import "lib/consts/numbers.inc")
(import "lib/consts/scodes.inc")
(import "lib/gpu/app_view.inc")

;a render, busy or not, drawing with the GPU or the nodes, and a ladder
;that keeps what it is told
(defclass Av-render () :nil
	(def this :kind :gpu :out :nil :took 700 :ticks 0)
	(defmethod :busy () (get :out this))
	(defmethod :tick () (def this :ticks (inc (get :ticks this))) this))
(defclass Av-ladder () :nil
	(defmethod :frame (cpu gpu) (def this :told (list cpu gpu)) this))
(defq render (Av-render) av_ladder (Av-ladder) given 0 due 0 size '(640 480))

;how long a frame is given
(assert-eq "as long as it took, the GPU drawing it" 1000 (frame-pace 1000 4))
(def render :kind :cpu)
(assert-eq "four times it, the nodes drawing it" 4000 (frame-pace 1000 4))

;when the next is due
(assert-true "one given long ago is" (frame-due? 1000 4))
(def render :out :t)
(assert-true "not while it is out" (not (frame-due? 1000 4)))
(def render :out :nil)
(setq given (+ (pii-time) 1000000))
(assert-true "nor before its tick" (not (frame-due? 0 4)))
(setq given (- (pii-time) (* 2 +timer_rate)))
(assert-true "two ticks on it is" (frame-due? 0 4))
(assert-true "but not if it takes longer than that" (not (frame-due? 1000000 4)))

;the tick
(defq av_timer (mail-mbox) av_at (+ (pii-time) 10000000))
(setq due av_at)
(frame-tick 1000 4 av_ladder av_timer)
(assert-eq "the next is a tick on from when this one was due" (+ av_at +timer_rate) due)
(assert-list-eq "the ladder told of both" '(4000 700) (get :told av_ladder))
(assert-eq "the render looks round" 1 (get :ticks render))
(frame-tick 1000000 4 av_ladder av_timer)
(assert-eq "or as long as the frame is given" (+ av_at +timer_rate 4000000) due)
(setq due 0)
(frame-tick 0 4 av_ladder av_timer)
(assert-true "one late is not made up for" (<= 0 (- (pii-time) due) 1000000))
(mail-timeout av_timer 0 0)

;the pointer as a stick
(defun av-stick (x y)
	(view-stick (setf-> (str-alloc +ev_msg_mouse_size) (+ev_msg_mouse_rx x) (+ev_msg_mouse_ry y))))
(assert-list-eq "the middle is none" (list +double_0 +double_0) (av-stick 320 240))
(assert-list-eq "the top left is -1 1" (list +double_-1 +double_1) (av-stick 0 0))
(assert-list-eq "half way to the right, half way down" (list +double_1/2 +double_-1/2) (av-stick 480 360))

;Esc as the button that runs and holds
(defun av-key (type scode)
	(view-event (setf-> (str-alloc +ev_msg_key_size) (+ev_msg_target_id 7) (+ev_msg_type type) (+ev_msg_key_scode scode)) 99))
(assert-list-eq "Esc is the button once a press, its repeats and its let go are not" '(99 7 7 7 99)
	(map (# (av-key %0 +sc_escape)) (list +ev_type_key_down +ev_type_key_down +ev_type_key_down +ev_type_key_up +ev_type_key_down)))
(assert-eq "another key is what it was" 7 (av-key +ev_type_key_down +sc_w))
(assert-eq "and so is the pointer" 7 (view-event (setf-> (str-alloc +ev_msg_mouse_size) (+ev_msg_target_id 7) (+ev_msg_type +ev_type_mouse)) 99))

;the music's button, of a music with songs
(defclass Av-music () :nil
	(def this :song :nil)
	(defmethod :title () (get :song this))
	(defmethod :start () (def this :song "a song") this)
	(defmethod :stop () (def this :song :nil) this))
(defclass Av-button () :nil
	(defmethod :set_text (text) (def this :text text) this))
(defclass Av-buttons () :nil
	(def this :kids (list (Av-button) (Av-button) (Av-button)))
	(defmethod :children () (get :kids this)))
(defq music (Av-music) *music* (Av-buttons) music_on :nil av_play (second (. *music* :children)))
(defun av-shows () (list (get :tip_text av_play) (get :text av_play) music_on))
(music-show)
(assert-list-eq "off, it plays" (list "play" (num-to-utf8 +sym_media_play) :nil) (av-shows))
(music-flip)
(assert-list-eq "pressed, it pauses" (list "pause" (num-to-utf8 +sym_media_pause) :t) (av-shows))
(music-flip)
(assert-list-eq "and again, it plays" (list "play" (num-to-utf8 +sym_media_play) :nil) (av-shows))
