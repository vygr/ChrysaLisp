(defq _ (env))
;import into the shared boot env of this node !
(defq _ *root_env*)
;import the GUI system, and what the apps share, in dependency order to
;keep machine stack usage small
(import "lib/files/files.inc" _)
(import "./shared.inc" _)
(env-resize +gui_shared_buckets _)
(reach (# (import %0 _)) (files-all-depends +gui_shared :nil 40))
(undef (env) '_)
(task-slice)

;proceed as normal now we have the root or GUI env loaded up
(import "sys/pii/lisp.inc")
(import "././net/app.inc")
(import "usr/env.inc")
(import (get :keyboard_map *env*))
(import "./struct.inc")
(import "./actions.inc")
(import "lib/text/searching.inc")
(import "lib/gui/desktop.inc")

(enums +select 0
	(enum main timer mouse))

;the pictures of the mouse, a frame each of media/images/mice.cpm, one
;under another: an arrow, a plus, the bar of text, an hour glass, the
;arrows both ways an edge or a corner is dragged, slant_up the way /
;goes and slant_down the way \ does, a hand, and the arrows of a move
(enums +mouse_type 0
	(enum arrow plus text wait slant_up slant_down slant_down_2 slant_up_2
		up_down up_down_2 across across_2 hand move))

;stack frame callbacks on the GUI thread from :draw method etc !!!
(setq *stack_frame* (list))

;frame rate
(defq +rate (/ +second 60)
	;the least time the apps on this node are left between two GUI frames
	+min_gap (/ +second 240)
	;how long the host window is let be a size before that is kept
	+desktop_still +second)

(defun mouse-type (view)
	;the picture of the mouse, by the view it is on
	(if view
		(defq mouse_type (case (pop (. view :type_of))
				(:Title +mouse_type_move)
				((:Vdu :Textfield) +mouse_type_text)
				(:Slider +mouse_type_hand)
				(:Window
					(case (if (= *mouse_buttons* 0)
							(first (. view :drag_mode (- *mouse_x* (getf view +view_ctx_x 0))
									(- *mouse_y* (getf view +view_ctx_y 0))))
							(get :drag_mode view))
						((+drag_left +drag_right) +mouse_type_across)
						((+drag_top +drag_bottom) +mouse_type_up_down)
						((+drag_left_top +drag_right_bottom) +mouse_type_slant_down)
						((+drag_right_top +drag_left_bottom) +mouse_type_slant_up)
						(:t +mouse_type_arrow)))
				(:t +mouse_type_arrow)))
		(defq mouse_type +mouse_type_arrow))
	(when (or (/= *mouse_x* *old_mouse_x*)
			(/= *mouse_y* *old_mouse_y*)
			(/= *mouse_type* mouse_type))
		(setq *old_mouse_x* *mouse_x* *old_mouse_y* *mouse_y* *mouse_type* mouse_type)
		(bind '(w h) (. *mouse* :pref_size))
		(def *mouse* :offset_x 0 :offset_y (* mouse_type w -1))
		(bind '(hx hy) (case mouse_type (+mouse_type_arrow '(0 0)) (+mouse_type_hand '(6 0)) (:t '(8 8))))
		(. *mouse* :change_dirty (- *mouse_x* hx) (- *mouse_y* hy) w w)))

(defun dispatch (msg type)
	(and (defq action (. *event_map* :find type)) (action)))

(defun close-app (child)
	;send quit action to a GUI app
	;close is one of the events every app has, service/gui/lisp.inc
	(and (nql child *mouse*) (defq mbox (. child :find_owner))
		(mail-send mbox (action-msg +event_close (. child :get_id)))))

(defun desktop-settle (still)
	; (desktop-settle still)
	;the host window's new size kept, once it has been that for so long
	(when (and *desktop_new* (>= (- (pii-time) *desktop_time*) still))
		(if (nql (str *desktop_new*) (str *desktop_size*))
			(desktop-keep (get :home *env*) (setq *desktop_size* *desktop_new*)))
		(setq *desktop_new* :nil)))

(defun close-apps (quit)
	;send quit action to all GUI apps
	(each (const close-app) (screen-children))
	;run login app or quit ?
	(if quit
		(setq *quitting* :t)
		(open-child "apps/system/login/app.lisp" +kn_call_pin)))

(defun window-title (window)
	; (window-title window) -> :nil | str
	;the text of the title nearest the top of a window, a level at a time,
	;as a widget in it, the Files of the Docs app, can have a title bar too
	(defq todo (list window) i -1 out :nil)
	(while (and (not out) (< (++ i) (length todo)))
		(if (Title? (defq v (elem-get todo i)))
			(setq out (get :text v))
			(each (# (push todo %0)) (. v :children))))
	out)

(defun find-window (want)
	; (find-window want) -> :nil | window
	;the window whose title has want in it, or the screen if want is empty
	(defq out (if (empty? want) *screen*))
	(each (lambda (child)
			(and (not out) (defq title (window-title child)) (found? title want)
				(setq out child)))
		(screen-children))
	out)

(defun view-asked (title key value)
	; (view-asked title key value) -> view | str
	;the window of that title, or the view in it whose key has that value, if
	;a key is given, or why there is none
	(cond
		((not (defq view (find-window title))) "no window of that title")
		((empty? key) view)
		((ui-find view (sym (cat ":" key)) value))
		((cat "no " key " of " value " in it"))))

(defun widget-tree (request)
	; (widget-tree request) -> str
	;the reply to a tree: (title key value depth keys), as gui-tree-rpc
	;sends them, the tree as text, or why there is none
	(bind '(title key value depth keys) (first (read (string-stream request))))
	(cond
		((str? (defq view (view-asked title key value))) view)
		(:t (defq out (string-stream (cat "")))
			(ui-save out view (if (>= depth 0) depth) (if (nempty? keys) keys))
			(str out))))

(defun locate (request)
	; (locate request) -> str
	;the reply to a locate: (title key value), as gui-locate-rpc sends
	;them, where that view is on the screen, and the part of it that can be
	;seen, inside all it is in, (x y w h sx sy sw sh), or why it is not.
	;With front the window is put in front first, as a click on it would
	(bind '(title key value front) (first (read (string-stream request))))
	(and front (defq view (find-window title)) (nql view *screen*)
		(.-> view :to_front (:set_flags +view_flag_dirty_all +view_flag_dirty_all)))
	(cond
		((str? (defq view (view-asked title key value))) view)
		((eql view *screen*) (str (cat (. view :get_bounds) (. view :get_bounds))))
		(:t (bind '(x y w h) (. *screen* :get_relative view))
			(defq sx x sy y sx1 (+ x w) sy1 (+ y h) p view)
			(while (nql (setq p (penv p)) *screen*)
				(bind '(px py pw ph) (. *screen* :get_relative p))
				(setq sx (max sx px) sy (max sy py) sx1 (min sx1 (+ px pw)) sy1 (min sy1 (+ py ph))))
			(bind '(& & w0 h0) (. *screen* :get_bounds))
			(setq sx (max sx 0) sy (max sy 0) sx1 (min sx1 w0) sy1 (min sy1 h0))
			(if (or (<= sx1 sx) (<= sy1 sy))
				(cat (if (nempty? key) (cat key " of " value) "it") " is out of sight")
				(str (list x y w h sx sy (- sx1 sx) (- sy1 sy)))))))

(defun window-at (request)
	; (window-at request) -> str
	;the reply to an at: (x y), as gui-at-rpc sends it, the title of the
	;window in front at that place on the screen, "" if there is none
	(bind '(x y) (first (read (string-stream request))))
	(bind '(view &ignore) (. *screen* :hit_tree x y))
	(if (eql view *screen*) (setq view :nil))
	(while (and view (nql (penv view) *screen*)) (setq view (penv view)))
	(ifn (and view (window-title view)) ""))

(defun grab (want)
	; (grab want) -> str
	;what is on the screen, of the window whose title has want in it, of
	;all of it if want is empty, or of an area if want is one, "(x y w h)",
	;or "mouse w h", that big round the mouse, kept on the screen,
	;as the reply to a grab, a +gui_grab. Empty if there is no such
	;window, or it can not be read. The back buffer has the last frame
	(bind '(& & sw sh) (. *screen* :get_bounds))
	(defq area (cond
			((starts-with "mouse " want)
				(bind '(w h) (map! (const str-to-num) (list (split want " ")) 1 -1))
				(setq w (min w sw) h (min h sh))
				(list (max 0 (min (- sw w) (- *mouse_x* (/ w 2)))) (max 0 (min (- sh h) (- *mouse_y* (/ h 2)))) w h))
			((starts-with "(" want) (first (read (string-stream want))))
			((defq view (find-window want)) (. view :get_bounds))))
	(cond
		((not area) "")
		(:t (bind '(x y w h) area)
			;the part of it that is on the screen
			(defq x1 (min sw (+ x w)) y1 (min sh (+ y h)) x (max 0 x) y (max 0 y) w (- x1 x) h (- y1 y))
			(cond
				((or (<= w 0) (<= h 0)) "")
				((defq pixels (gui-read-screen x y w h)) (cat (setf-> (str-alloc +gui_grab_size) (+gui_grab_w w) (+gui_grab_h h)) pixels))
				((cat "not read " (str (list x y w h))))))))

(defun main ()
	;declare service and vars
	(defq select (task-mboxes +select_size)
		;said to every node of this system. An app finds the one of its own
		;node, (mail-here), its views are there; a grab or a tree of widgets
		;from a command takes that node's if it has one, (mail-service)
		service (mail-declare (task-mbox) "@Gui" "GUI Service 0.2")
		*running* :t *quitting* :nil *old_mouse_x* -1 *old_mouse_y* -1
		*mouse_type* +mouse_type_arrow *mouse_x* 0 *mouse_y* 0 *mouse_buttons* 0 *mouse_id* 0
		*mods* 0 *key_dispatch* (Fmap) *focus* :nil
		;the host window as it is kept, what it has been made since, and when
		*desktop_size* (desktop-size (get :home *env*) (get :window_width *env*) (get :window_height *env*))
		*desktop_new* :nil *desktop_time* 0)
	;init screen widget. It has the user's properties, which each window
	;finds what it does not set itself on, and then its own look, item 118
	(defq *screen* (Backdrop))
	(each (lambda ((key val)) (def *screen* key val)) (env-props))
	(def *screen* :style :grid :paper +argb_grey2 :ink +argb_grey1)
	(. (gui-init (. *screen* :change (get :window_x *env*) (get :window_y *env*) (first *desktop_size*) (second *desktop_size*))) :dirty_all)
	(gui-update 0 0 (if (third *desktop_size*) +gui_update_full 0))
	;init mouse widget
	(defq *mouse* (canvas-load "media/images/mice.cpm" 0))
	(setf *mouse* +view_owner_id (elem-get select +select_mouse) 0)
	(. *mouse* :set_flags +view_flag_at_front (const (+ +view_flag_solid +view_flag_at_front)))
	(. *screen* :add_front *mouse*)
	(mouse-type *screen*)
	;fire up the login app
	(open-child "apps/system/login/app.lisp" +kn_call_pin)
	(mail-timeout (elem-get select +select_timer) +rate 0)
	(while *running*
		(let* ((idx (mail-select select)) (msg (mail-read (elem-get select idx))))
			(case idx
				(+select_main	;main mailbox
					(bind '(cmd view owner reply) (getf-> msg
							+gui_rpc_type +gui_rpc_weak_view
							+gui_rpc_owner_id +gui_rpc_reply_id))
					;a view is an object of this node, by its address, only the
					;requests of a view have one. Another's weak ref is of the
					;sender's node, and a grab or a tree may be from another node
					(setq view (if (find cmd (list +gui_rpc_type_sub +gui_rpc_type_add_front +gui_rpc_type_add_back))
							(obj-ref view)))
					(case cmd
						(+gui_rpc_type_quit
							;quit all
							(close-apps :t))
						(+gui_rpc_type_logout
							;quit all, restart login
							(close-apps :nil))
						(+gui_rpc_type_sub
							;hide and sub view, if it is on the screen. One never shown
							;is on its app's own root, window-attach, and stays there
							(if (eql (penv view) *screen*) (.-> view :hide :sub)))
						(+gui_rpc_type_add_front
							;add view at front, all of it drawn: :to_front marks
							;it only if it moves, and it may be in front already
							(. view :set_owner owner)
							(. *screen* :add_back view)
							(.-> view :to_front (:set_flags +view_flag_dirty_all +view_flag_dirty_all))
							;an app that was still starting when the quit came
							(if *quitting* (close-app view)))
						(+gui_rpc_type_theme
							;the screen has the look of the theme, and every window is
							;told, each finds it again
							(defq name (slice msg +gui_rpc_size -1))
							(env-theme name)
							(each (lambda ((key val)) (def *screen* key val)) (env-props))
							(each (lambda (child)
									(if (defq to (. child :find_owner))
										(mail-send to (cat (action-msg +event_theme (. child :get_id)) name))))
								(screen-children))
							(. *screen* :set_flags +view_flag_dirty_all +view_flag_dirty_all))
						(+gui_rpc_type_add_back
							;add view at back
							(. view :set_owner owner)
							(. *screen* :add_back view)
							(. view :set_flags +view_flag_dirty_all +view_flag_dirty_all)
							(if *quitting* (close-app view)))
						(+gui_rpc_type_grab
							;what is on the screen, the reply
							(setq msg (grab (slice msg +gui_rpc_size -1))))
						(+gui_rpc_type_tree
							;the tree of widgets of a window, the reply
							(setq msg (widget-tree (slice msg +gui_rpc_size -1))))
						(+gui_rpc_type_owners
							;the task that has each window, the reply
							(setq msg (str (map (# (if (defq owner (. %0 :find_owner)) (hex-encode owner) ""))
										(filter (# (nql %0 *mouse*)) (screen-children))))))
						(+gui_rpc_type_at
							;the title of the window at a place, the reply
							(setq msg (window-at (slice msg +gui_rpc_size -1))))
						(+gui_rpc_type_locate
							;where a window or a view in it is, the reply
							(setq msg (locate (slice msg +gui_rpc_size -1))))
						(+gui_rpc_type_input
							;events as the host gives them, from a command, input,
							;dispatched as those are, then answered
							(defq in_events (slice msg +gui_rpc_size -1) in_at 0)
							(while (< in_at (length in_events))
								(defq msg (slice in_events in_at (setq in_at (+ in_at +gui_event_size))))
								(dispatch msg (getf msg +gui_event_type)))
							(setq msg "")))
					(mail-send reply msg))
				(+select_timer	;timer event
					(defq frame_start (pii-time))
					(gui-update *mouse_x* *mouse_y* 0)
					;dispatch events, roll up mouse motion
					(defq last_motion :nil)
					(while (defq msg (gui-event))
						(cond
							((= (defq type (getf msg +gui_event_type)) +gui_ev_mouse_motion)
								(setq last_motion msg))
							(:t (when last_motion
									(dispatch last_motion +gui_ev_mouse_motion)
									(setq last_motion :nil))
								(dispatch msg type))))
					(when last_motion
						(dispatch last_motion +gui_ev_mouse_motion))
					(desktop-settle +desktop_still)
					;remove orphans
					(each (# (unless (and (defq owner (. %0 :find_owner)) (mail-validate owner))
								(.-> %0 :hide :sub))) (defq children (screen-children)))
					;quit if no apps
					(and *quitting* (<= (length children) 1) (setq *running* :nil))
					;the next frame is due a frame time after this one began. But
					;an update can wait in the driver for the display, and if that
					;takes the whole frame time the next would be due at once. The
					;GUI runs above the apps on its node, so they would get no time
					;at all while the screen kept changing, a window being dragged
					;did not move till the mouse stopped. So they are left some, and
					;as long as the frame took: on a Raspberry Pi a present waits for
					;the display, 13 ms, however little changed, and a moving mouse
					;changes every frame
					(defq took (- (pii-time) frame_start))
					(mail-timeout (elem-get select +select_timer)
						(max +min_gap took (- +rate took)) 0)))))
	(desktop-settle 0)
	(setq service :nil)
	(mail-timeout (elem-get select +select_timer) 0 0)
	(each (# (. %0 :sub)) (screen-children))
	(setq *mouse* :nil *screen* :nil)
	;the GUI has quit, and so this node goes with it, a desktop is a node.
	;The rest of its session lives on while there is another desktop, or a
	;terminal, see funcs.sh; what it started that has neither goes with it.
	;That gives the node's other tasks a turn, so it comes before the GUI's
	;heap of rects goes, a task that touches a view is given one from it.
	;A desktop may have the mesh port of this machine, given it by the
	;member: it is handed back first, the member takes it now
	(mesh-hand-back)
	(node-leave)
	(gui-deinit)
	(pii-exit))
