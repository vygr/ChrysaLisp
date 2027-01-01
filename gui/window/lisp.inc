;;;;;;;;;;;;;;;
; window widget
;;;;;;;;;;;;;;;

(import "././scroll/lisp.inc")
(import "././textfield/lisp.inc")

(defun window-aspect (x y x1 y1 mode cw ch aw ah min_w min_h)
	; (window-aspect x y x1 y1 mode cw ch aw ah min_w min_h) -> (x y x1 y1)
	;where a window being dragged goes for a view of it to stay aw to ah. cw
	;and ch are how much bigger the window is than the view. mode is the drag's,
	;the edges held, bits of +drag. A side held says how
	;big, the top or the bottom only if no side is, and the far edges stay put
	(defq w (- x1 x) h (- y1 y))
	(if (bits? mode +drag_left +drag_right)
		(setq h (+ ch (/ (* (- w cw) ah) aw)))
		(setq w (+ cw (/ (* (- h ch) aw) ah))))
	(when (or (< w min_w) (< h min_h))
		(setq w (max min_w (+ cw (/ (* (- min_h ch) aw) ah)))
			h (+ ch (/ (* (- w cw) ah) aw))))
	;a top or left edge that moves is not taken off the screen, it stops at
	;its edge and the other way is cut to keep the shape: the title, its
	;buttons and the drag are always there to be had
	(and (bits? mode +drag_top) (< y1 h)
		(setq h y1 w (+ cw (/ (* (- h ch) aw) ah))))
	(and (bits? mode +drag_left) (< x1 w)
		(setq w x1 h (+ ch (/ (* (- w cw) ah) aw))))
	(if (bits? mode +drag_left) (setq x (- x1 w)))
	(if (bits? mode +drag_top) (setq y (- y1 h)))
	(list x y (+ x w) (+ y h)))

(defun action-failed (err)
	; (action-failed err)
	;an action's error, told of: printed. An app or a test may have its own,
	;it is looked up as it is called
	(prin err) (print))

(defun window-action (&rest action)
	; (window-action func [arg ...]) -> val | :t
	;an action of an app that says nothing of its own, (dispatch-action): an
	;error is told of by (action-failed), and the app goes on
	(catch (eval action) (progn ((get 'action-failed) %0) :t)))

(defclass Window () (View)
	; (Window) -> window
	(def this :child :nil :last_buttons 0 :is_window :t :resizable :t
		:drag_mode 0 :drag_offx 0 :drag_offy 0 :zoom 1.0)

	(defmethod :draw ()
		; (. window :draw) -> window
		(bind '(w h) (. this :get_size))
		(defq radius (ifn (get :border_radius_window this) 0))
		(cond ((> radius 0)
			;a soft shadow that falls a little below it, and a round box
			(. this :ctx_skin :border_skin_window 1 radius (get :paper this) 0 0 w h
				+flag_location_all (get :shadow this) (ifn (get :shadow_dark this) 0x48)))
		(:t
		;panel
		(. this :ctx_panel (get :paper this) 1 (get :border this)
			(defq shadow (get :shadow this)) shadow (- w (* shadow 2)) (- h (* shadow 2)))
		;shadow
		(defq col 0x80000000)
		(while (and (/= col 0) (>= (-- shadow) 0))
			(.-> this (:ctx_set_color col) (:ctx_box shadow shadow (- w (* shadow 2)) (- h (* shadow 2))))
			(setq col (logand 0xff000000 (+ (>> col 1) (>> col 4)))))))
		this)

	(defmethod :add_child (child)
		; (. window :add_child child) -> window
		(if (defq old_child (get :child this))
			(. old_child :sub))
		(lower :child)
		(. this :add_back child))

	(defmethod :constraint ()
		; (. window :constraint) -> (width height)
		(raise :border :shadow :child)
		(bind '(w h) (. child :get_constraint))
		(list (+ (* (+ shadow border) 2) (max w (ifn (def? :min_width this) 0)))
			(+ (* (+ shadow border) 2) (max h (ifn (def? :min_height this) 0)))))

	(defmethod :layout ()
		; (. window :layout) -> window
		(raise :border :shadow :child)
		;position any child
		(bind '(w h) (. this :get_size))
		(when child
			(. child :set_bounds (+ border shadow) (+ border shadow)
				(- w (* 2 (+ border shadow))) (- h (* 2 (+ border shadow)))))
		(. this :mark_solid))

	(defmethod :solid ()
		; (. window :solid) -> :nil | :t | (x y width height radius location)
		;all but its shadow, and its corners if they are round
		(raise :shadow (radius (ifn (get :border_radius_window this) 0)))
		(bind '(w h) (. this :get_size))
		(cond
			((not (view-solid? (get :paper this))) :nil)
			((= shadow radius 0) :t)
			((list shadow shadow (- w shadow shadow) (- h shadow shadow) radius +flag_location_all))))

	(defmethod :drag_mode (rx ry)
		; (. window :drag_mode rx ry) -> (drag_mode drag_offx drag_offy)
		(ifn (get :resizable this)
			'(0 0 0)
			(bind '(w h) (. this :get_size))
			(raise :border :shadow (drag_mode 0 drag_offx 0 drag_offy 0))
			(if (< rx (+ border shadow))
				(setq drag_mode (+ drag_mode +drag_left) drag_offx rx))
			(if (< ry (+ border shadow))
				(setq drag_mode (+ drag_mode +drag_top) drag_offy ry))
			(if (>= rx (- w border shadow))
				(setq drag_mode (+ drag_mode +drag_right) drag_offx (- rx w)))
			(if (>= ry (- h border shadow))
				(setq drag_mode (+ drag_mode +drag_bottom) drag_offy (- ry h)))
			(list drag_mode drag_offx drag_offy)))

	(defmethod :mouse_down (event)
		; (. window :mouse_down event) -> window
		(bind '(drag_mode drag_offx drag_offy)
			(. this :drag_mode (getf event +ev_msg_mouse_rx) (getf event +ev_msg_mouse_ry)))
		(lower :drag_mode :drag_offx :drag_offy)
		this)

	(defmethod :mouse_move (event)
		; (. window :mouse_move event) -> window
		(when (/= (get :drag_mode this) 0)
			(raise :drag_mode :drag_offx :drag_offy
				(ax (getf event +ev_msg_mouse_x) ay (getf event +ev_msg_mouse_y)))
			(bind '(x y x1 y1) (. this :get_bounds))
			(bind '(w h) (. this :pref_size))
			(setq x1 (+ x x1) y1 (+ y y1))
			(if (bits? drag_mode +drag_left)
				(setq x (min (- ax drag_offx) (- x1 w))))
			(if (bits? drag_mode +drag_top)
				(setq y (min (- ay drag_offy) (- y1 h))))
			(if (bits? drag_mode +drag_right)
				(setq x1 (max (- ax drag_offx) (+ x w))))
			(if (bits? drag_mode +drag_bottom)
				(setq y1 (max (- ay drag_offy) (+ y h))))
			;a view of it that is to keep its shape
			(when (defq view (def? :aspect_view this))
				(bind '(aw ah) (get :aspect this))
				(bind '(ww wh) (. this :get_size))
				(bind '(vw vh) (. view :get_size))
				(bind '(x y x1 y1) (window-aspect x y x1 y1 drag_mode
						(- ww vw) (- wh vh) aw ah w h)))
			(.-> this (:change_dirty x y (- x1 x) (- y1 y)) :emit)))

	(defmethod :theme (name)
		; (. window :theme name) -> window
		;the theme of the desktop is now this one, lib/gui/theme.inc. The
		;user's *env* has its look, the screen has it already, and each view
		;given a variant finds it again, (view-resolve). A symbol font given
		;by hand, not by its variant, is found by which font it is. What an
		;app made with a value of its own is left as it is. Then the window is
		;laid out again and drawn
		(raise :border :shadow)
		(defq views (. this :flatten) swaps (env-theme name) edge (+ (abs border) shadow))
		(view-resolve this)
		(when (nempty? swaps)
			(each (lambda (view)
					(when (and (def? :font view) (not (find :font (ifn (def? :variants view) '()))))
						(defq font (get :font view))
						(some (lambda ((old new)) (if (eql font old) (def view :font new))) swaps)))
				views))
		;what is within its edge stays where it was and the size it was, or as
		;big as it now has to be
		(raise :border :shadow (wider (- (+ (abs border) shadow) edge)))
		(bind '(x y w h) (. this :get_bounds))
		(bind '(pw ph) (. this :pref_size))
		(setq x (- x wider) y (- y wider) w (max pw (+ w wider wider)) h (max ph (+ h wider wider)))
		(unless (get :resizable this) (setq w pw h ph))
		;and the app told, as of a window sized by hand, what is in it may have
		;a new size: a vdu has to count its columns and rows again
		(.-> this (:change_dirty x y w h :t) :emit))

	(defmethod :event (event)
		; (. window :event event) -> window
		(defq target (. this :find_id (getf event +ev_msg_target_id))
			type (getf event +ev_msg_type))
		;an app that has no use of its own for a new theme passes the event
		;on to here, as it does any it does not know, and the window does
		;its part, the fonts of its symbols. One that has acts on
		;+event_theme itself, and calls :theme, or not, as it sees fit
		(and (= type +ev_type_action) (= (getf event +ev_msg_target_id) +event_theme)
			(. this :theme (slice event +ev_msg_theme_name -1)))
		(when target
			(cond
				((= type +ev_type_mouse)
					;so what state are we in ?
					(defq buttons (getf event +ev_msg_mouse_buttons))
					(cond
						((/= 0 (get :last_buttons this))
							;was down previously
							(cond
								((/= 0 buttons)
									;is down now, so move
									(if (defq fnc (.? target :mouse_move))
										(fnc target :mouse_move event)))
								(:t ;is not down now, so release
									(set this :last_buttons 0)
									(if (defq fnc (.? target :mouse_up))
										(fnc target :mouse_up event)))))
						(:t ;was not down previously
							(cond
								((/= 0 buttons)
									;is down now, so first down. Who pressed it is
									;kept on it, (id kind buttons), for an app
									;whose devices drive it
									(set this :last_buttons buttons)
									(def target :pressed_by (list 0 :mouse buttons))
									(if (defq fnc (.? target :mouse_down))
										(fnc target :mouse_down event)))
								(:t ;is not down now, so hover
									(if (defq fnc (.? target :mouse_hover))
										(fnc target :mouse_hover event)))))))
				((= type +ev_type_pointer)
					;a pen or a finger. A view that takes pointers is given
					;it. For one that does not, the first pointer that
					;touches is its mouse: down, moves, and up, till it
					;lifts. Its button is a pen's barrel's if one is held,
					;else the left
					(cond
						((defq fnc (.? target :pointer)) (fnc target :pointer event))
						(:t (defq id (getf event +ev_msg_pointer_id) held (getf event +ev_msg_pointer_buttons)
								touching (/= (getf event +ev_msg_pointer_contact) 0)
								buttons (cond
									((not touching) 0)
									((bits? held +button_right) +button_right)
									((bits? held +button_middle) +button_middle)
									(+button_left))
								acting (get :pointer_id this)
								mouse (setf-> (str-alloc +ev_msg_mouse_size)
									(+ev_msg_type +ev_type_mouse)
									(+ev_msg_target_id (getf event +ev_msg_target_id))
									(+ev_msg_mouse_buttons buttons)
									(+ev_msg_mouse_count 1)
									(+ev_msg_mouse_x (getf event +ev_msg_pointer_x))
									(+ev_msg_mouse_y (getf event +ev_msg_pointer_y))
									(+ev_msg_mouse_rx (getf event +ev_msg_pointer_rx))
									(+ev_msg_mouse_ry (getf event +ev_msg_pointer_ry))))
							(cond
								((and (not acting) touching)
									(def this :pointer_id id)
									(def target :pressed_by (list id
											(gui-pointer-kind event)
											buttons))
									(if (defq fnc (.? target :mouse_down)) (fnc target :mouse_down mouse)))
								((and acting (= acting id) touching)
									(if (defq fnc (.? target :mouse_move)) (fnc target :mouse_move mouse)))
								((and acting (= acting id))
									(def this :pointer_id :nil)
									(if (defq fnc (.? target :mouse_up)) (fnc target :mouse_up mouse)))))))
				((= type +ev_type_key_down)
					(if (defq fnc (.? target :key_down))
						(fnc target :key_down event)))
				((= type +ev_type_key_up)
					(if (defq fnc (.? target :key_up))
						(fnc target :key_up event)))
				((= type +ev_type_wheel)
					(and target (setq target (. target :wheel_view))
						(. target :mouse_wheel event)))
				((= type +ev_type_enter)
					(if (defq fnc (.? target :mouse_enter))
						(fnc target :mouse_enter event)))
				((= type +ev_type_exit)
					(if (defq fnc (.? target :mouse_exit))
						(fnc target :mouse_exit event)))
				((= type +ev_type_action)
					(if (defq fnc (.? target :action))
						(fnc target :action event)))))
		this)

	(defmethod :open (&optional place)
		; (. window :open [place]) -> window
		;on the screen, at the front, the size it wants where view-locate says,
		;its border and shadow free to be off the screen, so one as big as
		;the screen has all within them on it, not made smaller by them.
		;One that has placed itself, a place of its own to go back to, says
		;:here, and one for the middle of the screen, not where the pointer
		;is, :middle
		(unless (find place '(:here :middle))
			(bind '(w h) (. this :want_size))
			(bind '(x y w h) (view-locate w h place (+ (abs (get :border this)) (get :shadow this))))
			(. this :change x y w h))
		(gui-add-front-rpc this)
		(if (eql place :middle) (. this :middle))
		this)

	(defmethod :middle ()
		; (. window :middle) -> window
		;the least size it can be, in the middle of the desktop it is on. One
		;opened there does it again as the desktop is sized, +event_layout
		(bind '(w h) (. this :pref_size))
		(bind '(pw ph) (. (penv this) :get_size))
		(. this :change_dirty (/ (- pw w) 2) (/ (- ph h) 2) w h))

	(defmethod :close ()
		; (. window :close) -> window
		;off the screen, as :open put it on
		(gui-sub-rpc this)
		this)

	(defmethod :fit (&optional flag)
		; (. window :fit [flag]) -> window
		;the size it would have, where it is, as far as the screen lets it
		(bind '(x y w h) (apply view-fit (cat (. this :get_pos) (. this :want_size))))
		(. this :change_dirty x y w h flag))

	(defmethod :tip (event)
		; (. window :tip event) -> window
		;a view's time for showing its tip has come, the mail of its timer
		(if (defq view (. this :find_id (getf event +mail_timeout_id)))
			(. view :show_tip))
		this)

	(defmethod :typing (event)
		; (. window :typing event) -> :nil | :t
		;is an event a key of a text field, one that is typed in it: that is the
		;field's alone, whatever an app does with its keys. A key let go is
		;sent where its press was, so none is left held
		(defq type (getf event +ev_msg_type))
		(and (or (= type +ev_type_key_down) (= type +ev_type_key_up))
			(Textfield? (. this :find_id (getf event +ev_msg_target_id)))
			:t))

	(defmethod :dispatch (event)
		; (. window :dispatch event) -> :t | :nil
		; standard action and keyboard event dispatching
		(defq id (getf event +ev_msg_target_id)
			dispatch_fnc (ifn (get 'dispatch-action) window-action) insert_fnc (get 'action-insert)
			emap (get '*event_map*) kcmap (get '*key_map_control*)
			ksmap (get '*key_map_shift*) kmap (get '*key_map*))
		(cond
			((and emap (defq action (. emap :find id)))
				(dispatch_fnc action)
				:t)
			((and (= (getf event +ev_msg_type) +ev_type_key_down)
					(not (. this :typing event))
					(> (getf event +ev_msg_key_scode) 0))
				(bind '(key mod) (getf-> event +ev_msg_key_key +ev_msg_key_mod))
				(cond
					((bits? mod +ev_key_mod_control +ev_key_mod_alt +ev_key_mod_meta)
						(when (and kcmap (defq action (. kcmap :find key)))
							(dispatch_fnc action)
							:t))
					((bits? mod +ev_key_mod_shift)
						(cond
							((and ksmap (defq action (. ksmap :find key)))
								(dispatch_fnc action)
								:t)
							((<= (ascii-code " ") key (ascii-code "~"))
								(if insert_fnc (dispatch_fnc insert_fnc (char key)))
								:t)))
					((and kmap (defq action (. kmap :find key)))
						(dispatch_fnc action)
						:t)
					((<= (ascii-code " ") key (ascii-code "~"))
						(if insert_fnc (dispatch_fnc insert_fnc (char key)))
						:t))))))
