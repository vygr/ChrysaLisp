;;;;;;;;;;;;;;;
; button widget
;;;;;;;;;;;;;;;

(import "././label/lisp.inc")

(defclass Tip (words) (Label)
	; (Tip words) -> tip
	;the words shown by a button the mouse rests on, with round corners and
	;no edge if the user's look has them
	(def this :text words :border 0 :border_radius (get :border_radius *env*) :border_pad (get :border_pad *env*)
		:flow_flags (bit-mask +flow_flag_down +flow_flag_align_hcenter +flow_flag_align_vcenter))
	(view-variant this :font :font_tip)
	(view-variant this :paper :paper_tip)
	(view-variant this :ink :ink_tip)

	(defmethod :constraint ()
		; (. tip :constraint) -> (width height)
		(bind '(w h) (.super this :constraint))
		(defq pad (ifn (get :border_pad this) 0))
		(list (+ w pad pad) (+ h pad)))

	(defmethod :draw ()
		; (. tip :draw) -> tip
		(bind '(w h) (. this :get_size))
		(if (> (defq radius (ifn (get :border_radius this) 0)) 0)
			(. this :ctx_skin :flat 0 radius (get :paper this) 0 0 w h)
			(.super this :draw)))

	(defmethod :solid ()
		; (. tip :solid) -> :t | :nil
		(and (<= (ifn (get :border_radius this) 0) 0) (view-solid? (get :paper this)))))

(defclass Button () (Label)
	; (Button) -> button
	;with :highlighted :t it is drawn brighter, as one that is on is
	(def this :state 1 :highlighted :nil)

	(defmethod :groups () :t)

	(defmethod :look ()
		; (. button :look) -> (drop face gap)
		;what it is drawn as, worked out the once for a :draw or a :layout.
		;drop is (kind argb) for one of a window's own, drawn as a picture,
		;else :nil. face is the colour of its face, 0 if it has none: its paper,
		;or if that is clear, one of a bar, the user's for a bar. gap is the
		;user's room round a group, 0 for one with neither
		(defq paper (get :paper this) unseen (= (logand (>>> paper 24) 0xff) 0))
		(cond
			((and unseen (def? :text this) (defq kind (. *skin_drops* :find (get :text this)))
					(/= (defq col (ifn (get kind this) 0)) 0))
				(list (list kind col) 0 (ifn (get :border_gap this) 0)))
			((or (= (get :border this) 0) (<= (ifn (get :border_radius this) 0) 0)) '(:nil 0 0))
			((= (defq face (if unseen (ifn (get :paper_bar this) 0) paper)) 0) '(:nil 0 0))
			((list :nil face (ifn (get :border_gap this) 0)))))

	(defmethod :constraint ()
		; (. button :constraint) -> (width height)
		;a picture has no words. Those of a button that may be one in another
		;theme are measured before it is laid out
		(bind '(drop face gap) (. this :look))
		(. (get :label_text this) :set_flags (if drop +view_flag_hidden 0) +view_flag_hidden)
		(cond
			(drop (list +skin_drop_room +skin_drop_room))
			(:t (bind '(w h) (.super this :constraint))
				;one with no border on a paper of its own is not given a label's pad,
				;and with round corners its words are laid out with one
				(and (= (get :border this) 0) (> (ifn (get :border_radius this) 0) 0)
					(/= (logand (>>> (get :paper this) 24) 0xff) 0) (++ w (* 2 (ifn (get :border_pad this) 0))))
				(list (+ w gap gap) (+ h gap gap)))))

	(defmethod :draw ()
		; (. button :draw) -> button
		(bind '(w h) (. this :get_size))
		(bind '(drop face gap) (. this :look))
		(defq paper (get :paper this) radius (ifn (get :border_radius this) 0)
			location (ifn (def? :location this) +flag_location_all)
			down (/= (get :state this) 1) lit (get :highlighted this)
			wash (cond (down 0) (lit (get :paper_accent this)) ((def? :hover this) (get :paper_hover this)) (0)))
		(cond
			(drop
				;on the title's band, with no edge between the two
				(bind '(l t r b) (skin-inset location gap))
				(bind '(kind col) drop)
				(. this :ctx_skin :border_skin_title 0 radius (get :paper_bar_title this) l t (- w l r) (- h t b) location)
				(. this :ctx_blit (getf (skin-drop kind col (def? :hover this) down) +canvas_texture 0) +argb_white
					(/ (- w +skin_drop_size) 2) (/ (- h +skin_drop_size) 2) +skin_drop_size +skin_drop_size))
			((/= face 0)
				(bind '(l t r b) (skin-inset location gap))
				(. this :ctx_skin (if (or down lit) :border_skin_down :border_skin_raised) (get :border this) radius
					(skin-over face wash) l t (- w l r) (- h t b) location 0 0
					;a colour of the app's own is filled with just that, the
					;theme's own has its light on it
					(and (= face paper) (/= face (ifn (get :paper_button this) 0)))))
			((> radius 0)
				;one with no border, a row of a list, has no edges
				(. this :ctx_skin :flat 0 radius paper 0 0 w h)
				(. this :ctx_skin :flat 0 radius (if down (get :paper_press this) wash) 1 1 (- w 2) (- h 2)))
			(:t (. this :ctx_panel (if lit (canvas-brighter paper) paper) 1 (* (get :border this) (get :state this)) 0 0 w h)))
		this)

	(defmethod :layout ()
		; (. button :layout) -> button
		(bind '(w h) (. this :get_size))
		(bind '(& & gap) (. this :look))
		(bind '(l t r b) (skin-inset (ifn (def? :location this) +flag_location_all) gap))
		;contents offset or not
		(defq border (get :border this) pos (if (/= (get :state this) 1) (* border 2) border)
			pad (if (> (ifn (get :border_radius this) 0) 0) (ifn (get :border_pad this) 0) 0))
		;and its text laid out again, as a label's is, a new text a new size
		(label-place this (+ l pos pad) (+ t pos) (- w l r (* (+ border pad) 2)) (- h t b (* border 2)))
		(. this :mark_solid))

	(defmethod :solid ()
		; (. button :solid) -> :nil | :t | (x y width height radius location)
		;one with round corners is seen through, and only such a one has a face
		(unless (> (ifn (get :border_radius this) 0) 0)
			(bind '(drop & gap) (. this :look))
			(cond
				((not drop) (view-solid? (get :paper this)))
				((view-solid? (ifn (get :paper_bar_title this) 0))
					;all but its gap, if the theme has one
					(bind '(w h) (. this :get_size))
					(bind '(l t r b) (skin-inset (ifn (def? :location this) +flag_location_all) gap))
					(list l t (- w l r) (- h t b) 0 +flag_location_all)))))

	(defmethod :mouse_down (event)
		; (. button :mouse_down event) -> button
		(def (. this :mouse_exit event) :state -1)
		(.-> this :layout :dirty_all))

	(defmethod :mouse_up (event)
		; (. button :mouse_up event) -> button
		(when (/= (get :state this) 1)
			(def this :state 1)
			(.-> this :layout :dirty_all :emit))
		this)

	(defmethod :mouse_move (event)
		; (. button :mouse_move event) -> button
		(defq state (if (. this :mouse_inside event) -1 1))
		(when (/= state (get :state this))
			(def this :state state)
			(.-> this :layout :dirty_all))
		this)

	(defmethod :mouse_enter (event)
		; (. button :mouse_enter event) -> button
		(when (> (ifn (get :border_radius this) 0) 0)
			(def this :hover :t) (. this :dirty_all))
		(and (not (def? :tip_window this))
			(def? :tip_text this)
			(defq tip_mbox (get :tip_mbox this))
			(mail-timeout tip_mbox +second (. this :get_id)))
		this)

	(defmethod :mouse_exit (event)
		; (. button :mouse_exit event) -> button
		(when (def? :hover this)
			(undef this :hover) (. this :dirty_all))
		(if (defq tip_mbox (get :tip_mbox this))
			(mail-timeout tip_mbox 0 0))
		(when (defq tip_window (def? :tip_window this))
			(gui-sub-rpc tip_window)
			(undef this :tip_window))
		this)

	(defmethod :show_tip ()
		; (. button :show_tip) -> button
		(when (and (not (def? :tip_window this))
				(defq tip_text (def? :tip_text this)))
			(. (defq tip_window (Tip tip_text)) :set_flags 0 +view_flag_solid)
			(bind '(x y w h) (apply view-locate (push (. tip_window :pref_size) :bottom)))
			(gui-add-front-rpc (. tip_window :change x y w h))
			(def this :tip_window tip_window))
		this))
