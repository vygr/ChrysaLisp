;lisp bindings
(import "service/gui/lisp.inc")
(import "./struct.inc")
(import "lib/gui/skin.inc")

(defun view-solid? (col)
	; (view-solid? col) -> :t | :nil
	;is a colour one that nothing is seen through
	(= (logand (>>> col 24) 0xff) 0xff))

(defun view-filled (view)
	; (view-filled view) -> :nil | argb
	;what is under all that is in a Flow or a Grid, its :filled, a colour or
	;the name of one the theme has, :paper_page
	(if (sym? (defq col (def? :filled view))) (get col view) col))

(defun view-fit (x y w h &optional edge)
	; (view-fit x y w h [edge]) -> (x y w h)
	;as far as the screen lets it, and as it is with no screen to fit, a node
	;with no GUI, whose (gui-info) is :nil, or a GUI with no screen open.
	;So much of each side as edge may be off it, what is within that on it: a
	;window's border and shadow, the user's, if it is not said
	(setd edge (+ (abs (get :border_window *env*)) (get :shadow_window *env*)))
	(bind '(& & sw sh) (ifn (gui-info) '(0 0 0 0)))
	(cond
		((or (<= sw 0) (<= sh 0)) (list x y w h))
		(:t (setq x (max (neg edge) (min x (- (+ sw edge) w))) y (max (neg edge) (min y (- (+ sh edge) h))))
			(list x y (min w (+ sw edge edge)) (min h (+ sh edge edge))))))

(defun view-room (w h fw fh &optional screen)
	; (view-room w h fw fh [screen]) -> (w h)
	;a view of w by h with fw by fh round it, a window's title and
	;toolbars, as big as the screen, (gui-info) or (x y w h), has room for,
	;no bigger than w by h and of its shape; as it is with no screen to
	;fit, as (view-fit). The side that is the limit is all the room there
	;is, the other of the shape, rounded down: the other worked out from
	;it, and it again from that, rounded down twice, could be a pixel short
	(bind '(& & sw sh) (ifn (ifn screen (gui-info)) '(0 0 0 0)))
	(cond
		((or (<= sw 0) (<= sh 0) (and (<= (+ w fw) sw) (<= (+ h fh) sh))) (list w h))
		(:t (defq tw (max 1 (min w (- sw fw))) th (max 1 (min h (- sh fh))))
			(if (<= (* tw h) (* th w))
				(list tw (max 1 (/ (* tw h) w)))
				(list (max 1 (/ (* th w) h)) th)))))

(defun view-locate (w h &optional p edge)
	; (view-locate w h [flag edge]) -> (x y w h)
	;where w by h goes about the pointer, :center, or with its :top, :left,
	;:bottom or :right there, as far as the screen lets it, (view-fit),
	;with edge so much of each side may be off it
	(setd p :center edge 0)
	(bind '(mx my sw sh) (ifn (gui-info) '(0 0 0 0)))
	(defq x (- mx (/ w 2)) y (- my (/ h 2)))
	(case p
		(:top (setq y my))
		(:left (setq x mx))
		(:bottom (setq y (- my h -1)))
		(:right (setq x (- mx w -1))))
	(view-fit x y w h edge))

(defun view-location (child flags)
	; (view-location child flags)
	(unless (eql (def? :location child) flags)
		(def child :location flags)
		(. child :dirty)))

(defclass View () :nil
	; (View) -> view
	; override the default 'this' env with a View component
	(defq super this this ((const (ffi "gui/view/lisp_create"))))
	(each (lambda ((key val)) (def this key val)) (tolist super))

	;;;;
	; id
	;;;;

	(defmethod :get_id ()
		; (. view :get_id) -> id
		(getf this +view_id 0))

	(deffimethod :find_id "gui/view/lisp_find_id")
	; (. view :find_id target_id) -> :nil | target_view

	;;;;;;;;;;;
	; ownership
	;;;;;;;;;;;

	(defmethod :find_owner ()
		; (. view :find_owner) -> :nil | netid
		(defq root this)
		(while (and root (eql (defq id (getf root +view_owner_id 0))
					(const (pad "" +net_id_size "\x00"))))
			(setq root (penv root)))
		(if root id))

	(defmethod :set_owner (id)
		; (. view :set_owner netid) -> view
		(setf this +view_owner_id id 0))

	;;;;;;;
	; flags
	;;;;;;;

	(deffimethod :set_flags "gui/view/lisp_set_flags")
	; (. view :set_flags value mask) -> view

	(defmethod :get_flags ()
		; (. view :get_flags) -> flags
		(getf this +view_flags 0))

	;;;;;;;;;;;;;;;;;;;
	; position and size
	;;;;;;;;;;;;;;;;;;;

	(defmethod :set_pos (x y)
		; (. view :set_pos x y) -> view
		(setf-> this (+view_x x 0) (+view_y y 0)))

	(defmethod :get_pos ()
		; (. view :get_pos) -> (x y)
		(getf-> this (+view_x 0) (+view_y 0)))

	(defmethod :get_relative (child)
		; (. view :get_relative child) -> (x y w h)
		(bind '(x y w h) (. child :get_bounds))
		(until (eql (defq p (penv child)) this)
			(bind '(x1 y1) (. p :get_pos))
			(setq x (+ x x1) y (+ y y1) child p))
		(list x y w h))

	(defmethod :set_size (width height)
		; (. view :set_size width height) -> view
		(setf-> this (+view_w width 0) (+view_h height 0)))

	(defmethod :get_size ()
		; (. view :get_size) -> (width height)
		(getf-> this (+view_w 0) (+view_h 0)))

	(defmethod :set_bounds (x y width height)
		; (. view :set_size x y width height) -> view
		(setf-> this (+view_x x 0) (+view_y y 0)
			(+view_w width 0) (+view_h height 0)))

	(defmethod :get_bounds ()
		; (. view :get_bounds) -> (x y width height)
		(getf-> this (+view_x 0) (+view_y 0)
			(+view_w 0) (+view_h 0)))

	(deffimethod :hit_tree "gui/view/lisp_hit_tree")
	; (. view :hit_tree x y) -> (hit_view | :nil rx ry)

	;;;;;;;;;;;;;;
	; dirty region
	;;;;;;;;;;;;;;

	(deffimethod :add_dirty "gui/view/lisp_add_dirty")
	; (. view :add_dirty x y width height) -> view

	(deffimethod :trans_dirty "gui/view/lisp_trans_dirty")
	; (. view :trans_dirty rx ry) -> view

	(defmethod :dirty ()
		; (. view :dirty) -> view
		(bind '(w h) (. this :get_size))
		(. this :add_dirty 0 0 w h))

	(defmethod :dirty_all ()
		; (. view :dirty_all) -> view
		(. this :set_flags +view_flag_dirty_all +view_flag_dirty_all))

	;;;;;;;;;;;;;;;
	; opaque region
	;;;;;;;;;;;;;;;

	(deffimethod :add_opaque "gui/view/lisp_add_opaque")
	; (. view :add_opaque x y width height) -> view

	(deffimethod :sub_opaque "gui/view/lisp_sub_opaque")
	; (. view :sub_opaque x y width height) -> view

	(deffimethod :clr_opaque "gui/view/lisp_clr_opaque")
	; (. view :clr_opaque) -> view

	;;;;;;;;;;;;;;;
	; tree building
	;;;;;;;;;;;;;;;

	(deffimethod :sub "gui/view/lisp_sub")
	; (. view :lisp_sub) -> view

	(deffimethod :add_back "gui/view/lisp_add_back")
	; (. view :add_back child) -> view

	(deffimethod :add_front "gui/view/lisp_add")
	; (. view :add_front child) -> view

	(deffimethod :add_before "gui/view/lisp_add_before")
	; (. sibling :add_before view) -> sibling

	(deffimethod :add_after "gui/view/lisp_add_after")
	; (. sibling :add_after view) -> sibling

	(defmethod :add_child (child)
		; (. view :add_child child) -> view
		(. this :add_back child))

	(deffimethod :to_front "gui/view/lisp_to_front")
	; (. view :to_front) -> view

	(deffimethod :to_back "gui/view/lisp_to_back")
	; (. view :to_back) -> view

	(deffimethod :hide "gui/view/lisp_hide")
	; (. view :hide) -> view

	;;;;;;;;;;;;;
	; enumeration
	;;;;;;;;;;;;;

	(deffimethod :children "gui/view/lisp_children")
	; (. view :children) -> (child0 child1 ...)

	(deffimethod :flatten "gui/view/lisp_flatten")
	; (. view :flatten) -> (child0 child1 ...)

	;;;;;;;;;;;;;;;;;
	; drawing context
	;;;;;;;;;;;;;;;;;

	(deffimethod :ctx_set_color "gui/ctx/lisp_set_color")
	; (. view :ctx_set_color col) -> view

	(deffimethod :ctx_box "gui/ctx/lisp_box")
	; (. view :ctx_box x y width height) -> view

	(deffimethod :ctx_filled_box "gui/ctx/lisp_filled_box")
	; (. view :ctx_filled_box x y width height) -> view

	(deffimethod :ctx_filled_region "gui/ctx/lisp_filled_region")
	; (. view :ctx_filled_region region) -> view

	(deffimethod :ctx_blit "gui/ctx/lisp_blit")
	; (. view :ctx_blit texture col x y width height [sx sy]) -> view

	(defmethod :ctx_trough (col x y width height)
		; (. view :ctx_trough col x y width height) -> view
		;a trough for something to move in, a slider's or a progress bar's:
		;a shade darker than col with a thin edge a shade darker again, and
		;no black line. Those of a group are one trough, round only outside
		(defq trough (canvas-darker col) radius (ifn (get :border_radius this) 0))
		(if (> radius 0)
			(. this :ctx_skin :flat 0 (min width height) (ifn (get :paper_trough this) 0x18000000) x y width height
				(ifn (def? :location this) +flag_location_all))
			(.-> this (:ctx_set_color (canvas-darker trough)) (:ctx_box x y width height)
			(:ctx_set_color trough) (:ctx_filled_box (inc x) (inc y) (- width 2) (- height 2)))))

	(defmethod :ctx_panel (col flags depth x y width height)
		; (. view :ctx_panel col flags depth x y width height) -> view
		;a panel that stands up or is sunk, by its edges. They are a little
		;brighter and a little darker than its face, enough to be seen
		;and no more
		;With a :border_radius, the user's, it is a sheet, and
		;one with no paper at all is not drawn
		(defq abs_depth (abs depth) radius (ifn (get :border_radius this) 0))
		(cond
			((= (logand (>>> col 24) 0xff) 0) (setq flags 0 depth 0))
			;words on the window's own paper, there already
			((and (> radius 0) (= depth 0) (= col (ifn (get :paper_window this) 0))) (setq flags 0))
			((and (> radius 0) (/= depth 0))
				(. this :ctx_skin (if (> depth 0) :border_skin_raised :border_skin_sunk) abs_depth radius col x y width height
					+flag_location_all 0 0 :t)
				(setq flags 0 depth 0)))
		(when (/= flags 0)
			;fill middle
			(.-> this
				(:ctx_set_color col)
				(:ctx_filled_box (+ x abs_depth) (+ y abs_depth)
						(- width abs_depth abs_depth) (- height abs_depth abs_depth))))
		(cond
			((< depth 0)
				;suncken
				(.-> this
					(:ctx_set_color (canvas-shade col))
					(:ctx_filled_box x y (- width abs_depth) abs_depth)
					(:ctx_filled_box x (+ y abs_depth) abs_depth (- height abs_depth abs_depth))
					(:ctx_set_color (canvas-tint col))
					(:ctx_filled_box x (+ y height depth) width abs_depth)
					(:ctx_filled_box (+ x width depth) y abs_depth (- height abs_depth))))
			((> depth 0)
				;raised
				(.-> this
					(:ctx_set_color (canvas-tint col))
					(:ctx_filled_box x y width abs_depth)
					(:ctx_filled_box x (+ y abs_depth) abs_depth (- height abs_depth))
					(:ctx_set_color (canvas-shade col))
					(:ctx_filled_box (+ x abs_depth) (- (+ y height) abs_depth) (- width abs_depth) abs_depth)
					(:ctx_filled_box (- (+ x width) abs_depth) (+ y abs_depth) abs_depth (- height abs_depth abs_depth)))))
		this)

	(defmethod :groups ()
		; (. view :groups) -> :t | :nil
		;is it one of a group with those of its like beside it
		:nil)

	(defmethod :ctx_skin (style border radius col x y w h &optional location shadow dark plain)
		; (. view :ctx_skin style border radius col x y width height [location shadow dark plain]) -> view
		;a box in a colour, the nine sections of a sheet stretched to it,
		;lib/gui/skin.inc. style is the property that has its greys,
		;:border_skin_raised, or :flat. Its face is seen through as the colour is.
		;plain is filled with just that colour, but for its edge
		(setd location +flag_location_all shadow 0 dark 0)
		(defq alpha (logand (>>> col 24) 0xff)
			radius (min radius (- (/ w 2) shadow) (- (/ h 2) shadow)))
		(when (and (> alpha 0) (> w 0) (> h 0))
			(defq greys (skin-lit (ifn (get style this) +skin_flat) col plain))
			(bind '(canvas corner) (skin-made greys border radius location shadow dark alpha))
			(defq tid (getf canvas +canvas_texture 0) tint (skin-tint greys col) size (+ corner corner +skin_middle)
				cw (min corner (/ w 2)) ch (min corner (/ h 2)) mw (- w cw cw) mh (- h ch ch)
				x1 (+ x cw) x2 (+ x1 mw) y1 (+ y ch) y2 (+ y1 mh) sx (- size cw) sy (- size ch))
			(.-> this (:ctx_blit tid tint x y cw ch 0 0) (:ctx_blit tid tint x2 y cw ch sx 0)
				(:ctx_blit tid tint x y2 cw ch 0 sy) (:ctx_blit tid tint x2 y2 cw ch sx sy))
			(when (> mw 0)
				(.-> this (:ctx_blit tid tint x1 y mw ch corner 0 +skin_middle ch)
					(:ctx_blit tid tint x1 y2 mw ch corner sy +skin_middle ch)))
			(when (> mh 0)
				(.-> this (:ctx_blit tid tint x y1 cw mh 0 corner cw +skin_middle)
					(:ctx_blit tid tint x2 y1 cw mh sx corner cw +skin_middle)))
			(and (> mw 0) (> mh 0)
				(. this :ctx_blit tid tint x1 y1 mw mh corner corner +skin_middle +skin_middle)))
		this)

	(defmethod :constraints ()
		; (. view :constraints) -> view
		(each (# (bind '(w h) (. %0 :constraint)) (. %0 :set_constraint w h))
			(. this :flatten)) this)

	(defmethod :constraint ()
		; (. view :constraint) -> (width height)
		(list (ifn (def? :min_width this) 0) (ifn (def? :min_height this) 0)))

	(defmethod :get_constraint ()
		; (. view :get_constraint) -> (width height)
		(getf-> this (+view_cw 0) (+view_ch 0)))

	(defmethod :set_constraint (width height)
		; (. view :set_constraint width height) -> view
		(setf-> this (+view_cw width 0) (+view_ch height 0)))

	(defmethod :pref_size ()
		; (. view :pref_size) -> (width height)
		(.-> this :constraints :get_constraint))

	;;;;;;;;;
	; layouts
	;;;;;;;;;

	(defmethod :want_size ()
		; (. view :want_size) -> (width height)
		;the size it would like, those in it having said, :want_width and
		;:want_height, in what their :min_width is in. They are measured at that,
		;only for now, as :min_width and :min_height are the least a view may
		;be, what the window can be dragged down to, and they stay so
		(defq wanting (filter (# (or (def? :want_width %0) (def? :want_height %0))) (. this :flatten))
			floors (map (# (list (def? :min_width %0) (def? :min_height %0))) wanting))
		(each (lambda (view)
				(if (defq w (def? :want_width view)) (def view :min_width w))
				(if (defq h (def? :want_height view)) (def view :min_height h)))
			wanting)
		(bind '(w h) (. this :pref_size))
		(each (lambda (view (mw mh))
				(if mw (def view :min_width mw) (undef view :min_width))
				(if mh (def view :min_height mh) (undef view :min_height)))
			wanting floors)
		(if (nempty? wanting) (. this :constraints))
		(list w h))

	(defmethod :constrain (&optional flag)
		; (. view :constrain [flag]) -> view
		(defq nodes (. this :flatten))
		(each (# (bind '(w h) (. %0 :constraint)) (. %0 :set_constraint w h)) nodes)
		(cond
			(flag
				;forced layout
				(reach (# (. %0 :layout)) nodes))
			(:t ;layout if size change
				(defq sizes (map (# (. %0 :get_size)) nodes))
				(. this :layout)
				(reach (lambda (node (ow oh))
						(bind '(w h) (. node :get_size))
						(if (or (/= w ow) (/= h oh)) (. node :layout))) nodes sizes)))
		this)

	(defmethod :layout ()
		; (. view :layout) -> view
		(. this :mark_solid))

	(defmethod :solid ()
		; (. view :solid) -> :nil | :t | (x y width height radius location)
		;what of it nothing is seen through, as it is drawn in the theme
		;there is: none, all, or a box with the round corners of its place in
		;a group. A class that draws itself another way says so by its own.
		;A box with round corners is two regions to the compositor, and to
		;cut what is under by them is longer than to draw it for a thing as
		;small as a button, so only a window, most of it one plain middle,
		;gives one: any other with round corners is seen through.
		;What is under it is not drawn, which without a GPU is most of the
		;time a window takes: all that is solid is to be said, and no more
		(view-solid? (get :paper this)))

	(defmethod :mark_solid ()
		; (. view :mark_solid) -> view
		;what is solid of it told to the compositor, as it is laid out
		(defq solid (. this :solid))
		(. this :set_flags (if (and solid (not (list? solid))) +view_flag_opaque 0) +view_flag_opaque)
		(. this :clr_opaque)
		(when (list? solid)
			(bind '(x y w h r location) solid)
			(setq r (max 0 (min r (/ w 2) (/ h 2))))
			(defq l (if (or (skin-corner? location +flag_location_left +flag_location_top)
						(skin-corner? location +flag_location_left +flag_location_bottom)) r 0)
				l1 (if (or (skin-corner? location +flag_location_right +flag_location_top)
						(skin-corner? location +flag_location_right +flag_location_bottom)) r 0))
			;all but the columns its corners are in, then those between them
			(and (> (- w l l1) 0) (> h 0) (. this :add_opaque (+ x l) y (- w l l1) h))
			(and (> (+ l l1) 0) (> (- h r r) 0) (. this :add_opaque x (+ y r) w (- h r r))))
		this)

	(defmethod :change (x y width height &optional flag)
		; (. view :change x y width height [flag]) -> view
		(bind '(old_width old_height) (. this :get_size))
		(. this :set_bounds x y width height)
		(if (or flag (/= width old_width) (/= height old_height))
			(. this :constrain flag)
			this))

	(defmethod :change_dirty (x y width height &optional flag)
		; (. view :change_dirty x y width height [flag]) -> view
		(bind '(old_x old_y) (. this :get_pos))
		(.-> this :dirty (:change x y width height flag)
			(:trans_dirty (- old_x x) (- old_y y)) :dirty_all))

	(defmethod :move_dirty (x y)
		; (. view :move_dirty x y) -> view
		;moved, and nothing else of it changed: it is drawn where it was
		;and where it now is, and what it drew is drawn again, the lists of
		;draws of it and the views in it kept, their :draw not run
		(bind '(old_x old_y w h) (. this :get_bounds))
		(defq redraw (logand (. this :get_flags) +view_flag_redraw))
		(.-> this :dirty (:set_bounds x y w h)
			(:trans_dirty (- old_x x) (- old_y y)) :dirty_all
			(:set_flags redraw +view_flag_redraw)))

	;;;;;;;;;;;
	; the mouse
	;;;;;;;;;;;

	(defmethod :mouse_inside (event)
		; (. view :mouse_inside event) -> :t | :nil
		;is the mouse of a mouse event in the view
		(bind '(w h) (. this :get_size))
		(and (< -1 (getf event +ev_msg_mouse_rx) w) (< -1 (getf event +ev_msg_mouse_ry) h)))

	(defmethod :wheel_view ()
		; (. view :wheel_view) -> :nil | view
		;what takes a turn of the wheel over it, it or the nearest it is in
		;that has a :mouse_wheel
		(defq at this)
		(while (and at (not (.? at :mouse_wheel))) (setq at (penv at)))
		at)

	;;;;;;;;;;;;;;;;;
	; signal emittion
	;;;;;;;;;;;;;;;;;

	(defmethod :connect (id)
		; (. view :connect id) -> view
		(unless (defq targets (def? :targets this))
			(def this :targets (setq targets (nums))))
		(push targets id)
		this)

	(defmethod :emit ()
		; (. view :emit) -> view
		(when (and (defq targets (def? :targets this))
				(defq mbox (. this :find_owner)))
			(defq source_id (. this :get_id))
			(each (lambda (id)
					(mail-send mbox (action-msg id source_id))) targets))
		this))
