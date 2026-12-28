;;;;;;;;;;;;;
; edit widget
;;;;;;;;;;;;;

(import "././vdu/lisp.inc")
(import "././mask/lisp.inc")
(import "././canvas/lisp.inc")
(import "lib/text/document.inc")

;module
(env-push)

(defclass Edit () (View)
	; (Edit) -> edit
	(def this
		:vdu_text (defq vdu_text (Vdu))
		:mask_ink (defq mask_ink (Mask))
		:mask_selected (defq mask_selected (Mask))
		:mask_found (defq mask_found (Mask))
		:mask_region (defq mask_region (Mask))
		:scroll_x 0 :scroll_y 0
		:buffer (Document) :tcursor +invalid_cursor
		:vdu_width 80 :vdu_height 40 :min_width 0 :min_height 0)
	(each (# (. this :add_child (. %0 :set_flags 0 +view_flag_solid)))
		(list vdu_text mask_ink mask_selected mask_found mask_region))

	(defsetmethod :buffer)
	(defsetmethod :tcursor)
	(defgetmethod :buffer)
	(defgetmethod :vdu_text)
	(defgetmethod :tcursor)

	(defproxymethod :get_focus () :buffer :t)
	(defproxymethod :set_focus (&optional csr) :buffer)
	(defproxymethod :eof (&optional csr) :buffer :t)
	(defproxymethod :sof (&optional csr) :buffer :t)

	(defproxymethod :left () :buffer)
	(defproxymethod :right () :buffer)
	(defproxymethod :up () :buffer)
	(defproxymethod :down () :buffer)
	(defproxymethod :home () :buffer)
	(defproxymethod :end () :buffer)
	(defproxymethod :top () :buffer)
	(defproxymethod :bottom () :buffer)
	(defproxymethod :left_bracket () :buffer)
	(defproxymethod :right_bracket () :buffer)
	(defproxymethod :left_bracket_select () :buffer)
	(defproxymethod :right_bracket_select () :buffer)
	(defproxymethod :right_white_space () :buffer)
	(defproxymethod :left_white_space () :buffer)
	(defproxymethod :right_white_space_select () :buffer)
	(defproxymethod :left_white_space_select () :buffer)

	(defproxymethod :left_select () :buffer)
	(defproxymethod :right_select () :buffer)
	(defproxymethod :up_select () :buffer)
	(defproxymethod :down_select () :buffer)
	(defproxymethod :home_select () :buffer)
	(defproxymethod :end_select () :buffer)
	(defproxymethod :top_select () :buffer)
	(defproxymethod :bottom_select () :buffer)
	(defproxymethod :floor_selection () :buffer)

	(defproxymethod :backspace () :buffer)
	(defproxymethod :delete () :buffer)
	(defproxymethod :insert (text) :buffer)
	(defproxymethod :undo () :buffer)
	(defproxymethod :redo () :buffer)
	(defproxymethod :rewind (&optional mark) :buffer)
	(defproxymethod :forwardwind (&optional mark) :buffer)
	(defproxymethod :cut () :buffer :t)
	(defproxymethod :copy () :buffer :t)
	(defproxymethod :paste (text) :buffer)

	(defproxymethod :get_cursor () :buffer :t)
	(defproxymethod :set_cursor (cx cy &optional ax ay) :buffer)
	(defproxymethod :add_cursor (cx cy &optional ax ay) :buffer)
	(defproxymethod :primary_cursor () :buffer)
	(defproxymethod :clip_cursor (cx cy &optional ax ay sx) :buffer :t)
	(defproxymethod :get_cursors_sorted () :buffer :t)
	(defproxymethod :get_cursors_extent () :buffer :t)
	(defproxymethod :find (pattern wmode xmode imode) :buffer :t)
	(defproxymethod :get_buffer_found () :buffer :t)
	(defproxymethod :next_found_cursor (csr) :buffer :t)
	(defproxymethod :prev_found_cursor (csr) :buffer :t)
	(defproxymethod :find_next () :buffer :t)
	(defproxymethod :find_prev () :buffer :t)
	(defproxymethod :find_add_next () :buffer :t)
	(defproxymethod :set_found_cursors (buffer_found) :buffer)
	(defproxymethod :add_found_cursors (buffer_found) :buffer)
	(defproxymethod :get_primary_text () :buffer :t)

	(defproxymethod :select_word () :buffer)
	(defproxymethod :select_line () :buffer)
	(defproxymethod :select_paragraph () :buffer)
	(defproxymethod :select_block () :buffer)
	(defproxymethod :select_form () :buffer)
	(defproxymethod :select_all () :buffer)
	(defproxymethod :tab () :buffer)
	(defproxymethod :left_tab () :buffer)
	(defproxymethod :right_tab () :buffer)
	(defproxymethod :to_lower () :buffer)
	(defproxymethod :to_upper () :buffer)
	(defproxymethod :reflow () :buffer)
	(defproxymethod :break () :buffer)
	(defproxymethod :split () :buffer)
	(defproxymethod :sort () :buffer)
	(defproxymethod :invert () :buffer)
	(defproxymethod :unique () :buffer)
	(defproxymethod :comment () :buffer)
	(defproxymethod :trim () :buffer)

	(defmethod :max_size ()
		; (. edit :max_size) -> (width height)
		(bind '(w h) (. this :get_size))
		(bind '(cw ch) (. (get :vdu_text this) :char_size))
		(list (/ w cw) (/ h ch)))

	(defmethod :constraint ()
		; (. edit :constraint) -> (width height)
		(defq min_w (def? :min_width this) min_h (def? :min_height this)
			vdu_w (get :vdu_width this) vdu_h (get :vdu_height this)
			w 0 h 0)
		(each (lambda (child)
				(def child
					:min_width min_w :min_height min_h
					:vdu_width vdu_w :vdu_height vdu_h)
				(bind '(cw ch) (. child :constraint))
				(setq w (max w cw) h (max h ch)))
			(. this :children))
		(list w h))

	(defmethod :layout ()
		; (. edit :layout) -> edit
		(defq min_w (def? :min_width this) min_h (def? :min_height this)
			vdu_w (get :vdu_width this) vdu_h (get :vdu_height this))
		(bind '(w h) (. this :get_size))
		(each (lambda (child)
				(def child
					:min_width min_w :min_height min_h
					:vdu_width vdu_w :vdu_height vdu_h)
				(. child :set_bounds 0 0 w h))
			(. this :children))
		this)

	(defmethod :get_scroll ()
		; (. edit :get_scroll) -> (x y)
		(list (get :scroll_x this) (get :scroll_y this)))

	(defmethod :set_scroll (scroll_x scroll_y)
		; (. edit :set_scroll x y) -> edit
		(lower :scroll_x :scroll_y) this)

	(defmethod :char_pos (event)
		; (. edit :char_pos event) -> (x y)
		(raise :scroll_x :scroll_y :vdu_text)
		(bind '(w h) (. vdu_text :char_size))
		(defq x (getf event +ev_msg_mouse_rx) y (getf event +ev_msg_mouse_ry))
		(setq x (if (>= x 0) x (- x (dec w))) y (if (>= y 0) y (- y (dec h))))
		(list (+ scroll_x (/ x w)) (+ scroll_y (/ y h))))

	(defmethod :set_ink_color (col)
		; (. edit :set_ink_color argb) -> edit
		(def (get :mask_ink this) :paper col)
		this)

	(defmethod :set_select_color (col)
		; (. edit :set_select_color argb) -> edit
		(def (get :mask_selected this) :paper col)
		this)

	(defmethod :set_found_color (col)
		; (. edit :set_found_color argb) -> edit
		(def (get :mask_found this) :paper col)
		this)

	(defmethod :set_region_color (col)
		; (. edit :set_region_color argb) -> edit
		(def (get :mask_region this) :paper col)
		this)

	(defmethod :underlay ()
		; (. edit :underlay) -> edit
		;create the masks for selections, brackets and cursors
		(raise :buffer :mask_ink :mask_selected :mask_found
			:mask_region :scroll_x :scroll_y)
		(bind '(w h) (. this :get_size))
		(bind '(bw bh) (. buffer :get_size))
		(bind '(cw ch) (. (get :vdu_text this) :char_size))
		(bind '(fx fy fx1 fy1) (. buffer :get_focus))
		(defq cc (max (>> cw 2) 1) cb (max (>> cw 3) 1)
			scroll_y (min (max scroll_y 0) bh)
			scroll_y1 (min (max (+ scroll_y (/ h ch)) scroll_y) bh))
		;set the region mask
		(. mask_region :clr_opaque)
		(if (nql (nums fx fy fx1 fy1) +invalid_focus)
			(. mask_region :add_opaque
				0 (* (- (min fy fy1) scroll_y) ch)
				w (* (- (max fy fy1) (min fy fy1)) ch)))
		;set found mask
		(. mask_found :clr_opaque)
		(each! (# (when %0
					(defq y (* (- (!) scroll_y) ch))
					(each (lambda (((x x1) &ignore))
							(defq x1 (max cc (* (- x1 x) cw)) x (* (- x scroll_x) cw))
							(. mask_found :add_opaque x y x1 ch)) %0)))
			(list (. buffer :get_buffer_found)) scroll_y scroll_y1)
		;set ink mask
		(-- scroll_y1)
		(. mask_ink :clr_opaque)
		(bind '(cx cy &ignore) (. buffer :get_cursor))
		(when (bind '(x y) (. buffer :find_left_bracket cx cy))
			(when (bind '(x1 y1) (. buffer :find_right_bracket cx cy))
				(when (<= scroll_y y scroll_y1)
					(setq x (* (- x scroll_x) cw) y (* (- y scroll_y) ch))
					(. mask_ink :add_opaque x y cb ch)
					(. mask_ink :add_opaque (+ x cw (neg cb)) y cb ch)
					(. mask_ink :add_opaque x y cw cb)
					(. mask_ink :add_opaque x (+ y ch (neg cb)) cw cb))
				(when (<= scroll_y y1 scroll_y1)
					(setq x1 (* (- x1 scroll_x) cw) y1 (* (- y1 scroll_y) ch))
					(. mask_ink :add_opaque x1 y1 cb ch)
					(. mask_ink :add_opaque (+ x1 cw (neg cb)) y1 cb ch)
					(. mask_ink :add_opaque x1 y1 cw cb)
					(. mask_ink :add_opaque x1 (+ y1 ch (neg cb)) cw cb))))
		;set selected mask
		(. mask_selected :clr_opaque)
		(each (lambda (csr)
				(task-slice)
				(bind '(cx cy &ignore) csr)
				(when (<= scroll_y cy scroll_y1)
					(. mask_ink :add_opaque
						(* (- cx scroll_x) cw)
						(* (- cy scroll_y) ch)
						cc ch))
				(bind '(cx cy ax ay) (csr-sort csr))
				(unless (or (< ay scroll_y) (> cy scroll_y1))
					(cond
						((= cy ay)
							;selection on same line
							(when (<= scroll_y cy scroll_y1)
								(. mask_selected :add_opaque
									(* (- cx scroll_x) cw)
									(* (- cy scroll_y) ch)
									(* (- ax cx) cw)
									ch)))
						(:t ;multi line selection
							(when (<= scroll_y cy scroll_y1)
								(. mask_selected :add_opaque
									(* (- cx scroll_x) cw)
									(* (- cy scroll_y) ch)
									(* (- (length (. buffer :get_text_line cy)) cx) cw)
									ch))
							(while (< (++ cy) ay)
								(task-slice)
								(when (<= scroll_y cy scroll_y1)
									(. mask_selected :add_opaque
										(* (neg scroll_x) cw)
										(* (- cy scroll_y) ch)
										(* (length (. buffer :get_text_line cy)) cw)
										ch)))
							(when (<= scroll_y ay scroll_y1)
								(. mask_selected :add_opaque
									(* (neg scroll_x) cw)
									(* (- ay scroll_y) ch)
									(* ax cw)
									ch))))))
			(if (eql +invalid_cursor (. this :get_tcursor))
				(. buffer :get_cursors)
				(cat (. buffer :get_cursors) (list (. this :get_tcursor)))))
		this)

	(defmethod :mouse_down (event)
		; (. edit :mouse_down event) -> edit
		(raise :buffer)
		(bind '(x y) (. this :char_pos event))
		(if (bits? (defq mouse_state (getf event +ev_msg_mouse_buttons)) +button_left)
			(. buffer :set_cursor x y x y))
		(. this :set_tcursor (. buffer :clip_cursor x y))
		(lower :mouse_state)
		this)

	(defmethod :mouse_move (event)
		; (. edit :mouse_move event) -> edit
		(raise :buffer :mouse_state)
		(bind '(x y) (. this :char_pos event))
		(bind '(cx cy ax ay &ignore) (. this :get_tcursor))
		(. this :set_tcursor (. buffer :clip_cursor x y ax ay))
		(if (bits? mouse_state +button_left)
			(. buffer :set_cursor x y ax ay))
		this)

	(defmethod :mouse_up (event)
		; (. vdu :mouse_up event) -> vdu
		(raise :buffer :mouse_state)
		(bind '(cx cy ax ay &ignore) (. this :get_tcursor))
		(if (bits? mouse_state +button_left)
			(. buffer :set_cursor cx cy ax ay)
			(. buffer :add_cursor cx cy ax ay))
		(. this :set_tcursor +invalid_cursor)
		this)

	(defmethod :mouse_wheel (event)
		; (. edit :mouse_wheel event) -> edit
		(raise :scroll_x :scroll_y)
		(setq scroll_x (+ scroll_x (getf event +ev_msg_wheel_x))
			scroll_y (- scroll_y (getf event +ev_msg_wheel_y)))
		(lower :scroll_x :scroll_y)
		this))

(defmacro defaction (method &rest args)
	; (defaction :method [arg ...])
	;an action of an app whose text is *edit*, a method of that called, and
	;the app's own (refresh): (action-method arg ...), its _ as -
	(defq func (sym (cat "action-" (join (split (rest method) "_") "-"))))
	`(defun ,func (~args)
		(. *edit* ,method ~args)
		(refresh)))

;module
(export-classes '(Edit))
(export-symbols '(defaction))
(env-pop)
