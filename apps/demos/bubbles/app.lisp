(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/gpu/render_rows.inc")
(import "./scene.inc")

(enums +select 0
	(enum main timer tip))

(enums +event +event_size
	(enum reset)
	(enum style mode count))

(defq +min_width 300 +min_height 300
	+rate (/ +second 60)
	+min_bubbles 50 +max_bubbles 3000
	;what draws the frames, a (Render-rows), lib/gpu/render_rows.inc: a
	;child on each of the nodes, All nodes, or this task, One task
	select :nil render :nil
	;the scene is its seed and how many bubbles
	seed (logand (pii-time) 0xffffff) start_time (pii-time)
	;which way the light is, the mouse on the canvas moves it
	light_x -0.2357 light_y -0.2357
	;the style, One task or All nodes, and how many bubbles, as they were
	;when last closed, (config-save)
	*config* :nil +config_version 100 +config_file (cat (get :home *env*) "bubbles.tre"))

(ui-window *window* ()
	(ui-title-bar _ "Bubbles" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-tool-bar *main_toolbar* ()
			(ui-buttons (+sym_reset) +event_reset))
		(. (ui-radio-bar *style_toolbar* (+sym_plain +sym_grid +sym_axis)
				(:paper :paper_toolbar2)) :connect +event_style)
		(. (ui-radio-bar *mode* ("One task" "All nodes") (:font :font_body)) :connect +event_mode)
		(ui-label _ (:text "Bubbles" :font :font_body))
		;the slider as tall as it is, not as the row
		(ui-flow _ (:flow_flags (bit-mask +flow_flag_right +flow_flag_lastw +flow_flag_align_vcenter))
			(. (ui-slider *count* (:maximum (- +max_bubbles +min_bubbles) :portion 300
						:value 450 :min_width 128)) :connect +event_count)))
	;the line of status under the picture, that has the rest
	(ui-flow _ (:flow_flags +flow_up_fill)
		(ui-label *status* (:text "..." :font :font_body))
		(ui-scroll *image_scroll* +scroll_flag_both
			(:min_width +min_width :min_height +min_height :want_width +width :want_height +height)
			(ui-backdrop *backdrop* (:paper +argb_black :ink +argb_grey8)
				(ui-element *canvas* (rows-canvas +width +height))))))

(defun bubble-count ()
	(+ +min_bubbles (get :value *count*)))

(defun scene-time ()
	;the bubbles move with the clock, not with how fast they are drawn
	(/ (- (pii-time) start_time) 16667))

(defun scene-now ()
	; (scene-now) -> str
	;what the frame of the moment is of, a +frame. The canvas is made clear
	;first, the bubbles are see through
	(. *canvas* :fill 0)
	(setf-> (str-alloc +frame_size)
		(+frame_seed seed) (+frame_count (bubble-count)) (+frame_time (scene-time))
		(+frame_light_x light_x) (+frame_light_y light_y)))

(defun tooltips ()
	(def *window* :tip_mbox (elem-get select +select_tip))
	(ui-tool-tips *main_toolbar*
		'("new bubbles"))
	(ui-tool-tips *style_toolbar*
		'("plain" "grid" "axis")))

(defun style-show ()
	(def (. *backdrop* :dirty) :style
		(elem-get '(:plain :grid :axis) (. *style_toolbar* :get_selected))))

(defun config-load ()
	;as it was when last closed, or as it is the first time: plain, all
	;the nodes, the slider where the window has it
	(setq *config* (config-kept +config_file +config_version
		(scatter (Emap) :version +config_version :style 0 :nodes :t
			:count (get :value *count*))))
	(. *style_toolbar* :set_selected (. *config* :find :style))
	(set *count* :value (max 0 (min (get :maximum *count*) (. *config* :find :count)))))

(defun config-save ()
	(scatter *config* :style (. *style_toolbar* :get_selected)
		:nodes (= (. *mode* :get_selected) 1) :count (get :value *count*))
	(config-keep +config_file *config*))

(defun main ()
	;ui tree initial setup
	(setq select (task-mboxes +select_size) render (Render-rows *canvas* (cat *app_root* "child.lisp") *status*
			(const scene-now) (const scene-draw) (lambda () (cat (str (bubble-count)) " bubbles"))))
	(tooltips)
	(config-load)
	(. *canvas* :set_canvas_flags +canvas_flag_antialias)
	(. *backdrop* :set_size +width +height)
	(style-show)
	(. *window* :open)
	;it comes up on all the nodes if it was last time
	(. *mode* :set_selected (if (. render :nodes (. *config* :find :nodes)) 1 0))

	;main event loop
	(defq id :t)
	(mail-timeout (elem-get select +select_timer) +rate 0)
	(while id
		;the render's mail is read with the app's, before the timer, and
		;dealt with
		(bind '(idx *msg*) (. render :read select +select_timer))
		(cond
			((not idx))
			((= idx +select_timer)
				;timer event, the next frame if the last is done
				(mail-timeout (elem-get select +select_timer) +rate 0)
				(unless (. render :busy)
					(. render :next))
				(. render :tick))
			((= idx +select_tip)
				;tip time mail
				(. *window* :tip *msg*))
			((= (setq id (getf *msg* +ev_msg_target_id)) +event_close)
				(setq id :nil))
			((= id +event_min)
				;min button
				(def *image_scroll* :want_width +min_width :want_height +min_height)
				(. *window* :fit))
			((= id +event_max)
				;max button
				(def *image_scroll* :want_width +width :want_height +height)
				(. *window* :fit))
			((= id +event_reset)
				;new bubbles, another seed
				(setq seed (logand (pii-time) 0xffffff)))
			((= id +event_mode)
				;one task, or all the nodes
				(. *mode* :set_selected (if (. render :nodes (= (. *mode* :get_selected) 1)) 1 0)))
			((= id +event_style)
				;styles
				(style-show))
			((and (= id (. *canvas* :get_id))
					(= (getf *msg* +ev_msg_type) +ev_type_mouse)
					(/= (getf *msg* +ev_msg_mouse_buttons) 0))
				;the mouse held down on the canvas moves the light
				(bind '(w h) (. *canvas* :get_size))
				(defq lx (n2q (* (- (getf *msg* +ev_msg_mouse_rx) (/ w 2)) 4))
					ly (n2q (* (- (getf *msg* +ev_msg_mouse_ry) (/ h 2)) 4))
					lz (const (* +box_size -4.0))
					len (sqrt (+ (* lx lx) (* ly ly) (* lz lz))))
				(setq light_x (/ lx len) light_y (/ ly len)))
			((. *window* :event *msg*))))
	(config-save)
	;close window and children
	(. render :close)
	(. *window* :close))
