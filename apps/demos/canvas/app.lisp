(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/gpu/render_rows.inc")
(import "./scene.inc")

(enums +event +event_size
	(enum mode shapes))

(enums +select 0
	(enum main timer))

(defq +rate (/ +second 60)
	+min_shapes 12 +max_shapes 1200
	;what draws the frames, a (Render-rows), lib/gpu/render_rows.inc: a
	;child on each of the nodes, All nodes, or this task, One task
	select :nil render :nil
	start_time (pii-time)
	;One task or All nodes, and how many shapes, as they were when last
	;closed, (config-save)
	*config* :nil +config_version 100 +config_file (cat (get :home *env*) "canvas.tre"))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Canvas" (+sym_close) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-radio-bar *mode* ("One task" "All nodes") (:font :font_body)) :connect +event_mode)
		(ui-label _ (:text "Shapes" :font :font_body))
		;the slider as tall as it is, not as the row
		(ui-flow _ (:flow_flags (bit-mask +flow_flag_right +flow_flag_lastw +flow_flag_align_vcenter))
			(. (ui-slider *shapes* (:maximum (- +max_shapes +min_shapes) :portion 100
						:value 180 :min_width 256)) :connect +event_shapes)))
	(ui-element *canvas* (rows-canvas +scene_width +scene_height))
	(ui-label *status* (:text "..." :font :font_body)))

(defun shape-count ()
	(+ +min_shapes (get :value *shapes*)))

(defun scene-angle ()
	;the scene turns with the clock, not with how fast it is drawn
	(/ (n2q (/ (- (pii-time) start_time) 1000)) 4000.0))

(defun scene-now ()
	; (scene-now) -> str
	;what the frame of the moment is of, a +frame
	(setf-> (str-alloc +frame_size)
		(+frame_angle (scene-angle)) (+frame_count (shape-count))))

(defun config-load ()
	;as it was when last closed, or as it is the first time: all the nodes,
	;the slider where the window has it
	(setq *config* (config-kept +config_file +config_version
		(scatter (Emap) :version +config_version :nodes :t
			:shapes (get :value *shapes*))))
	(set *shapes* :value (max 0 (min (get :maximum *shapes*) (. *config* :find :shapes)))))

(defun config-save ()
	(scatter *config* :nodes (= (. *mode* :get_selected) 1) :shapes (get :value *shapes*))
	(config-keep +config_file *config*))

(defun main ()
	(setq select (task-mboxes +select_size) render (Render-rows *canvas* (cat *app_root* "child.lisp") *status*
			(const scene-now) (const scene-draw) (lambda () (cat (str (shape-count)) " shapes"))))
	(config-load)
	(.-> *canvas* (:set_canvas_flags +canvas_flag_antialias) (:fill +argb_black) (:swap +swap_write))
	(. *window* :open)
	;it comes up on all the nodes if it was last time
	(. *mode* :set_selected (if (. render :nodes (. *config* :find :nodes)) 1 0))
	(mail-timeout (elem-get select +select_timer) +rate 0)
	(defq id :t)
	(while id
		;the render's mail is read with the app's, before the timer, and
		;dealt with
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx))
			((= idx +select_main)
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close)
						(setq id :nil))
					((= id +event_mode)
						(. *mode* :set_selected (if (. render :nodes (= (. *mode* :get_selected) 1)) 1 0)))
					((. *window* :event msg))))
			(:t ;timer event, the next frame if the last is done
				(mail-timeout (elem-get select +select_timer) +rate 0)
				(unless (. render :busy)
					(. render :next))
				(. render :tick))))
	(config-save)
	(. render :close)
	(. *window* :close))
