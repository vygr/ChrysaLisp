(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "service/lock/app.inc")
(import "lib/gpu/render_farm.inc")
(import "./scene.inc")

(enums +event +event_user
	(enum mode count))

(enums +select 0
	(enum main timer))

(defq +rate (/ 1000000 60)
	+min_opcodes 9 +max_opcodes 240 global_tick 0.0
	;the pixels of the canvas are in shared memory if the host has it, and
	;the children draw their slices straight onto them
	shared_canvas (canvas-shared +scene_width +scene_height 1)
	shared_key (if shared_canvas (canvas-key shared_canvas) 0)
	;what draws the frames, a (Render-work), lib/gpu/render_farm.inc: a
	;farm of child.lisp on the nodes, All nodes, or this task, One task
	select :nil render :nil
	frame_time 0 frame_drawn 0 frames 0 frames_us 0
	;One task or All nodes, and how many opcodes, as they were when last
	;closed, (config-save)
	*config* :nil +config_version 100 +config_file (cat (get :home *env*) "opcodes.tre"))

; Bouncer Particle: (model pos_v vel_v angle omega scale scale_phase squash_x squash_y)
; the model is the number of its opcode, see (opcode-model)
(defun create-bouncer (op_sym x y vx vy &optional scale)
	(defq index (if (num? op_sym) op_sym (opcode-index op_sym))
		ang (* (n2q (random 628)) 0.01)
		om (- (* (n2q (random 200)) 0.00015) 0.015)
		phase (* (n2q (random 628)) 0.01)
		s (ifn scale (+ 0.95 (* (n2q (random 25)) 0.01))))
	(bind '(name core_paths outline_paths glow_paths col_outline col_core col_glow hw hh)
		(opcode-model index))
	(defq ca (abs (cos ang)) sa (abs (sin ang))
		ext_x (* s (+ (* hw ca) (* hh sa)))
		ext_y (* s (+ (* hw sa) (* hh ca)))
		clamped_x (max ext_x (min x (- f_width ext_x)))
		clamped_y (max ext_y (min y (- f_height ext_y))))
	(list index
		(Vec2-q clamped_x clamped_y)
		(Vec2-q vx vy)
		ang om s phase 1.0 1.0))

(defun random-bouncer ()
	;one more, of any opcode, from anywhere, going any way
	(create-bouncer (random +opcode_count)
		(n2q (random +scene_width)) (n2q (random +scene_height))
		(* (- (n2q (random 400)) 200.0) 0.012) (* (- (n2q (random 400)) 200.0) 0.012)))

; Spawn an active flock of bouncers covering diverse opcode families proportionally
(defq bouncers (list
		(create-bouncer 'call    (* f_width 0.25) (* f_height 0.25)  2.1  1.7 1.05)   ; Violet (Control)
		(create-bouncer 'add-rr  (* f_width 0.72) (* f_height 0.28) -2.3  1.8 0.95)   ; Lime (Arithmetic)
		(create-bouncer 'cpy-rr  (* f_width 0.50) (* f_height 0.50)  1.7 -2.0 1.10)   ; Amber (Data)
		(create-bouncer 'sqrt-dd (* f_width 0.28) (* f_height 0.70) -1.9  2.2 1.00)   ; Cyan (Float)
		(create-bouncer 'shl-rr  (* f_width 0.75) (* f_height 0.75) -2.0 -1.6 0.90)   ; Yellow (Bitwise)
		(create-bouncer 'push    (* f_width 0.55) (* f_height 0.22)  2.3 -1.5 1.00)   ; Orange (Stack)
		(create-bouncer 'blt-rr  (* f_width 0.35) (* f_height 0.45) -1.6 -2.1 0.95)   ; Hot Pink (Compare)
		(create-bouncer 'alloc   (* f_width 0.70) (* f_height 0.55)  1.9  1.9 0.90)   ; Orange (Memory)
		(create-bouncer 'div-rr (* f_width 0.22) (* f_height 0.82)  2.2 -1.7 1.05))) ; Lime (Arithmetic)

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Opcodes" (+sym_close) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-radio-bar *mode* ("One task" "All nodes") (:font :font_body)) :connect +event_mode)
		(ui-label _ (:text "Opcodes" :font :font_body))
		(. (ui-slider *count* (:maximum (- +max_opcodes +min_opcodes) :portion 30
					:value 15 :min_width 256)) :connect +event_count))
	(ui-label *status* (:text "..." :font :font_body))
	(ui-element *canvas* (ifn shared_canvas (Canvas +scene_width +scene_height 1))))

(defun set-count ()
	;as many opcodes as the slider says, the first of them stay
	(defq want (+ +min_opcodes (get :value *count*)))
	(while (< (length bouncers) want) (push bouncers (random-bouncer)))
	(if (> (length bouncers) want) (setq bouncers (slice bouncers 0 want))))

(defun update-physics ()
	(++ global_tick 0.02)
	(each (lambda (b)
			(bind '(model pos vel angle omega scale phase sq_x sq_y) b)
			(bind '(name core_paths outline_paths glow_paths col_outline col_core col_glow hw hh) (opcode-model model))

			; Update position, rotation, and phase
			(vector-add pos vel pos)
			(setq angle (+ angle omega))
			(setq phase (+ phase 0.045))

			; Relax squash and stretch smoothly back to 1.0
			(setq sq_x (+ sq_x (* (- 1.0 sq_x) 0.12)))
			(setq sq_y (+ sq_y (* (- 1.0 sq_y) 0.12)))

			; Dynamic oriented bounding box extents in world space
			(defq ca (abs (cos angle)) sa (abs (sin angle))
				ext_x (* scale (+ (* hw ca) (* hh sa)))
				ext_y (* scale (+ (* hw sa) (* hh ca))))

			(bind '(x y) pos)
			(bind '(vx vy) vel)

			; Smooth wall reflection with occasional opcode morph on bounce
			; Left wall
			(when (and (< x ext_x) (< vx 0.0))
				(setq vx (abs vx)
					x ext_x
					sq_x 0.75 sq_y 1.25)
				(when (= 0 (random 2))
					(elem-set b 0 (random +opcode_count))))

			; Right wall
			(when (and (> x (- f_width ext_x)) (> vx 0.0))
				(setq vx (neg (abs vx))
					x (- f_width ext_x)
					sq_x 0.75 sq_y 1.25)
				(when (= 0 (random 2))
					(elem-set b 0 (random +opcode_count))))

			; Top wall
			(when (and (< y ext_y) (< vy 0.0))
				(setq vy (abs vy)
					y ext_y
					sq_x 1.25 sq_y 0.75)
				(when (= 0 (random 2))
					(elem-set b 0 (random +opcode_count))))

			; Bottom wall
			(when (and (> y (- f_height ext_y)) (> vy 0.0))
				(setq vy (neg (abs vy))
					y (- f_height ext_y)
					sq_x 1.25 sq_y 0.75)
				(when (= 0 (random 2))
					(elem-set b 0 (random +opcode_count))))

			; Write back updated values
			(elem-set pos +vec2_x x)
			(elem-set pos +vec2_y y)
			(elem-set vel +vec2_x vx)
			(elem-set vel +vec2_y vy)
			(elem-set b 3 angle)
			(elem-set b 6 phase)
			(elem-set b 7 sq_x)
			(elem-set b 8 sq_y)) bouncers))

(defun frame-done (how)
	;the frame is whole and shown, say how long it took
	(setq frames (inc frames) frames_us (+ frames_us (- (pii-time) frame_time)))
	(when (>= frames_us 500000)
		(. *status* :set_text (cat (str (/ frames_us frames 1000)) "."
				(str (% (/ frames_us frames 100) 10)) "ms a frame, "
				(str (length bouncers)) " opcodes, " how))
		(setq frames 0 frames_us 0)))

(defun slice-job (y y1 packed)
	;the message for some rows, with where every opcode is
	(cat (setf-> (str-alloc +slice_size)
			(+slice_shared shared_key) (+slice_y y) (+slice_y1 y1)) packed))

(defun frame-jobs (kind count ready)
	;the jobs of a frame for the nodes, a slice for each of them, and where
	;every opcode is goes out with each slice. Or, to ask if they are
	;ready, each a slice of no rows, which a child answers when it has the
	;scene loaded and has found the canvas
	(setq frame_drawn 0)
	(cond
		(ready (map! (lambda () (slice-job +scene_height +scene_height "")) '() 0 count))
		(:t (defq packed (scene-pack bouncers))
			(map! (# (slice-job (/ (* (!) +scene_height) count)
					(/ (* (inc (!)) +scene_height) count) packed)) '() 0 count))))

(defun next-frame ()
	;a frame of the moment, by the render: out with the nodes, or drawn here
	(setq frame_time (pii-time))
	(if (. render :frame)
		(frame-done (if (eql (. render :mode) :here) "one task" "one task, while the nodes get ready"))))

(defun config-load ()
	;as it was when last closed, or as it is the first time: all the nodes,
	;the slider where the window has it
	(setq *config* (with-read-lock +config_file
			(tree-load (file-stream +config_file))))
	(if (or (not *config*) (nql (. *config* :find :version) +config_version))
		(setq *config* (scatter (Emap) :version +config_version :nodes :t
			:count (get :value *count*))))
	(set *count* :value (max 0 (min (get :maximum *count*) (. *config* :find :count)))))

(defun config-save ()
	(scatter *config* :nodes (= (. *mode* :get_selected) 1) :count (get :value *count*))
	(with-write-lock +config_file
		(tree-save (file-stream +config_file +file_open_write) *config*)))

(defun main ()
	(setq select (task-mboxes +select_size) render (Render-work *canvas* (cat *app_root* "child.lisp")))
	(def render :jobs_fn (const frame-jobs)
		:here_fn (lambda (canvas) (scene-draw canvas (scene-pack bouncers) 0 +scene_height))
		:reply_fn (lambda (msg) (setq frame_drawn (+ frame_drawn (max 0 (getf msg +slice_reply_drawn))))))
	(config-load)
	(.-> *canvas*
		(:fill +scene_back)
		(:set_canvas_flags +canvas_flag_antialias)
		(:set_flags +view_flag_opaque +view_flag_opaque)
		(:swap +swap_write))
	(set-count)
	(. *window* :open)
	;it comes up on all the nodes if it was last time, and their pixels can
	;be shared
	(defq nodes (and shared_canvas (. *config* :find :nodes)))
	(. render :mode (if nodes :cpu :here))
	(. *mode* :set_selected (if nodes 1 0))
	(mail-timeout (elem-get select +select_timer) +rate 0)
	(defq id :t out :nil)
	(while id
		;the render's mail is read with the app's, before the timer, and
		;dealt with
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx)
				;a frame that was out with the nodes is whole
				(when (and out (not (. render :busy)))
					(setq out :nil)
					(frame-done (cat (str (length (lisp-nodes :t))) " nodes, "
							(str frame_drawn) " opcodes drawn over the slices"))))
			((= idx +select_main)
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close)
						(setq id :nil))
					((= id +event_mode)
						(cond
							;one task, the farm's work has stopped
							((/= (. *mode* :get_selected) 1) (. render :mode :here) (setq out :nil))
							((not shared_canvas)
								(. *mode* :set_selected 0)
								(. *status* :set_text "This host has no shared memory for the nodes to draw on"))
							;all the nodes
							((. render :mode :cpu))))
					((. *window* :event msg))))
			(:t ;timer event, the next frame if the last is done
				(mail-timeout (elem-get select +select_timer) +rate 0)
				(unless (. render :busy)
					(set-count)
					(update-physics)
					(next-frame)
					(setq out (. render :busy)))
				(. render :tick))))
	(config-save)
	(. render :close)
	(. *window* :close))
