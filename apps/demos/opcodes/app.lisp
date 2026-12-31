(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/gpu/render_rows.inc")
(import "./scene.inc")

(enums +event +event_size
	(enum mode count))

(enums +select 0
	(enum main timer))

(defq +rate (/ +second 60)
	+min_opcodes 9 +max_opcodes 240 global_tick 0.0
	;what draws the frames, a (Render-rows), lib/gpu/render_rows.inc: a
	;child on each of the nodes, All nodes, or this task, One task
	select :nil render :nil
	;One task or All nodes, and how many opcodes, as they were when last
	;closed, (config-save)
	*config* :nil +config_version 100 +config_file (cat (get :home *env*) "opcodes.tre"))

; Bouncer Particle: a +bounce, scene.inc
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
		;the slider as tall as it is, not as the row
		(ui-flow _ (:flow_flags (bit-mask +flow_flag_right +flow_flag_lastw +flow_flag_align_vcenter))
			(. (ui-slider *count* (:maximum (- +max_opcodes +min_opcodes) :portion 30
						:value 15 :min_width 256)) :connect +event_count)))
	(ui-element *canvas* (rows-canvas +scene_width +scene_height))
	(ui-label *status* (:text "..." :font :font_body)))

(defun set-count ()
	;as many opcodes as the slider says, the first of them stay
	(defq want (+ +min_opcodes (get :value *count*)))
	(while (< (length bouncers) want) (push bouncers (random-bouncer)))
	(if (> (length bouncers) want) (setq bouncers (slice bouncers 0 want))))

(defun opcode-morph (b)
	; (opcode-morph b)
	;a bouncer that hits a wall is another opcode from then, half the time
	(if (= (random 2) 0) (elem-set b +bounce_model (random +opcode_count))))

(defun update-physics ()
	(++ global_tick 0.02)
	(each (lambda (b)
			(enum-bind +bounce b model at vel angle rate scale phase sq_x sq_y)
			(bind '(name core_paths outline_paths glow_paths col_outline col_core col_glow hw hh) (opcode-model model))

			; Update position, rotation, and phase
			(vec-add at vel at)
			(setq angle (+ angle rate))
			(setq phase (+ phase 0.045))

			; Relax squash and stretch smoothly back to 1.0
			(setq sq_x (+ sq_x (* (- 1.0 sq_x) 0.12)))
			(setq sq_y (+ sq_y (* (- 1.0 sq_y) 0.12)))

			; Dynamic oriented bounding box extents in world space
			(defq ca (abs (cos angle)) sa (abs (sin angle))
				ext_x (* scale (+ (* hw ca) (* hh sa)))
				ext_y (* scale (+ (* hw sa) (* hh ca))))

			(bind '(x y) at)
			(bind '(vx vy) vel)

			; Smooth wall reflection with occasional opcode morph on bounce
			; Left wall
			(when (and (< x ext_x) (< vx 0.0))
				(setq vx (abs vx)
					x ext_x
					sq_x 0.75 sq_y 1.25)
				(opcode-morph b))

			; Right wall
			(when (and (> x (- f_width ext_x)) (> vx 0.0))
				(setq vx (neg (abs vx))
					x (- f_width ext_x)
					sq_x 0.75 sq_y 1.25)
				(opcode-morph b))

			; Top wall
			(when (and (< y ext_y) (< vy 0.0))
				(setq vy (abs vy)
					y ext_y
					sq_x 1.25 sq_y 0.75)
				(opcode-morph b))

			; Bottom wall
			(when (and (> y (- f_height ext_y)) (> vy 0.0))
				(setq vy (neg (abs vy))
					y (- f_height ext_y)
					sq_x 1.25 sq_y 0.75)
				(opcode-morph b))

			; Write back updated values
			(elem-set at +vec2_x x)
			(elem-set at +vec2_y y)
			(elem-set vel +vec2_x vx)
			(elem-set vel +vec2_y vy)
			(elem-set b +bounce_angle angle)
			(elem-set b +bounce_phase phase)
			(elem-set b +bounce_sq_x sq_x)
			(elem-set b +bounce_sq_y sq_y)) bouncers))

(defun config-load ()
	;as it was when last closed, or as it is the first time: all the nodes,
	;the slider where the window has it
	(setq *config* (config-kept +config_file +config_version
		(scatter (Emap) :version +config_version :nodes :t
			:count (get :value *count*))))
	(set *count* :value (max 0 (min (get :maximum *count*) (. *config* :find :count)))))

(defun config-save ()
	(scatter *config* :nodes (= (. *mode* :get_selected) 1) :count (get :value *count*))
	(config-keep +config_file *config*))

(defun main ()
	(setq select (task-mboxes +select_size) render (Render-rows *canvas* (cat *app_root* "child.lisp") *status*
			(lambda () (scene-pack bouncers)) (const scene-draw) (lambda () (cat (str (length bouncers)) " opcodes"))))
	(config-load)
	(.-> *canvas*
		(:fill +scene_back)
		(:set_canvas_flags +canvas_flag_antialias)
		(:set_flags +view_flag_opaque +view_flag_opaque)
		(:swap +swap_write))
	(set-count)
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
					(set-count)
					(update-physics)
					(. render :next))
				(. render :tick))))
	(config-save)
	(. render :close)
	(. *window* :close))
