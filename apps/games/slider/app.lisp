(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")

(enums +event +event_size
	(enum scramble solve)
	(enum click))

(enums +select 0
	(enum main tip))

(defq +config_version 100 +config_file (cat (get :home *env*) "slider.tre")
	*grid_w* 5
	*grid_h* 5
	*tile_count* (* *grid_w* *grid_h*)
	*blank_value* (dec *tile_count*)
	*board* (map! (const !) '() 0 *tile_count*)
	*solved_board* (map! (const !) '() 0 *tile_count*)
	*font* (create-font "fonts/OpenSans-Bold.ctf" 58)
	*running* :t)

(ui-window *window* (:resizable :nil)
	(ui-title-bar *title* "Slider Puzzle" (+sym_close) +event_close)
	(ui-tool-bar *toolbar* ()
		(ui-buttons (+sym_scramble +sym_solve) +event_scramble))
	(ui-grid *grid* (:grid_width *grid_w* :grid_height *grid_h*
			:paper :paper_window :font *font*)
		(each! (lambda () (. (ui-button _ (:min_width 80 :min_height 80))
					:connect (+ +event_click (!)))) '() 0 *tile_count*))
	(ui-label *status* (:text " " :flow_flags +flow_flag_align_hcenter)))

(defun tooltips ()
	(def *window* :tip_mbox (elem-get select +select_tip))
	(ui-tool-tips *toolbar* '("scramble" "solve")))

(defun config-load ()
	(defq board (. (config-kept +config_file +config_version
			(scatter (Emap) :version +config_version :board (list))) :find :board))
	(setq *board* (if (= (length board) *tile_count*) board (cat *solved_board*))))

(defun config-save ()
	(config-keep +config_file (scatter (Emap) :version +config_version :board *board*)))

(defun get-char-for-val (v)
	(if (= v *blank_value*) "" (char (+ 65 v))))

(defun update-view ()
	(defq children (. *grid* :children))
	(defq i 0)
	(while (< i *tile_count*)
		(defq btn (elem-get children i))
		(defq val (elem-get *board* i))
		(def btn :text (get-char-for-val val))
		(if (= val *blank_value*)
			(def btn :paper +argb_grey2)
			(view-variant btn :paper :paper_toolbar))
		(.-> btn (:constrain :t) :dirty)
		(++ i))
	(defq solved (every eql *board* *solved_board*))
	;the theme's green, that a link has
	(def (view-variant *status* :ink (if solved :ink_link :ink_window)) :text (if solved "SOLVED!" " "))
	(.-> *status* :layout :dirty))

(defun swap-tiles (i1 i2)
	(defq temp (elem-get *board* i1))
	(elem-set *board* i1 (elem-get *board* i2))
	(elem-set *board* i2 temp)
	(update-view))

(defun try-move (index)
	(defq blank_idx (find *blank_value* *board*))
	(defq ix (% index *grid_w*) iy (/ index *grid_w*)
		bx (% blank_idx *grid_w*) by (/ blank_idx *grid_w*)
		dist (+ (abs (- ix bx)) (abs (- iy by))))
	(when (= dist 1)
		(swap-tiles index blank_idx)))

(defun scramble ()
	(setq *board* (cat *solved_board*))
	(defq moves 0)
	(while (< moves 400)
		(defq blank_idx (find *blank_value* *board*)
			bx (% blank_idx *grid_w*)
			by (/ blank_idx *grid_w*)
			candidates (list))
		(if (> bx 0) (push candidates (dec blank_idx)))
		(if (< bx (dec *grid_w*)) (push candidates (inc blank_idx)))
		(if (> by 0) (push candidates (- blank_idx *grid_w*)))
		(if (< by (dec *grid_h*)) (push candidates (+ blank_idx *grid_w*)))
		(swap-tiles blank_idx (elem-get candidates (random (length candidates))))
		(++ moves))
	(update-view))

(defun dispatch-action (id)
	(cond
		((= id +event_close)
			(setq *running* :nil))
		((= id +event_scramble)
			(scramble))
		((= id +event_solve)
			(setq *board* (cat *solved_board*))
			(update-view))
		((>= id +event_click)
			(try-move (- id +event_click)))))

(defun main ()
	(defq select (task-mboxes +select_size))
	(config-load)
	(tooltips)
	(. *window* :open)
	(update-view)
	(while *running*
		(defq msg (mail-read (elem-get select (defq idx (mail-select select)))))
		(cond
			((= idx +select_tip)
				(. *window* :tip msg))
			((= (getf msg +ev_msg_type) +ev_type_action)
				(dispatch-action (getf msg +ev_msg_target_id)))
			((. *window* :event msg))))
	(config-save)
	(. *window* :close))
