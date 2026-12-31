(import "usr/env.inc")
(import "gui/lisp.inc")
(import "./board.inc")

(enums +event +event_size
	(enum beginner intermediate expert click))

(ui-window *window* (:resizable :nil)
	(ui-flow window_flow (:flow_flags +flow_down_fill)
		(ui-title-bar *window_title* "Minefield" (+sym_close) +event_close)
		(ui-flow view (:flow_flags +flow_flag_align_hcenter)
			(ui-flow across (:flow_flags +flow_right_fill)
				(ui-label left_pad (:text "" :min_width 25))
				(ui-flow center (:flow_flags +flow_down_fill)
					(ui-label top_pad (:text "" :min_height 15))
					(ui-label game_title (:text "Minefield" :min_width 100 :font (create-font "fonts/OpenSans-Regular.ctf" 20) :flow_flags
								(logior +flow_flag_align_hcenter +flow_flag_align_vcenter)))
					(ui-label _ (:text "" :font :font_window))
					(. (ui-button beginner (:text "Beginner" :min_width 125 :min_height 35)) :connect +event_beginner)
					(ui-label _ (:text ""))
					(. (ui-button medium (:text "Intermediate" :min_width 125 :min_height 35)) :connect +event_intermediate)
					(ui-label _ (:text ""))
					(. (ui-button expert (:text "Expert" :min_width 125 :min_height 35)) :connect +event_expert)
					(ui-label bottom_pad (:text "" :min_height 35)))
				(ui-label right_pad (:text "" :min_width 25))))
		(ui-label status_bar (:text " "))))

;the inks of 1 to 8 mines, on a light paper and on a dark one
(defq +cell_inks_light ''(0xff0000ff 0xff006600 0xffff0000 0xff800080 0xff000000 0xff700000 0xff404040 0xff007a90)
	+cell_inks_dark ''(0xff7ab8ff 0xff86efac 0xffff8080 0xffe0a0ff 0xffffd080 0xffffa070 0xffe8eaee 0xff67e8f9)
	;how high and wide a cell is, opened or not
	+cell_size 34)

(defun colorize (value)
	(if (< 0 value +cell_mine)
		;by the green of the paper, the most of how bright it is
		(elem-get (if (> (logand (>> (get :paper_window *window*) 8) 0xff) 0x7f) +cell_inks_light +cell_inks_dark) (dec value))
		+argb_black))

(defun cell-view (view text)
	; (cell-view view text) -> view
	;a cell of the board: a button till it is opened, then a label
	(def view :text text :border_pad 0 :min_width +cell_size :min_height +cell_size
		:flow_flags (logior +flow_flag_align_hcenter +flow_flag_align_vcenter))
	view)

(defun cell-closed (cell text)
	; (cell-closed cell text) -> button
	(def (defq button (cell-view (Button) text)) :border 1
		:min_width (const (- +cell_size 2)) :min_height (const (- +cell_size 2)))
	(. button :connect (+ +event_click cell)))

(defun cell-open (cell value)
	; (cell-open cell value) -> label
	(def (defq label (cell-view (Label) (cond ((= value 0) "") ((= value +cell_mine) "X") ((str value)))))
		:border 0 :ink (colorize value) :paper (if (= value +cell_mine) +argb_red 0))
	(if (< 0 value +cell_mine) (. label :connect (+ +event_click cell)))
	label)

(defun board-show (cells)
	; (board-show cells)
	;the board of these, and the window made to fit it
	(bind '(gw gh &ignore) difficulty)
	(if game_grid (. game_grid :sub))
	(setq game_grid (Grid))
	(def game_grid :grid_width gw :grid_height gh)
	(view-variant game_grid :paper :paper_toolbar)
	(view-variant game_grid :font :font_window)
	(each (# (. game_grid :add_child %0)) cells)
	;it is in the window as it is measured, where its cells find their look
	(. view :add_child game_grid)
	(bind '(w h) (. game_grid :pref_size))
	(. game_grid :change 0 0 w h)
	(def view :min_width w :min_height h)
	(. *window* :fit))

(defun is-game-over? (&optional lost)
	(defq message "")
	(cond
		(game_over (setq message "You Lost!"))
		((= (length (filter (# (or (eql %0 "f") (eql %0 "b"))) game_map)) (last difficulty))
			(setq message "You Won!" game_over :t))
		(:t :nil))
	(. status_bar :set_text message))

(defun rebuild-board ()
	(board-show (map (lambda (state value)
			(case state
				("f" (cell-closed (!) "F"))
				("b" (cell-closed (!) ""))
				(:t (cell-open (!) value)))) game_map game_board)))

(defun clicked-blank (cell)
	(defq work (list cell))
	(while (defq cell (pop work))
		(unless (eql (elem-get game_map cell) "r")
			(elem-set game_map cell "r")
			(each (lambda (it) (cond
						((= (elem-get game_board it) 0) (push work it))
						((< 0 (elem-get game_board it) +cell_mine) (elem-set game_map it "r"))))
				(elem-get game_adj cell))))
	(rebuild-board))

(defun clicked-flag (cell)
	(elem-set game_map cell "b")
	(rebuild-board))

(defun right-clicked-button (cell)
	(elem-set game_map cell "f")
	(rebuild-board)
	(is-game-over?))

(defun clicked-value (cell)
	(elem-set game_map cell "r")
	(rebuild-board))

(defun clicked-mine (cell)
	(elem-set game_map cell "r")
	(rebuild-board))

(defun board-layout ((gw gh nm))
	(. across :sub)
	(board-show (map! (# (cell-closed (!) "")) '() 0 (* gw gh))))

(defun main ()
	(defq started :nil game (list) game_board (list) game_adj (list) game_map (list)
		first_click :t difficulty (list) game_grid :nil game_over :nil mouse_down 0)
	(. *window* :open)
	(while (cond
			((= (defq id (getf (defq msg (mail-read (task-mbox))) +ev_msg_target_id)) +event_close)
				:nil)
			((= id +event_beginner) (setq started :t) (board-layout (setq difficulty beginner_settings)))
			((= id +event_intermediate) (setq started :t) (board-layout (setq difficulty intermediate_settings)))
			((= id +event_expert) (setq started :t) (board-layout (setq difficulty expert_settings)))
			((and started (not game_over)
					(<= +event_click id (+ +event_click (dec (* (first difficulty) (second difficulty))))))
				(defq cid (- id +event_click))
				(bind '(gw gh gn) difficulty)
				(when first_click (setq first_click :nil game (create-game gw gh gn cid) game_board (first game)
						game_map (second game) game_adj (third game)))
				(cond
					((bits? mouse_down +button_left)
						(cond
							((eql (elem-get game_map cid) "f") (clicked-flag cid))
							((= (elem-get game_board cid) +cell_mine) (clicked-mine cid) (setq game_over :t))
							((= (elem-get game_board cid) 0) (clicked-blank cid))
							((< 0 (elem-get game_board cid) +cell_mine) (clicked-value cid))
							(:t :nil)))
					(:t
						(cond
							((eql (elem-get game_map cid) "b") (right-clicked-button cid))
							((eql (elem-get game_map cid) "f") (clicked-flag cid))
							(:t :nil))))
				(is-game-over?))
			(:t (and (= (getf msg +ev_msg_type) +ev_type_mouse)
					(/= 0 (getf msg +ev_msg_mouse_buttons))
					(setq mouse_down (getf msg +ev_msg_mouse_buttons)))
				(. *window* :event msg))))
	(. *window* :close))
