(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")

(enums +event +event_size
	(enum scramble solve)
	(enum click))

(enums +select 0
	(enum main tip timer))

;a card face down, shown for now, or one of a pair found
(enums +card 0
	(enum hidden shown matched))

; Configuration and State
(defq +config_version 100 +config_file (cat (get :home *env*) "pairs.tre")
	*grid_w* 10
	*grid_h* 5
	*tile_count* (* *grid_w* *grid_h*)
	; The pool of characters to form pairs from
	*char_pool* "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789!@#$%^&*"
	; Settings
	*match_score* 10
	*mismatch_penalty* 1
	; Game State
	*values* (list)		; The hidden characters (as integer codes)
	*states* (list)		; A +card each
	*score* 0
	*first_pick* :nil		; Index of first card flipped
	*locked* :nil			; UI lock during mismatch timer
	*font* (create-font "fonts/OpenSans-Bold.ctf" 32)
	*running* :t)

(ui-window *window* (:resizable :nil)
	(ui-title-bar *title* "Find Pairs" (+sym_close) +event_close)
	(ui-tool-bar *toolbar* ()
		(ui-buttons (+sym_scramble +sym_peek) +event_scramble))
	(ui-grid *grid* (:grid_width *grid_w* :grid_height *grid_h*
			:paper :paper_window :font *font*)
		(each! (lambda () (. (ui-button _ (:min_width 60 :min_height 60))
					:connect (+ +event_click (!)))) '() 0 *tile_count*))
	(ui-label *status* (:text "Score: 0" :flow_flags +flow_flag_align_hcenter)))

(defun tooltips ()
	(def *window* :tip_mbox (elem-get select +select_tip))
	(ui-tool-tips *toolbar* '("scramble" "solve/peek")))

(defun config-default ()
	(scatter (Emap)
		:values (list)
		:states (list)
		:score 0))

(defun update-view ()
	(defq children (. *grid* :children)
		i 0
		all_matched :t)
	(while (< i *tile_count*)
		(defq btn (elem-get children i)
			val (elem-get *values* i)
			state (elem-get *states* i))
		(cond
			((= state +card_hidden)
				(def btn :text "" :paper +argb_grey4 :ink +argb_white)
				(setq all_matched :nil))
			((= state +card_shown)
				(def btn :text (char val) :paper +argb_white :ink +argb_black)
				(setq all_matched :nil))
			((= state +card_matched)
				(def btn :text (char val) :paper +argb_green :ink +argb_white)))
		(.-> btn (:constrain :t) :dirty)
		(++ i))
	(if all_matched
		(def *status* :text (cat "WINNER! Score: " (str *score*)) :paper +argb_green)
		(def *status* :text (cat "Score: " (str *score*)) :paper (get :paper_window *env*)))
	(.-> *status* :layout :dirty))

(defun scramble ()
	; Convert string to list of char codes, shuffle, select subset, duplicate, shuffle again
	(defq all_chars (shuffle (map code *char_pool*))
		pool (slice all_chars 0 (/ *tile_count* 2)))
	(setq *values* (shuffle (cat pool pool))
		*states* (map! (lambda () +card_hidden) '() 0 *tile_count*)
		*score* 0
		*first_pick* :nil
		*locked* :nil)
	(update-view))

(defun config-load ()
	(defq data (config-kept +config_file +config_version
			(scatter (Emap) :version +config_version :values (list) :states (list) :score 0)))
	(cond
		((/= (length (. data :find :values)) *tile_count*) (scramble))
		(:t (setq *values* (. data :find :values)
				*states* (. data :find :states)
				*score* (. data :find :score)
				*first_pick* :nil
				*locked* :nil)

			; Find currently selected tiles
			(defq picks (list))
			(each (lambda (s) (if (= s +card_shown) (push picks (!)))) *states*)

			(cond
				((= (length picks) 1)
					; One card revealed, restore state
					(setq *first_pick* (first picks)))
				((> (length picks) 1)
					; Was saved during a mismatch/lock state. Reset these specific tiles to hidden.
					(each (# (elem-set *states* %0 +card_hidden)) picks))))))

(defun config-save ()
	(config-keep +config_file (scatter (Emap) :version +config_version
			:values *values* :states *states* :score *score*)))

(defun try-click (index)
	(and (not *locked*)
		(= (elem-get *states* index) +card_hidden) ; Can only click hidden tiles
		(if *first_pick*
			; Second selection
			(progn
				(elem-set *states* index +card_shown)
				(update-view)

				(defq val1 (elem-get *values* *first_pick*)
					val2 (elem-get *values* index))

				(if (eql val1 val2)
					(progn
						; Match found
						(elem-set *states* *first_pick* +card_matched)
						(elem-set *states* index +card_matched)
						(setq *score* (+ *score* *match_score*)
							*first_pick* :nil)
						(update-view))
					; Mismatch
					(setq *score* (- *score* *mismatch_penalty*)
						*locked* :t)
					; Set timer to hide cards after delay
					(mail-timeout (elem-get select +select_timer) +second 0)
					(update-view)))
			; First selection
			(setq *first_pick* index)
			(elem-set *states* index +card_shown)
			(update-view))))

(defun solve ()
	; Cheat function: reveal all
	(setq *states* (map (lambda (&ignore) +card_matched) *states*))
	(update-view))

(defun dispatch-action (id)
	(cond
		((= id +event_close)
			(setq *running* :nil))
		((= id +event_scramble)
			(scramble))
		((= id +event_solve)
			(solve))
		((>= id +event_click)
			(try-click (- id +event_click)))))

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
			((= idx +select_timer)
				; Mismatch timer fired - hide temporary cards
				(when *locked*
					(setq *states* (map (lambda (s) (if (= s +card_shown) +card_hidden s)) *states*)
						*first_pick* :nil
						*locked* :nil)
					(update-view)))
			((= (getf msg +ev_msg_type) +ev_type_action)
				(dispatch-action (getf msg +ev_msg_target_id)))
			((. *window* :event msg))))

	(config-save)
	(. *window* :close))
