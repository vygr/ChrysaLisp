;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A game of two sides at a table, all of an app but what is the game's own: its
; window, how it is kept, and the loop.
;
; An app has (table-window) for its window, a class of (Table-game) for what is
; its own, ./game.inc, and for its main (table-main) of one of those. What there
; is as it runs is in the app's own vars, ./vars.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././files/config.inc")
(import "././gui/escape.inc")
(import "././math/scalar.inc")
(import "././math/vector.inc")
(import "././gpu/app_view.inc")
(import "././gpu/smooth.inc")
(import "./light.inc")
(import "./eye.inc")
(import "./play_match.inc")
(import "./panel.inc")

(defmacro table-window (name &optional sites tools picks small many)
	; (table-window name [(form ...) (form ...) (form ...) (w h) num])
	;the window of a game, and the buttons of where else it has games from, in the panel of games, or :none if it has
	;no games of others to show, nor can be drawn. A game of one
	;has tools of its own where who plays each side and how hard the machine is would be, and no others' games. What
	;is picked by a number, a board say, goes by that of the set, at the end. The
	;least size of its picture, and how many sets it has, if they are its own
	(defq small (ifn small '+small) picks (ifn picks '()) many (ifn many '(length *table_sets*)) alone (or tools (eql sites :none)) games (if alone '() '((ui-buttons (+sym_open) +event_library)))
		views (if tools '(+sym_pin +sym_grid) '(+sym_circle +sym_filled_circle +sym_grid))
		view_tips (if tools '("chair" "above") '("white's chair" "black's chair" "above"))
		ends (cond (tools '()) (alone '((ui-buttons (+sym_close_file) +event_give_up))) ('((ui-buttons (+sym_done +sym_close_file) +event_agree))))
		end_tips (if (and alone (not tools)) '("give up") '("agree draw" "give up")) sites (if (or (not sites) alone) '() sites)
		side_tips (if tools '() '((ui-tool-tips *white* '("person" "machine")) (ui-tool-tips *black* '("person" "machine"))
			(ui-tool-tips *level* '("quick" "a second" "five seconds"))))
		tools (ifn tools '((ui-label _ (:text "White" :font :font_body))
			(. (ui-radio-bar *white* (+sym_manual +sym_full_auto)) :connect +event_white)
			(ui-label _ (:text "Black" :font :font_body))
			(. (ui-radio-bar *black* (+sym_manual +sym_full_auto)) :connect +event_black)
			(. (ui-radio-bar *level* (+sym_level_easy +sym_level_normal +sym_level_hard) (:paper :paper_toolbar2 :row_start :t)) :connect +event_level))))
	(static-qqp (progn
		(ui-window *window* (:resizable :nil)
			(ui-title-bar _ ,name (+sym_close +sym_max +sym_min) +event_close)
			(ui-app-bars
				(ui-tool-bar *run* (:paper :paper_toolbar2)
					(ui-buttons (+sym_run_hold) +event_run))
				(ui-tool-bar *game* ()
					(ui-buttons (+sym_new +sym_undo +sym_redo) +event_new)
					~ends)
				(ui-tool-bar *through* (:paper :paper_toolbar2)
					(ui-buttons (+sym_media_start +sym_prev +sym_media_play +sym_next +sym_media_end) +event_first)
					~games)
				~tools
				(. (ui-radio-bar *view* ,views) :connect +event_view)
				(ui-smooth-bar)
				~picks
				(ui-label _ (:text "Set" :font :font_body))
				(. (ui-spinner *set* (:value 1 :minimum 1 :maximum ,many)) :connect +event_set))
			;the time of day, which goes on as the game does, and is dragged to another
			(. (ui-slider *day* (:value 0 :maximum 1000 :portion 1 :min_height 12)) :connect +event_day)
			(ui-app-view ,small
				;the games there are to look at, over the picture, (table-panel-show)
				(ui-flow *panel* (:flow_flags +flow_down_fill :filled :paper_window :paper :paper_window)
					(ui-textfield *player* (:font :font_body :hint_text "player's name..." :clear_text ""))
					(ui-grid *sites* (:grid_height 1 :font :font_body)
						(ui-buttons ("Famous") +event_famous)
						~sites
						(ui-buttons ("File...") +event_open))
					(ui-status *said* (:text "" :font :font_small))
					(ui-scroll *list_scroll* +scroll_flag_vertical (:child_fill +scroll_flag_both)
						(ui-items *list* ())))))
		(ui-tool-tips *run* '("pause, Esc"))
		(ui-tool-tips *game* '("new game" "take back" "make again" ~end_tips))
		(ui-tool-tips *through* '("first" "back, left" "play" "on, right" "last" "games"))
		~side_tips
		(ui-tool-tips *view* ',view_tips))))

(defun table-chairs ()
	; (table-chairs)
	;the signs of the two chairs, the full circle and the empty one, by the theme: in a light ink it is the full
	;one that is white, and in a dark one the empty
	(defq light (> (logand (>>> (get :ink_window *env*) 8) 0xff) 0x7f))
	(unless (or (not (get :sides game)) (eql light ink_light))
		(setq ink_light light)
		(each (# (def (. %0 :dirty) :text (num-to-utf8 %1)))
			(slice (. *view* :children) +seat_white (inc +seat_black))
			(if light (list +sym_filled_circle +sym_circle) (list +sym_circle +sym_filled_circle)))))

(defun table-draw ()
	; (table-draw)
	(bind '(dt seconds) (app-frame-clock :t))
	(bind '(w h) size)
	(day-on day_at)
	(table-lamp-by-day)
	(bind '(eye forward right up high flat) (table-eye))
	(defq vals (cat (lit-eye eye forward right up high w h flat) (table-light) (list (list 'mirrors_deep +mirrors))))
	(. smooth :draw vals (. board :reads) moving)
	(++ frames))

(defun table-set (num)
	; (table-set num)
	(setq set_on num)
	(. lit :materials (. game :materials num lamp_on)))

(defun table-board-on ()
	; (table-board-on)
	;the board of the game put on the table, with no men on it yet
	(setq board (. game :board) glide :nil stands (map! (lambda () :nil) (list) 0 +squares) fit_of :nil))

(defun table-config-file ()
	; (table-config-file) -> path
	(cat (get :home *env*) (to-lower (get :name game)) ".tre"))

(defun table-config ()
	; (table-config) -> map
	;which view, and the eye as it is turned from that: round, up, flat and how near; the chair last sat in, and how
	;far round and up from it; where in the day it is; and the game as text, :nil for a new one, how far on in it is
	;looked at, :nil the last of it, what each side has used of its time, and had at each place of it if it tells
	(scatter (Emap) :version (get :version game) :running :t :zoom 1 :sides (ifn (get :sides game) (list +by_person +by_person)) :level 1 :set 0
		:view +seat_white :eye (doubles +chair_round +chair_up 0d 1d) :seat +seat_white :sat (doubles +chair_round +chair_up)
		:day (n2i +day_first) :game :nil :at :nil :used (list 0 0) :times :nil
		;whose games were last asked for, and what the game keeps of its own
		:player "" :own :nil
		;how it is smoothed, (. smooth :kept)
		:smoothed :nil))

(defun table-config-back ()
	; (table-config-back)
	;all as it was left. What was kept may be of a game with more sets than this
	(defq least (# (max 0 (min %0 (dec %1)))) eye (. *config* :find :eye))
	(app-run-show *run* (setq running (. *config* :find :running)))
	(setq sides (. *config* :find :sides) used (. *config* :find :used) timed_at (. *config* :find :times) level (least (. *config* :find :level) (length *levels*)))
	(when (get :sides game)
		(. *white* :set_selected (first sides))
		(. *black* :set_selected (second sides))
		(. *level* :set_selected level))
	(def *set* :value (inc (least (. *config* :find :set) (get :sets game))))
	(.-> *set* :layout :dirty_all)
	(table-set (dec (get :value *set*)))
	(table-view (least (. *config* :find :view) +seat_size))
	(bind '(round up flat near) eye)
	(setq round_by round up_by up flat_by (min flat (get :over_flat game)) near_by near)
	;from over the board, the chair it goes back to is as that was left
	(if (= from +seat_over)
		(when (defq sat (. *config* :find :sat))
			(setq seat (. *config* :find :seat) sat_round (first sat) sat_up (second sat)))
		(table-seat-keep))
	(. *player* :set_text (. *config* :find :player))
	(if (defq own (. *config* :find :own)) (. game :keep_back own))
	(if (defq text (. *config* :find :game)) (. match :read text))
	(if (defq at (. *config* :find :at)) (. match :show at)))

(defun table-config-save ()
	; (table-config-save)
	;a view on its way is kept as what it was going to, and what an older one had here is not kept on
	(bind '(round up flat) (if swing (elem-get swing +swing_to) (list round_by up_by (if unflat 0d flat_by))))
	(setq *config* (scatter (table-config) :running running :zoom zoom :spot (hold-spot) :sides sides :level level :set set_on
		:view from :eye (doubles round up flat near_by) :seat seat :sat (doubles sat_round sat_up) :day (n2i (. day :at)) :used used :times timed_at :game (. match :write) :at (if (. match :last?) :nil (get :at match))
		:player (get :clear_text *player*) :own (. game :keep) :smoothed (. smooth :kept)))
	(config-keep (table-config-file) *config*))

(defun table-near (by)
	; (table-near by)
	;the eye so many times as far off as it is, within how far it may be
	(setq near_by (max +eye_near (min +eye_far (* near_by by))))
	(table-stir))

(defun table-making ()
	; (table-making) -> (what left)
	;what the first frame waits for besides its shaders, (hold-on?)
	(. game :making))

(defun table-next-frame ()
	; (table-next-frame)
	(and glide (not (. render :busy)) (table-put))
	(if swing (table-swing))
	(if unflat (table-unflat))
	(setq moving (or glide (< (pii-time) stir_till)))
	(cond
		;it is the GPU's to draw or it is not drawn
		((or (. render :busy) (not (. render :gpu?))))
		((hold-on? (const table-making)))
		((and (not moving) (. smooth :done?) (or (not running) (< (pii-time) day_due)) (not shown) (eql want size)))
		(:t (defq start (pii-time))
			(when shown
				(app-canvas-show)
				(if (table-panel-open?) (table-panel-place)))
			(app-canvas-new)
			;its hands go so slowly that the picture goes on from what it was, as it does with the day
			(if (notevery (const =) clock_shows (table-used)) (table-lay))
			(table-draw)
			(setq given start day_due (+ start +day_every) frame_took (- (pii-time) start))
			(. smooth :frame frame_took (get :took render)))))

(defun table-no-gpu ()
	; (table-no-gpu)
	;the window, with only why there is nothing in it, till it is closed
	(hold-open (get :name game) +hold_no_gpu (get :sizes game) 0)
	(while (/= (getf (defq msg (mail-read (task-mbox))) +ev_msg_target_id) +event_close)
		(. *window* :event msg))
	(. *window* :close))

(defun table-play ()
	; (table-play)
	(defq name (get :name game) service (mail-declare (mail-mbox) (cat "@" name) (cat name " 1.0")))
	(setq *config* (config-kept (table-config-file) (get :version game) (table-config)))
	(hold-open name "By Chris and Claude" (get :sizes game) (. *config* :find :zoom) (. *config* :find :spot))
	;the timer is last, what is first in the list is read first, and a frame can take longer than a tick
	(setq timer_at (+ +select_size (get :mboxes game)) select (task-mboxes (inc timer_at))
		think (. game :thinker (elem-get select +select_think_task) (elem-get select +select_think_reply)) render (lit-render *canvas*) lit (Lit render) day (Day *day* (n2d (. *config* :find :day)) +day_slow))
	(def lit :glass +glass_moving :sun_wide +light_wide :beam_far +lamp_far :beam_big (third (. game :lamp)) :beam_cone +lamp_cone)
	(setq smooth (Smooth lit (list *smooth* *rays*) (. *config* :find :smoothed)))
	(hold-ready '())
	;nothing is drawn while a player thinks, and the next move is not to wait for the GPU's child to begin again
	(def render :idle :nil)
	(setq picker (Picker (elem-get select +select_picker)))
	(. *panel* :hide)
	(def *list* :item_fn (const table-game-row))
	(. game :open)
	(table-config-back)
	(table-board-on)
	(table-chairs)
	(table-go)
	(def *window* :tip_mbox (elem-get select +select_tip))
	(setq due (+ (pii-time) +app_timer_rate))
	(mail-timeout (elem-get select timer_at) +app_timer_rate 0)
	(while id
		(bind '(idx msg) (. render :read select timer_at))
		(cond
			((not idx) (if (app-frame-due? frame_took +pace) (table-next-frame)))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_main)
				;a finger's as the mouse's, and two of them nearer the further apart they go
				(setq msg (touch-event msg (# (table-near (recip %0)))))
				(cond
					((= (setq id (view-event msg +event_run)) +event_close) (setq id :nil))
					((= id +event_run) (table-run-flip))
					((app-common id (get :sizes game)) (table-stir))
					((= id +event_new) (table-new))
					((= id +event_undo) (table-undo))
					((= id +event_redo) (table-redo))
					((= id +event_agree) (table-say +ended_agreed))
					((= id +event_give_up) (table-say +ended_resigned))
					((= id +event_first) (table-show 0))
					((= id +event_auto)
						(cond
							((nor auto (empty? (get :moves match)))
								(if (. match :last?) (table-show 0))
								(table-auto :t))
							(:t (table-auto :nil))))
					((= id +event_back) (table-show (dec (get :at match))))
					((= id +event_on) (table-show (inc (get :at match))))
					((= id +event_last) (table-show (length (get :moves match))))
					((or (= id +event_white) (= id +event_black))
						(table-think-stop)
						(setq sides (list (. *white* :get_selected) (. *black* :get_selected)) picked :nil made :nil)
						(and (<= from +seat_black) (/= (table-seat-of-sides) from) (table-view (table-seat-of-sides) :t))
						(table-put))
					((= id +event_level) (setq level (. *level* :get_selected)))
					((= id +event_view)
						;the chair that is sat in already is as it first was
						(and (= (defq to (elem-get (get :seats game) (. *view* :get_selected))) from) (/= to +seat_over) (setq sat_round +chair_round sat_up +chair_up))
						(table-view to :t))
					((= id +event_smooth) (. smooth :pick) (table-stir))
					((= id +event_rays) (. smooth :next) (table-stir))
					((= id +event_set) (table-set (dec (get :value *set*))) (table-settle))
					((= id +event_day) (. day :drag) (table-stir))
					((= id +event_library) (table-panel-show (not (table-panel-open?))))
					((= id +event_famous) (table-games-open (get :famous game) "famous games"))
					((= id +event_open) (. picker :ask :open "Open games..." :nil (get :ending game) :nil (get :folder game) :nil (list (cat "downloads/" (get :folder game)))))
					((= id +event_item) (table-game-pick (get :entry_at (. *window* :find_id (getf msg +ev_msg_action_source_id)))))
					((. game :event id msg))
					((. *window* :typing msg) (. *window* :event msg))
					((app-key? msg)
						(when (defq key (app-key-held msg))
							(cond
								((. game :key key))
								((= key +sc_left) (table-show (dec (get :at match))))
								((= key +sc_right) (table-show (inc (get :at match))))))
						(. *window* :event msg))
					((app-on-view? msg +ev_type_wheel)
						(when (/= (defq turns (getf msg +ev_msg_wheel_y)) 0)
							(table-near (if (> turns 0) 0.94d 1.06d))))
					((app-on-view? msg +ev_type_mouse)
						(defq buttons (getf msg +ev_msg_mouse_buttons) at (app-stick msg))
						(cond
							((. game :pointer msg buttons at))
							((and (/= buttons 0) (= pressed 0))
								;what is no square to press turns the board, and so does any other button. A square to
								;go to is only aimed at till the button is let go of
								(setq pressed_at at again :nil aimed :nil drag_by (table-drag-way msg)
									turning (or (not (bits? buttons +button_left)) (not (defq square (table-square-seen msg)))
										(nor (setq aimed (and picked (nempty? (. match :to picked square)))) (setq again (eql square picked)) (table-click square)))))
							;from straight over it takes a drag, and no press that shakes, and then it is seen as by an eye
							((and (/= buttons 0) turning (or (< flat_by 1d) (table-dragged? at)))
								(setq swing :nil)
								(and (> flat_by 0d) (not unflat) (setq unflat (list (pii-time) flat_by)))
								(setq round_by (+ round_by (* drag_by +drag_turn (- (first at) (first pointer))))
									up_by (max +eye_low (min (max +eye_high up_by) (- up_by (* +drag_turn 0.5d (- (second at) (second pointer)))))))
								(table-seat-keep)
								(table-stir))
							((and (= buttons 0) (/= pressed 0) picked (not turning))
								;he goes to the square the button is let go of on, if he may, whether he is taken there
								;or it was pressed. One that was picked already and is taken nowhere is put down
								(cond
									((or aimed (table-dragged? at))
										(defq square (table-square-seen msg :t))
										(and square (or aimed (not made)) (nempty? (. match :to picked square)) (table-click square)))
									(again (table-click picked)))))
						(setq pressed buttons pointer at)
						(. *window* :event msg))
					((. *window* :event msg))))
			((= idx +select_think_task) (. think :launched msg))
			((= idx +select_think_reply) (. think :heard msg))
			((= idx +select_games) (table-games-came msg))
			((= idx +select_picker) (if (defq file (. picker :took msg)) (table-games-open file (cat "games in " file))))
			((< idx timer_at) (. game :mail idx msg))
			(:t (table-time) (table-think) (table-next-frame)
				(setq due (max (+ due +app_timer_rate) (pii-time)))
				(mail-timeout (elem-get select timer_at) (max 1 (- due (pii-time))) 0)
				(. render :tick)
				(when (defq rate (app-frame-rate (hold-up?)))
					(table-chairs)
					(. *status* :set_text (cat (table-status) (cond ((. smooth :fit rate) (cat "  |  " (str rate) " fps" (. smooth :status))) ((. smooth :best?) "  |  max quality") (""))))))))
	(table-think-stop)
	(. picker :close)
	(table-config-save)
	(. game :close)
	(. render :close)
	(setq service :nil)
	(. *window* :close))

(defun table-main (what)
	; (table-main game)
	;an app's main: a game played, what of one is its own (Table-game) has
	(setq game what)
	(if (> (gpu-format) +gpu_code_none) (table-play) (table-no-gpu)))
