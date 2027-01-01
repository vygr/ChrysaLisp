(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/math/scalar.inc")
(import "lib/math/vector.inc")
(import "lib/math/view.inc")
(import "lib/gpu/day.inc")
(import "lib/gpu/app_view.inc")
(import "lib/gui/escape.inc")
(import "lib/consts/numbers.inc")
(import "lib/consts/scodes.inc")
(import "lib/task/away.inc")
(import "lib/nest/lit.inc")
(import "apps/system/files/picker.inc")
(import "./sets.inc")
(import "./framing.inc")
(import "./board.inc")
(import "./match.inc")
(import "./think.inc")
(import "./book.inc")
(import "./games.inc")

(enums +event +event_size
	(enum prev music next)
	(enum run)
	(enum new undo redo agree give_up)
	(enum first back auto on last)
	(enum library famous)
	(group site (enum lichess chesscom))
	(enum open item)
	(enum white black level view set day))

;the timer is last, what is first in the list is what is read first, and
;a frame can take longer than a tick
(enums +select 0
	(enum main tip think_task think_reply book games picker timer))

;who plays a side
(enums +by 0
	(enum person machine))

;the views there are: from white's chair and from black's, and, with its lines side by side, from
;straight over it
(enums +seat 0
	(enum white black over))

;how far round and how far up the eye is from a chair, till it is dragged to another
(defq +chair_round (n2d 0.45) +chair_up (n2d 0.62))

(defq +sizes ''((640 480) (1024 768) (1280 960)) +small ''(640 480) +pace 2
	;held still, a ray more to every pixel each frame, on the picture so far, till it has so many
	+still_times 32
	;how many mirrors are seen, each in the one before
	+mirrors 2
	;how all was left, the game too, and the version of that, the 2D Chess before this had 100; how long the
	;machine may think of a move, by how hard it is to be
	*config* :nil +config_version 101 +config_file (cat (get :home *env*) "chess.tre")
	*levels* (list (/ +second 5) +second (* 5 +second))
	;how long after a move of a game that plays itself the next is made, and how long a site is waited on
	;before it may be asked again
	+auto_time (* 2 +second) +fetch_patience (* 60 +second)
	;the games that come with it, the panel they are picked from, its width and how far in it is
	+famous (cat *app_root* "data/famous.pgn") +panel_w 400 +panel_in 8
	;how long a man takes to go to his square, and how high he goes on the way, a knight over others; the same of
	;one who goes to or from behind the board, over them all; and, of more than there are in a move, how long each
	;takes and how long after the one before he goes
	+glide_time 450000 +glide_high (const (n2d 5)) +glide_knight (const (n2d 36))
	+glide_over_time 800000 +glide_over (const (n2d 85)) +glide_move 2 +glide_all_time 1100000 +glide_next 30000
	;how long the picture is drawn as one that moves after what last moved in it
	+stir_time 150000
	;how long a view from straight over takes to see as an eye does, as it is turned by hand
	+unflat_time 400000
	;how far up the eye is straight over it. And how long it takes to come round to a view, how much of that is
	;its going out, and its coming in, how far round is as near either way, and how much of the lens is left, its
	;eye as much further off, as it comes to where its lines are side by side
	+over_up (const (n2d 1.57)) +swing_time 2000000 +swing_out (const (n2d 0.3)) +swing_half (const (n2d 2.5)) +lens (const (n2d 0.42)) +lens_left (const (n2d 0.25)) +flat_off (const (n2d 600))
	;how far a drag of all of the picture turns the board, how low and high the eye may go, and how near and far,
	;of as far as has all of it in the frame; and how far the pointer goes, of half the picture, before it is a
	;man that is dragged
	+drag_least (const (n2d 0.03))
	+drag_turn (const (n2d 3)) +eye_low (const (n2d 0.12)) +eye_high (const (n2d 1.5)) +eye_near (const (n2d 0.35)) +eye_far (const (n2d 1.6))
	;how high a man of each kind is, a +piece, and half how wide, for one to be picked by where he is seen
	*man_highs* '(32 44 52 40 60 68) +man_half (const (n2d 7))
	;how a pawn is said to be made another, by its key
	*made_keys* (list +sc_q +sc_r +sc_b +sc_n)
	;the light of the sky, the sun's by day and by night the moon's: how wide it is, for how soft its shadows are,
	;how much higher it is than the day's own, that is low for a land, how bright each is, and where in the day the
	;first game begins, in (day-state)'s seconds; how many times slower than those it goes, a day and a night in some
	;66 minutes; and how often a picture that is held still has a ray more of it, us, so no shadow is seen to jump
	+light_wide (n2d 0.05) +sky_lift (n2d 3) +sun_gain (n2d 1.35) *moon_light* '(0.24 0.3 0.44) +day_first (n2d 40) +day_slow (n2d 6) +day_every 250000
	;the lamp on the table: how dark it is as it comes on, its light, near white, how far it reaches, how big it
	;is, for how soft its shadows are, and where its light, that is straight down and out, ends and is full
	+lamp_dark (n2d 0.1) *lamp_light* '(1.95 1.87 1.72) +lamp_far (n2d 1400) +lamp_big (n2d 16) +lamp_cone (doubles (n2d 0.06) (n2d 0.25))
	;what there is of the room, which is all a metal has to mirror: low and high by night, how much more as the
	;lamp is on, and by day, over how much of the sky comes in, warm so that gold is not green by it
	*night_low* '(0.06 0.07 0.1) *night_high* '(0.08 0.1 0.16) *lamp_room* '(0.3 0.28 0.24) *day_room* '(0.18 0.13 0.04) +haze_in (n2d 0.65)
	;how far is seen, many times as far as the eye ever is, as on its way to see its lines side by side that is
	;further than a world in the air is seen; and the dark of the room about the table
	+far (n2d 8000) +backdrop (apply (const doubles) (map (const n2d) '(0.05 0.048 0.055 1))))

(defq select :nil id :t render :nil given 0 frame_took 0 due 0 since (pii-time) frame_last (pii-time) frames 0
	want +small size +small shown :nil zoom 1 held (list) began (pii-time)
	board :nil lit :nil set_on 0
	;the eye: how far round and up it is, how far off of what has all in the frame, and which view it is; and
	;where that is, for what it was worked out
	round_by +chair_round up_by +chair_up near_by +double_1 flat_by +double_0 unflat :nil from +seat_white swing :nil fit :nil fit_of :nil
	;the chair last sat in, and how far round and up the eye is from a chair, as it was last dragged: the same
	;from either, and come back to from over the board
	seat +seat_white sat_round +chair_round sat_up +chair_up
	;how much of the way off it is to where the board is in the frame whichever way it is turned, as it comes
	;right round: once out, round, and once in, not out and in for each corner that goes by
	round_off +double_0
	;how many rays a pixel has had, held still, and is it moving
	still_time 0 moving :t
	;the picture moves till then, and the men that are on their way, (own man from to began takes high over) each,
	;and what is to be done after that, each a function that sets another going
	stir_till 0 glide :nil after (list)
	;each man as he is seen, (man place), by the square he began on, :nil where there was none
	stands (map! (lambda () :nil) (list) 0 +squares)
	;the game, who plays each side, how hard the machine is, and what it thinks with, and till when it does
	match (Match) sides (list +by_person +by_machine) level 1 think :nil think_till :nil
	;the day as it is, (day-on), how long it has gone on here, seconds, and when that was last seen to, and when
	;a picture held still is next to have more of it
	day :nil day_at +double_0 day_seen (pii-time) day_due 0 sun_at :nil moon_way :nil sun :nil haze :nil above :nil daylight :nil shine :nil night +double_0 lamp_on :nil
	;what each side has used of its time, white's and then black's, us; what the clock shows of it, secs, and what
	;it was as the last move was made; and of a game that tells, what it was at each place in it, (pgn-used)
	used (list 0 0) clock_shows :nil clock_moved :nil timed_at :nil
	;the square that is picked, the moves that wait for what a pawn is to be, and the pointer: its
	;buttons, where it was, where it was pressed, was that on the man picked already, was it on a square he may go
	;to, and is the board turned by it
	picked :nil made :nil pressed 0 pointer '(0 0) pressed_at '(0 0) again :nil aimed :nil turning :nil drag_by +double_-1
	;does the machine play on, (run-flip)
	running :t
	;the book, :nil till it is there, is it still to come, what the game is called by it, and of how much of what moves that is
	book :nil book_due :t opening "" opening_of :nil
	;does the game play itself, when its next move is due, and the one shown, of the list
	auto :nil auto_due 0 game_at :nil
	;the file of the games of the list, and those, till when a site is waited on, and the file picker
	games_file :nil games (list) fetch_till 0 picker :nil
	;is the theme's ink a light one, (chairs-show)
	ink_light 0)

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Chess" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags (bit-mask +flow_flag_right +flow_flag_fillh))
		(ui-tool-bar *run* (:paper :paper_toolbar2)
			(ui-buttons (+sym_run_hold) +event_run))
		(ui-tool-bar *game* ()
			(ui-buttons (+sym_new +sym_undo +sym_redo +sym_done +sym_close_file) +event_new))
		(ui-tool-bar *through* (:paper :paper_toolbar2)
			(ui-buttons (+sym_media_start +sym_prev +sym_media_play +sym_next +sym_media_end) +event_first)
			(ui-buttons (+sym_open) +event_library))
		(ui-label _ (:text "White" :font :font_body))
		(. (ui-radio-bar *white* (+sym_manual +sym_full_auto)) :connect +event_white)
		(ui-label _ (:text "Black" :font :font_body))
		(. (ui-radio-bar *black* (+sym_manual +sym_full_auto)) :connect +event_black)
		(. (ui-radio-bar *level* (+sym_level_easy +sym_level_normal +sym_level_hard) (:paper :paper_toolbar2)) :connect +event_level)
		(. (ui-radio-bar *view* (+sym_circle +sym_filled_circle +sym_grid)) :connect +event_view)
		(ui-label _ (:text "Set" :font :font_body))
		(. (ui-spinner *set* (:value 1 :minimum 1 :maximum (length *sets*))) :connect +event_set))
	;the time of day, which goes on as the game does, and is dragged to another
	(. (ui-slider *day* (:value 0 :maximum 1000 :portion 1 :min_height 12)) :connect +event_day)
	(ui-app-view +small
		;the games there are to look at, over the picture, (panel-show)
		(ui-flow *panel* (:flow_flags +flow_down_fill :filled :paper_window :paper :paper_window)
			(ui-textfield *player* (:font :font_body :hint_text "player's name..." :clear_text ""))
			(ui-grid *sites* (:grid_height 1 :font :font_body)
				(ui-buttons ("Famous" "Lichess" "Chess.com" "File...") +event_famous))
			(ui-status *said* (:text "" :font :font_small))
			(ui-scroll *list_scroll* +scroll_flag_vertical (:child_fill +scroll_flag_both)
				(ui-items *list* ())))))

(ui-tool-tips *run* '("pause, Esc"))
(ui-tool-tips *game* '("new game" "take back" "make again" "agree draw" "give up"))
(ui-tool-tips *through* '("first" "back, left" "play" "on, right" "last" "games"))
(ui-tool-tips *white* '("person" "machine"))
(ui-tool-tips *black* '("person" "machine"))
(ui-tool-tips *level* '("quick" "a second" "five seconds"))
(ui-tool-tips *view* '("white's chair" "black's chair" "above"))

(defun chairs-show ()
	; (chairs-show)
	;the signs of the two chairs, the full circle and the empty one, by the theme: in a light ink it is the full
	;one that is white, and in a dark one the empty
	(defq light (> (logand (>>> (get :ink_window *env*) 8) 0xff) 0x7f))
	(unless (eql light ink_light)
		(setq ink_light light)
		(each (# (def (. %0 :dirty) :text (num-to-utf8 %1)))
			(slice (. *view* :children) +seat_white (inc +seat_black))
			(if light (list +sym_filled_circle +sym_circle) (list +sym_circle +sym_filled_circle)))))

(defun three (nums)
	; (three (num num num)) -> doubles
	(apply (const doubles) (map (const n2d) nums)))

(defun ended? ()
	; (ended?) -> :t | :nil
	(/= (. match :ended) +ended_not))

(defun shown? ()
	; (shown?) -> :t | :nil
	;is it a game of others, by its names, and not one played here
	(nempty? (get :tags match)))

(defun clock-on? ()
	; (clock-on?) -> :t | :nil
	;does the clock go: from a game's first move to its end, while it is the last of it that is looked at, and as a
	;game of others plays itself, for how long each side's moves are here; but not for one that has its own times
	(cond
		(timed_at :nil)
		(auto (and (shown?) (not (. match :last?))))
		((and (> (get :at match) 0) (. match :last?) (not (ended?))))))

(defun time-tick ()
	; (time-tick)
	;the day goes on, and apart from it the time of the side to move, and both wait as the game is held, (run-flip)
	(defq now (pii-time) gone (- now day_seen))
	(setq day_seen now)
	(when (and running (not (hold-up?)))
		(setq day_at (+ day_at (/ (n2d gone) +double_second)))
		(when (clock-on?)
			(defq side (if (. match :black?) 1 0))
			(elem-set used side (+ (elem-get used side) gone)))))

(defun used-secs ()
	; (used-secs) -> (secs secs)
	(map (# (/ %0 +second)) used))

(defun used-said ()
	; (used-said) -> str
	;what each side has used, h:mm:ss
	(join (map (# (cat (str (/ %0 3600)) ":" (pad (% (/ %0 60) 60) 2 "0") ":" (pad (% %0 60) 2 "0"))) (used-secs)) " - "))

(defun lamp-by-day ()
	; (lamp-by-day)
	;the lamp on or off, by how dark it is, the picture made anew with it
	(unless (eql lamp_on (defq on (> night +lamp_dark)))
		(setq lamp_on on still_time 0)
		(. lit :materials (set-materials set_on lamp_on))))

(defun light-vals ()
	; (light-vals) -> ((name val) ...)
	;the sun as the day has it, less and less till it is down, and then the moon, more and more, (day-state); and
	;the lamp while it is on
	(defq strong (vec-length sun) sunny (> (vec-dot sun sun_at) +double_0)
		room (lambda (by_day by_night)
			(defq has (nums-add (nums-scale (nums-add (nums-scale by_day +haze_in) (three *day_room*)) (- +double_1 night)) (nums-scale (three by_night) night)))
			(if lamp_on (nums-add has (three *lamp_room*)) has)))
	(list (list 'sun (vec-norm (nums-mul sun (const (doubles +double_1 +sky_lift +double_1)))))
		(list 'light (if sunny (nums-scale shine (* strong +sun_gain)) (nums-scale (three *moon_light*) strong)))
		(list 'haze (room haze *night_low*)) (list 'above (room above *night_high*))
		(list 'beam_at (const (doubles (n2d +set_lamp_x) (n2d (- +set_lamp_high 3)) +double_0))) (list 'beam_way (const (doubles +double_0 +double_-1 +double_0)))
		(list 'beam (if lamp_on (three *lamp_light*) (const (doubles +double_0 +double_0 +double_0))))
		(list 'backdrop +backdrop) (list 'about +vox_sky_air) (list 'far +far) (list 'night +double_0) (list 'water_clock +double_0) (list 'look +vox_look_all)))

(defun eye-now ()
	; (eye-now) -> (eye forward right up high flat)
	;where the eye is, its ways, how high what it sees is, and are its lines side by side. All of the board is
	;in the frame, (board-fit), and then as much nearer or further as the wheel has it. As it comes to where
	;its lines are side by side its lens is less, and so it is further off
	(bind '(w h) size)
	(defq out (doubles (* (sin round_by) (cos up_by)) (sin up_by) (neg (* (cos round_by) (cos up_by)))) forward (nums-scale out +double_-1)
		right (vec-norm (vec-cross-3d forward (doubles +double_0 +double_1 +double_0))) up (vec-cross-3d right forward)
		flat (= flat_by +double_1) lens (* +lens (- +double_1 (* flat_by (- +double_1 +lens_left)))) spread (view-spread lens w h)
		is (doubles round_by up_by flat_by spread round_off))
	(unless (eql is fit_of)
		(setq fit_of is fit (board-fit right up forward spread lens flat))
		(if (> round_off +double_0)
			(setq fit (map (# (+ %0 (* round_off (- %1 %0)))) fit (board-fit right up forward spread lens flat *fit_round*)))))
	(bind '(across high off) fit)
	(defq off (* off near_by) middle (nums-add (nums-scale right across) (nums-scale up high)))
	(list (nums-add middle (nums-scale out (if flat +flat_off off))) forward right up (if flat off lens) flat))

(defun stir ()
	; (stir)
	;the picture is another from now, and drawn as one that moves for a while
	(setq stir_till (+ (pii-time) +stir_time)))

(defun settle ()
	; (settle)
	;the picture is another from now, and nothing in it goes on moving: all of it, smooth, at once
	(setq stir_till 0 still_time 0))

(defun square-place (at)
	; (square-place at) -> doubles
	(square-at (logand at 7) (>> at 4)))

(defun glide-place (go now)
	; (glide-place go time) -> (place part)
	;where a man on his way is, and how much of it he has gone. One that slides is off the board by a little as
	;he goes, a knight more, and one that goes over the others is up at once and down at the last
	(bind '(own man from to began takes high over) go)
	(defq part (max +double_0 (min +double_1 (/ (n2d (- now began)) (n2d takes)))) k (ease-unit part) off (- (* +double_2 k) +double_1)
		off (* off off) off (if over (* off off) off))
	(list (nums-add (nums-add (nums-scale from (- +double_1 k)) (nums-scale to k)) (doubles +double_0 (* high (- +double_1 off)) +double_0)) part))

(defun men-lay ()
	; (men-lay)
	;all the men as they stand, the marks, and the hands of the clock
	(. board :clear)
	;no two are cut from the same of what they are of, and each is from the same wherever he goes
	(each (lambda (stand)
			(when stand
				(bind '(man place) stand)
				(. board :man (dec (logand man 7)) (bits? man +man_black) place (!))))
		stands)
	;nothing is marked but while a man is picked, to show where he may go
	(when picked
		(. board :show +part_picked (square-place picked) :t)
		(each (# (defq to (move-to %0))
				(. board :show (if (= (. match :man to) 0) +part_may +part_take) (square-place to) (/= (. match :man to) 0)))
			(filter (# (= (move-from %0) picked)) (get :legal match))))
	(. (. board :clock (setq clock_shows (used-secs)) clock_moved (. match :black?)) :send))

(defun men-put ()
	; (men-put)
	;all the men where they are now, those that go somewhere on their way
	(defq now (pii-time))
	(when glide
		(setq glide (filter (lambda (go)
				(bind '(place part) (glide-place go now))
				(bind '(own man from to &ignore) go)
				;he is what he was till he is there, a pawn that is to be another man
				(elem-set stands own (if (< part +double_1) (list (first (elem-get stands own)) place) (list man to)))
				(< part +double_1)) glide))
		(if (empty? glide) (setq glide :nil)))
	(men-lay)
	(cond
		(glide (stir))
		((nempty? after) (defq next (first after)) (setq after (rest after)) (next))
		(:t (settle))))

(defun men-go ()
	; (men-go)
	;the game is at another place: each man who is to be somewhere else than he is seen goes there from that,
	;whatever has changed, a move, one taken back, or all of a game. Who is taken goes to his rank behind the
	;board, over the others, and comes from there so
	(if timed_at (setq used (elem-get timed_at (get :at match))))
	(setq clock_moved (used-secs))
	(defq now (pii-time) men (. match :men) was stands goes (list) still (list))
	(setq stands (map! (lambda () :nil) (list) 0 +squares))
	(each (lambda ((own man at slot))
			(defq to (if at (square-place at) (aside-at (bits? man +man_black) slot)) stand (elem-get was own))
			(cond
				((and stand (defq go (some (lambda (go) (bind '(was_own was_man from was_to &ignore) go)
							(and (= was_own own) (= was_man man) (eql was_to to) go)) (ifn glide '()))))
					;on his way there already
					(elem-set stands own stand)
					(push still go))
				((and stand (nql (second stand) to))
					(elem-set stands own stand)
					;one from behind the board, or from up in the air, goes over the others as well
					(defq from (second stand) over (or (not at) (> (abs (second from)) +glide_high)))
					(push goes (list own man from to now (if over +glide_over_time +glide_time)
						(cond (over +glide_over) ((= (logand man 7) +man_knight) +glide_knight) (+glide_high)) over)))
				((elem-set stands own (list man to)))))
		men)
	;more than a move has in it, and they all go over, one after the other, but none lands before the last is up
	(if (> (length goes) +glide_move)
		(setq goes (map (lambda ((own man from to began &ignore)) (list own man from to (+ began (* (!) +glide_next)) +glide_all_time +glide_over :t)) goes)))
	(setq glide (if (nempty? (defq goes (cat still goes))) goes))
	(men-put))

(defun side-by ()
	; (side-by) -> +by
	;who plays the side to move
	(elem-get sides (if (. match :black?) 1 0)))

(defun think-stop ()
	; (think-stop)
	(. think :stop)
	(setq think_till :nil))

(defun auto-button ()
	; (auto-button) -> button
	(elem-get (. *through* :children) (const (- +event_auto +event_first))))

(defun auto-set (on)
	; (auto-set :t | :nil)
	;a game that is there made to play itself, from its start if it is at its end, or to stop
	(setq auto on auto_due (+ (pii-time) +auto_time))
	(def (. (auto-button) :dirty) :highlighted on))

(defun move-make (move)
	; (move-make move)
	(think-stop)
	(setq after (list) picked :nil made :nil timed_at :nil)
	(auto-set :nil)
	;it is no more the game of who its names are of
	(def match :tags (pmap))
	(. match :play move)
	(men-go))

(defun match-show (at)
	; (match-show at)
	;gone to a place in the game
	(think-stop)
	(setq picked :nil made :nil after (list))
	(. match :show at)
	;one of others is timed again from its start
	(and (shown?) (= (get :at match) 0) (setq used (list 0 0)))
	;a game that plays itself goes on from there
	(setq auto_due (+ (pii-time) +auto_time))
	(men-go))

(defun match-new ()
	; (match-new)
	(think-stop)
	(setq picked :nil made :nil after (list) used (list 0 0) timed_at :nil)
	(auto-set :nil)
	(def match :tags (pmap))
	(. match :start +fen_start (list))
	(men-go))

(defun undo-one ()
	; (undo-one)
	;the move before this place taken back, as it is seen to go, and so (redo-one) the next made again
	(if (> (get :at match) 0) (. match :undo 1))
	(men-go))

(defun redo-one ()
	; (redo-one)
	(. match :show (length (get :moves match)))
	(. match :redo)
	(men-go))

(defun steps-go (step)
	; (steps-go lambda)
	;a move, and the machine's too if a person plays it and it is theirs to go, one after the other
	(setq after (if (and (find +by_machine sides) (= (side-by) +by_person)) (list step) (list)))
	(step))

(defun match-undo ()
	; (match-undo)
	;the last move of a person's taken back, and what the machine said to it
	(think-stop)
	(auto-set :nil)
	(setq picked :nil made :nil)
	(steps-go undo-one))

(defun match-redo ()
	; (match-redo)
	;what was last taken back made again, as much of it as is taken back at once
	(think-stop)
	(auto-set :nil)
	(setq picked :nil made :nil)
	(steps-go redo-one))

(defun match-say (ended)
	; (match-say +ended)
	(unless (ended?)
		(think-stop)
		(. (. match :show (length (get :moves match))) :say ended)
		(men-go)))

(defun made-pick (kind)
	; (made-pick kind)
	;what the pawn that waits is to be
	(if (defq move (some (# (if (= (move-made %0) kind) %0)) (ifn made '()))) (move-make move)))

(defun square-click (at)
	; (square-click at) -> :t | :nil
	;a square is clicked by a person whose move it is: a man of theirs is picked, as the button goes down, or the
	;one that is goes there, as it is let go of. :nil if there is nothing in it
	(cond
		((or (ended?) (/= (side-by) +by_person)) :nil)
		((and picked (nempty? (defq moves (. match :to picked at))))
			(if (= (length moves) 1)
				(move-make (first moves))
				;a second press is a queen, else by its key
				(if made (made-pick +man_queen) (setq made moves)))
			:t)
		((defq own (some (# (if (= (move-from %0) at) %0)) (get :legal match)))
			(setq made :nil picked (if (eql picked at) :nil at))
			(men-put)
			:t)
		(picked (setq picked :nil made :nil) (men-put) :nil)))

(defun pointer-ray (msg)
	; (pointer-ray msg) -> (from way)
	;the line of sight a mouse event of the picture is on
	(bind '(x y) (app-stick msg)) (bind '(w h) size) (bind '(eye forward right up high flat) (eye-now))
	(defq to (nums-add (nums-scale right (* x (view-spread high w h))) (nums-scale up (* y high))))
	(if flat (list (nums-add eye to) forward) (list eye (nums-add forward to))))

(defun box-span (from way lo hi)
	; (box-span from way lo hi) -> :nil | t
	;how far on a line goes into a box
	(defq in +double_0 out (const (n2d 100000)))
	(each (lambda (f w l h)
			(cond
				((< (abs w) (const (/ +double_1 (n2d 100000)))) (unless (<= l f h) (setq out +double_-1)))
				(:t (defq a (/ (- l f) w) b (/ (- h f) w))
					(setq in (max in (min a b)) out (min out (max a b))))))
		from way lo hi)
	(if (<= in out) in))

(defun board-met (from way)
	; (board-met from way) -> :nil | place
	;where a ray that goes down comes to the top of the board, or to that on and on past its edges
	(if (< (second way) +double_0) (nums-add from (nums-scale way (/ (second from) (neg (second way)))))))

(defun drag-way (msg)
	; (drag-way msg) -> +double_1 | +double_-1
	;which way the board turns as it is dragged to the right by where a mouse event is, so that what is held
	;goes with the hand: the half of it beyond its middle one way, and the half this side of that the other
	(bind '(from way) (pointer-ray msg))
	(defq p (board-met from way))
	(if (and p (< (- (* (third p) (cos round_by)) (* (first p) (sin round_by))) +double_0)) +double_1 +double_-1))

(defun square-seen (msg &optional drop)
	; (square-seen msg [:t]) -> :nil | at
	;the square a mouse event is on: that of the man who is seen there, or that of the board. A man of the side
	;to move is always himself, but where one is let go of, drop; of any other it is the board behind him, if the
	;man that is picked may go there and may not to that of this one
	(bind '(from way) (pointer-ray msg))
	(defq near (const (n2d 100000)) man_at :nil board_at :nil)
	(each! (lambda ()
			(defq at (!) man (if (bits? at +off_board) 0 (. match :man at)))
			(when (/= man 0)
				(defq place (square-place at) half (doubles +man_half +double_0 +man_half)
					t (box-span from way (nums-sub place half) (nums-add place (doubles +man_half (n2d (elem-get *man_highs* (dec (logand man 7)))) +man_half))))
				(and t (< t near) (setq near t man_at at))))
		'() 0 +squares)
	(when (defq p (board-met from way))
		(defq file (n2i (floor (- +double_4 (/ (first p) (const (n2d +set_square))))))
			rank (n2i (floor (+ +double_4 (/ (third p) (const (n2d +set_square)))))))
		(and (<= 0 file 7) (<= 0 rank 7) (setq board_at (+ file (* rank +rank)))))
	(defq may (# (and picked %0 (nempty? (. match :to picked %0)))))
	(cond
		((may man_at) man_at)
		((and man_at (not drop) (eql (bits? (. match :man man_at) +man_black) (. match :black?))) man_at)
		((may board_at) board_at)
		(man_at)
		(board_at)))

(defun dragged? (at)
	; (dragged? (x y)) -> :t | :nil
	;has the pointer gone so far since it was pressed that a man is taken along by it, and it is no press alone
	(> (vec-length (apply (const doubles) (map (const -) at pressed_at))) +drag_least))

(defun view-of-sides ()
	; (view-of-sides) -> +seat
	;the chair to sit in by who plays: white's, unless only black is a person
	(if (and (= (first sides) +by_machine) (= (second sides) +by_person)) +seat_black +seat_white))

(defun turn-near (turn)
	; (turn-near turn) -> turn
	;the same way round, no more than half of one from none
	(- turn (* (floor (+ (/ turn +double_2pi) +double_1/2)) +double_2pi)))

(defun seat-round (to)
	; (seat-round +seat) -> turn
	(if (= to +seat_black) +double_pi +double_0))

(defun seat-keep ()
	; (seat-keep)
	;the eye has been dragged: how it is turned from its chair, if it is in one, is kept
	(when (<= from +seat_black)
		(setq seat from sat_round (turn-near (- round_by (seat-round from))) sat_up up_by)))

(defun seat-view (to)
	; (seat-view +seat) -> (round up flat)
	;where the eye is in a chair, turned as it was left. One that was dragged round to the other's side is there
	;already as the other is sat in
	(and (/= to seat) (> (abs sat_round) +double_hpi) (setq sat_round (turn-near (+ sat_round +double_pi))))
	(setq seat to)
	(list (+ (seat-round to) sat_round) sat_up +double_0))

(defun view-set (to &optional slow)
	; (view-set +seat [:t])
	;the eye gone to one of the views, or on its way there, the shorter way round, or, half way round, by the side
	;the lamp is not on
	(bind '(round up flat) (if (= to +seat_over) (list +double_0 +over_up +double_1) (seat-view to)))
	(defq by (turn-near (- round round_by))
		by (if (and (> (abs by) +swing_half) (< (sin (+ round_by (* by +double_1/2))) +double_0)) (- by (if (> by +double_0) +double_2pi (neg +double_2pi))) by)
		round (+ round_by by))
	(setq from to unflat :nil swing (if slow (list (pii-time) (list round_by up_by flat_by) (list round up flat))))
	(unless slow (setq round_by round up_by up flat_by flat round_off +double_0))
	(. *view* :set_selected to)
	(if swing (stir) (settle)))

(defun swing-on ()
	; (swing-on)
	;the eye on its way to a view, begun and ended gently
	(bind '(began_at was to) swing)
	(defq part (min +double_1 (/ (n2d (- (pii-time) began_at)) (const (n2d +swing_time)))) k (* part part (- +double_3 (* +double_2 part))))
	(bind '(round up flat) (map (# (+ %0 (* k (- %1 %0)))) was to))
	(setq round_by round up_by up flat_by flat
		round_off (if (> (abs (- (first to) (first was))) +double_hpi) (ease-unit (/ (min part (- +double_1 part)) +swing_out)) +double_0))
	(if (= part +double_1) (setq round_by (first to) up_by (second to) flat_by (third to) swing :nil))
	(if swing (stir) (settle)))

(defun unflat-on ()
	; (unflat-on)
	;the lines of sight that were side by side, straight over the board, on their way to those of an eye
	(bind '(began_at was) unflat)
	(defq part (min +double_1 (/ (n2d (- (pii-time) began_at)) (const (n2d +unflat_time)))))
	(setq flat_by (* was (- +double_1 (ease-unit part))))
	(if (= part +double_1) (setq unflat :nil flat_by +double_0))
	(stir))

(defun think-tick ()
	; (think-tick)
	;the machine's part of a tick: it begins on a move that is its own, and makes the best it has when it is time
	(cond
		((or glide (nempty? after)))
		(auto
			(cond
				((. match :last?) (auto-set :nil))
				((and running (not (hold-up?)) (>= (pii-time) auto_due))
					(match-show (inc (get :at match))))))
		(think_till
			(. think :refresh)
			(when (and (> (get :deep think) 0) (or (> (pii-time) think_till) (. think :known?)))
				(defq best (get :best think))
				;only one of those there are
				(if (find best (get :legal match)) (move-make best) (think-stop))))
		((and running (. match :last?) (not (hold-up?)) (= (side-by) +by_machine) (not (ended?)))
			;from the book while it has one, only one of those there are
			(cond
				((and book (defq move (book-pick book (get :mind match))) (find move (get :legal match))) (move-make move))
				(:t (. think :begin (get :mind match))
					(setq think_till (+ (pii-time) (elem-get *levels* level))))))))

(defun run-flip ()
	; (run-flip)
	;the machine held, what it was thinking let go of, or let play on. A person may move, and go about in the
	;game, while it is
	(setq running (not running))
	(unless running (think-stop))
	(app-run-show *run* running))

(defun opening-name ()
	; (opening-name) -> str
	;what the game's opening is called, "" if it is not known, worked out again only as the moves are others
	(defq moves (get :moves match) at (get :at match))
	(and book (nand opening_of (= (first opening_of) at) (eql (second opening_of) moves))
		(setq opening_of (list at moves) opening (ifn (book-name book (get :fen match) moves at) "")))
	opening)

(defun match-status ()
	; (match-status) -> str
	;how the game stands, its last moves, what it is called, and what the machine makes of it
	(defq at (get :at match) texts (get :texts match) ended (. match :ended) black (. match :black?) from (logand (max 0 (- at 6)) -2) tags (get :tags match))
	(cat
		(if running "" "Paused  |  ")
		(if (pfind tags "White") (cat (apply (const games-said) (map (# (ifn (pfind tags %0) "?")) '("White" "Black" "Date" "Event"))) "  |  ") "")
		(cond
			(made "Q, R, B or N, or press again for a queen")
			((and (= ended +ended_resigned) (defq won (get :won match))) (if (eql won "1-0") "White wins" "Black wins"))
			((or (= ended +ended_mate) (= ended +ended_resigned)) (cat (elem-get +ended_texts ended) ", " (if black "white" "black") " wins"))
			((/= ended +ended_not) (elem-get +ended_texts ended))
			((cat (if black "Black" "White") " to move" (if (mind-checked? (get :mind match)) ", check" ""))))
		(if (every (const (# (= %0 0))) used) "" (cat "  |  " (used-said)))
		(if (= at 0) "" "  |  ")
		(join (map! (# (cat (if (= (logand (!) 1) 0) (cat (str (inc (/ (!) 2))) ". ") "") %0)) (list texts) from at) " ")
		(if (. match :last?) "" (cat "  |  move " (str at) " of " (str (length texts))))
		(if (eql (defq name (opening-name)) "") "" (cat "  |  " name))
		(if (and think_till (> (get :deep think) 0)) (cat "  |  " (str (get :deep think)) " deep") "")))

(defun draw-frame ()
	; (draw-frame)
	(bind '(dt seconds) (app-frame-clock :t))
	(bind '(w h) size)
	(day-on day_at)
	(lamp-by-day)
	(bind '(eye forward right up high flat) (eye-now))
	(defq vals (cat (lit-eye eye forward right up high w h flat) (light-vals) (list (list 'mirrors_deep +mirrors)) (lit-deep +lit_meets +lit_meets +lit_turns)))
	;one that moves is as smooth as the first of one held still, and it is the frames there are that are fewer, so
	;nothing is seen to change as it stops
	(defq drawn (. lit :draw_still vals (. board :reads) (or moving (= still_time 0))))
	(setq still_time (if moving 0 drawn))
	(++ frames))

(defun set-pick (num)
	; (set-pick num)
	(setq set_on num)
	(. lit :materials (set-materials num lamp_on)))

(defun config-default ()
	(scatter (Emap) :version +config_version :zoom 1 :sides (list +by_person +by_machine) :level 1 :set 0
		;which view, and the eye as it is turned from that: round, up, flat and how near; the chair last sat in,
		;and how far round and up from it; where in the day it is; and the game, a PGN, :nil for a new one,
		;how far on in it is looked at, :nil the last of it, what each side has used of its time, and had at each place
	;of it if it tells
		:view +seat_white :eye (doubles +chair_round +chair_up +double_0 +double_1) :seat +seat_white :sat (doubles +chair_round +chair_up) :day (n2i +day_first) :game :nil :at :nil :used (list 0 0) :times :nil
		;whose games were last asked for
		:player ""))

(defun config-back ()
	; (config-back)
	;all as it was left. What was kept may be of a Chess with more sets than this
	(defq least (# (max 0 (min %0 (dec %1)))) eye (. *config* :find :eye))
	(setq sides (. *config* :find :sides) used (. *config* :find :used) timed_at (. *config* :find :times) level (least (. *config* :find :level) (length *levels*)))
	(. *white* :set_selected (first sides))
	(. *black* :set_selected (second sides))
	(. *level* :set_selected level)
	(def *set* :value (inc (least (. *config* :find :set) (length *sets*))))
	(.-> *set* :layout :dirty_all)
	(set-pick (dec (get :value *set*)))
	(view-set (least (. *config* :find :view) +seat_size))
	(bind '(round up flat near) eye)
	(setq round_by round up_by up flat_by flat near_by near)
	;from over the board, the chair it goes back to is as that was left
	(if (= from +seat_over)
		(when (defq sat (. *config* :find :sat))
			(setq seat (. *config* :find :seat) sat_round (first sat) sat_up (second sat)))
		(seat-keep))
	(. *player* :set_text (. *config* :find :player))
	(if (defq text (. *config* :find :game)) (. match :read text))
	(if (defq at (. *config* :find :at)) (. match :show at)))

(defun config-save ()
	; (config-save)
	;a view on its way is kept as what it was going to, and what an older Chess had here is not kept on
	(bind '(round up flat) (if swing (third swing) (list round_by up_by (if unflat +double_0 flat_by))))
	(setq *config* (scatter (config-default) :zoom zoom :spot (hold-spot) :sides sides :level level :set set_on
		:view from :eye (doubles round up flat near_by) :seat seat :sat (doubles sat_round sat_up) :day (n2i (. day :at)) :used used :times timed_at :game (. match :write) :at (if (. match :last?) :nil (get :at match))
		:player (get :clear_text *player*)))
	(config-keep +config_file *config*))

(defun panel-place ()
	; (panel-place)
	;the panel where it goes over the picture, down its right side
	(bind '(w h) (. *backdrop* :get_size))
	(. *backdrop* :add_front *panel*)
	(.-> *panel* (:change (- w +panel_w +panel_in) +panel_in +panel_w (- h (* 2 +panel_in))) :dirty_all))

(defun panel-open? ()
	; (panel-open?) -> :t | :nil
	;a view that is hidden is in nothing
	(if (penv *panel*) :t))

(defun game-row (at)
	; (game-row at) -> button
	;a game of the list, how it ended, a draw as a half, and by who, when and what
	(enum-bind +games (elem-get games at) white black result date event)
	(def (defq button (Button)) :text (cat (if (eql result "1/2-1/2") "1/2" result) "  " (games-said white black date event)) :entry_at at :border 0
		:highlighted (eql at game_at) :flow_flags (bit-mask +flow_flag_right +flow_flag_align_vcenter))
	(view-variant button :font :font_body)
	(. button :connect +event_item))

(defun games-show (file what said)
	; (games-show file games said)
	;the list of a file's games in the panel, and what is said of them
	(setq games_file file games (ifn what (list)) game_at :nil)
	(. *said* :set_text said)
	(. *list* :set_count (length games))
	(.-> *list_scroll* :layout :dirty_all))

(defun games-open (file what)
	; (games-open file what)
	;a file on the disc, its games, and what they are
	(defq has (ifn (games-list file) (list)))
	(games-show file has (if (empty? has) (cat "no games in " file) (cat (str (length has)) " " what))))

(defun panel-show (on)
	; (panel-show :t | :nil)
	;the panel of games put up, the famous ones in it at first, or taken away
	(cond
		;in its place first, as what is in it is measured there
		(on (panel-place)
			(unless games_file (games-open +famous "famous games")))
		(:t (. *panel* :hide)))
	(def (. (last (. *through* :children)) :dirty) :highlighted on))

(defun game-pick (at)
	; (game-pick at)
	;a game of the list, from its start, playing itself, all of the board in sight
	(when (defq text (games-one games_file (elem-get games at)))
		(think-stop)
		(setq picked :nil made :nil after (list) used (list 0 0) game_at at running :t)
		(app-run-show *run* running)
		(. match :read text)
		(setq timed_at (pgn-used (get :tags match) text (length (get :moves match))))
		(. match :show 0)
		(auto-set :t)
		(. *list* :refresh)
		(panel-show :nil)
		(men-go)))

(defun games-ask (site)
	; (games-ask +site)
	;the latest games of the player named asked for, by a task of its own. One at a time, as the sites ask
	(defq player (trim (get :clear_text *player*)) name (elem-get +site_names site))
	(cond
		((eql player "") (. *said* :set_text (cat "type a player's name at " name)))
		((> fetch_till (pii-time)) (. *said* :set_text "still asking..."))
		(:t ;what may come yet of one that was given up on is not waited for
			(elem-set select +select_games (mail-mbox))
			(setq fetch_till (+ (pii-time) +fetch_patience))
			(. *said* :set_text (cat "asking " name " for " player "..."))
			(task-away (cat *app_root* "games.inc") `(games-fetch ,site ,player) (elem-get select +select_games)))))

(defun games-came (msg)
	; (games-came msg)
	;what a site gave, or what there was of that player already, and why there is no more
	(setq fetch_till 0)
	(if (defq came (away-value msg))
		(progn
			(bind '(file has why) came)
			(defq many (length has) said (cat (str many) " games"))
			(cond
				((not why) (games-show file has said))
				((> many 0) (games-show file has (cat said " from before: " why)))
				((. *said* :set_text why))))
		(. *said* :set_text "that did not work")))

(defun making ()
	; (making) -> (what left)
	;what the first frame waits for besides its shaders, (hold-on?): the book, the once it is not kept
	(list "the book of openings" (if book_due 1 0)))

(defun next-frame ()
	; (next-frame)
	(and glide (not (. render :busy)) (men-put))
	(if swing (swing-on))
	(if unflat (unflat-on))
	(setq moving (or glide (< (pii-time) stir_till)))
	(cond
		;it is the GPU's to draw or it is not drawn
		((or (. render :busy) (not (. render :gpu?))))
		((hold-on? (const making)) (setq frame_last (pii-time)))
		((and (not moving) (>= still_time +still_times) (or (not running) (< (pii-time) day_due)) (not shown) (eql want size)))
		(:t (defq start (pii-time))
			(when shown
				(app-canvas-show)
				(if (panel-open?) (panel-place)))
			(app-canvas-new)
			;its hands go so slowly that the picture goes on from what it was, as it does with the day
			(if (notevery (const =) clock_shows (used-secs)) (men-lay))
			(draw-frame)
			(setq given start day_due (+ start +day_every) frame_took (- (pii-time) start)))))

(defun no-gpu ()
	; (no-gpu)
	;the window, with only why there is nothing in it, till it is closed
	(hold-open "Chess" "It needs a GPU, and there is none here" +sizes 0)
	(while (/= (getf (defq msg (mail-read (task-mbox))) +ev_msg_target_id) +event_close)
		(. *window* :event msg))
	(. *window* :close))

(defun play ()
	; (play)
	(defq service (mail-declare (mail-mbox) "@Chess" "Chess 1.0"))
	(setq *config* (config-kept +config_file +config_version (config-default)))
	(hold-open "Chess" "By Chris and Claude" +sizes (. *config* :find :zoom) (. *config* :find :spot))
	(setq select (task-mboxes +select_size) think (Think (elem-get select +select_think_task) (elem-get select +select_think_reply)) render (lit-render *canvas*) lit (Lit render) day (Day *day* (n2d (. *config* :find :day)) +day_slow))
	(def lit :sun_wide +light_wide :beam_far +lamp_far :beam_big +lamp_big :beam_cone +lamp_cone)
	(hold-ready '())
	;nothing is drawn while a player thinks, and the next move is not to wait for the GPU's child to begin again
	(def render :idle :nil)
	(setq board (Board (staunton)) picker (Picker (elem-get select +select_picker)))
	(. *panel* :hide)
	(def *list* :item_fn (const game-row))
	(task-away (cat *app_root* "book.inc") '(book-ready) (elem-get select +select_book))
	(config-back)
	(chairs-show)
	(men-go)
	(def *window* :tip_mbox (elem-get select +select_tip))
	(setq due (+ (pii-time) +app_timer_rate))
	(mail-timeout (elem-get select +select_timer) +app_timer_rate 0)
	(while id
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx) (if (app-frame-due? frame_took +pace) (next-frame)))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_book)
				(if (away-value msg) (setq book (book-load)))
				(setq book_due :nil))
			((= idx +select_games) (games-came msg))
			((= idx +select_picker) (if (defq file (. picker :took msg)) (games-open file (cat "games in " file))))
			((= idx +select_main)
				(cond
					((= (setq id (view-event msg +event_run)) +event_close) (setq id :nil))
					((= id +event_run) (run-flip))
					((app-common id +sizes) (stir))
					((= id +event_new) (match-new))
					((= id +event_undo) (match-undo))
					((= id +event_redo) (match-redo))
					((= id +event_agree) (match-say +ended_agreed))
					((= id +event_give_up) (match-say +ended_resigned))
					((= id +event_first) (match-show 0))
					((= id +event_auto)
						(cond
							((nor auto (empty? (get :moves match)))
								(if (. match :last?) (match-show 0))
								(auto-set :t))
							(:t (auto-set :nil))))
					((= id +event_library) (panel-show (not (panel-open?))))
					((= id +event_famous) (games-open +famous "famous games"))
					((within id +event_site) (games-ask (- id +event_lichess)))
					((= id +event_open) (. picker :ask :open "Open games..." :nil ".pgn" :nil "chess" :nil (list "downloads/chess")))
					((= id +event_item) (game-pick (get :entry_at (. *window* :find_id (getf msg +ev_msg_action_source_id)))))
					((= id +event_back) (match-show (dec (get :at match))))
					((= id +event_on) (match-show (inc (get :at match))))
					((= id +event_last) (match-show (length (get :moves match))))
					((or (= id +event_white) (= id +event_black))
						(think-stop)
						(setq sides (list (. *white* :get_selected) (. *black* :get_selected)) picked :nil made :nil)
						(and (<= from +seat_black) (/= (view-of-sides) from) (view-set (view-of-sides) :t))
						(men-put))
					((= id +event_level) (setq level (. *level* :get_selected)))
					((= id +event_view)
						;the chair that is sat in already is as it first was
						(and (= (defq to (. *view* :get_selected)) from) (/= to +seat_over) (setq sat_round +chair_round sat_up +chair_up))
						(view-set to :t))
					((= id +event_set) (set-pick (dec (get :value *set*))) (settle))
					((= id +event_day) (. day :drag) (stir))
					((. *window* :typing msg) (. *window* :event msg))
					((app-key? msg)
						(when (defq key (app-key-held msg))
							(cond
								((and made (defq at (find key *made_keys*))) (made-pick (elem-get (list +man_queen +man_rook +man_bishop +man_knight) at)))
								((= key +sc_left) (match-show (dec (get :at match))))
								((= key +sc_right) (match-show (inc (get :at match))))))
						(. *window* :event msg))
					((app-on-view? msg +ev_type_wheel)
						(when (/= (defq turns (getf msg +ev_msg_wheel_y)) 0)
							(setq near_by (max +eye_near (min +eye_far (* near_by (if (> turns 0) (const (n2d 0.94)) (const (n2d 1.06)))))))
							(stir)))
					((app-on-view? msg +ev_type_mouse)
						(defq buttons (getf msg +ev_msg_mouse_buttons) at (app-stick msg))
						(cond
							((and (/= buttons 0) (= pressed 0))
								;what is no square to press turns the board, and so does any other button. A square to
								;go to is only aimed at till the button is let go of
								(setq pressed_at at again :nil aimed :nil drag_by (drag-way msg)
									turning (or (not (bits? buttons +button_left)) (not (defq square (square-seen msg)))
										(nor (setq aimed (and picked (nempty? (. match :to picked square)))) (setq again (eql square picked)) (square-click square)))))
							;from straight over it takes a drag, and no press that shakes, and then it is seen as by an eye
							((and (/= buttons 0) turning (or (< flat_by +double_1) (dragged? at)))
								(setq swing :nil)
								(and (> flat_by +double_0) (not unflat) (setq unflat (list (pii-time) flat_by)))
								(setq round_by (+ round_by (* drag_by +drag_turn (- (first at) (first pointer))))
									up_by (max +eye_low (min (max +eye_high up_by) (- up_by (* +drag_turn +double_1/2 (- (second at) (second pointer)))))))
								(seat-keep)
								(stir))
							((and (= buttons 0) (/= pressed 0) picked (not turning))
								;he goes to the square the button is let go of on, if he may, whether he is taken there
								;or it was pressed. One that was picked already and is taken nowhere is put down
								(cond
									((or aimed (dragged? at))
										(defq square (square-seen msg :t))
										(and square (or aimed (not made)) (nempty? (. match :to picked square)) (square-click square)))
									(again (square-click picked)))))
						(setq pressed buttons pointer at)
						(. *window* :event msg))
					((. *window* :event msg))))
			((= idx +select_think_task) (. think :launched msg))
			((= idx +select_think_reply) (. think :heard msg))
			(:t (time-tick) (think-tick) (next-frame)
				(setq due (max (+ due +app_timer_rate) (pii-time)))
				(mail-timeout (elem-get select +select_timer) (max 1 (- due (pii-time))) 0)
				(. render :tick)
				(when (defq rate (app-frame-rate (hold-up?)))
					(chairs-show)
					(. *status* :set_text (match-status))))))
	(think-stop)
	(. picker :close)
	(config-save)
	(. render :close)
	(setq service :nil)
	(. *window* :close))

(defun main ()
	(if (> (gpu-format) +gpu_code_none) (play) (no-gpu)))
