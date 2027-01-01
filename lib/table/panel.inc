;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The games there are to look at at a table, in a panel over its picture: the
; famous ones of a game, those of a file, and those a game has from elsewhere,
; (table-games-ask). One that is picked plays itself. All of it is of the app's
; vars, ./vars.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././task/away.inc")
(import "apps/system/files/picker.inc")
(import "./games.inc")
(import "./play_match.inc")

(defq
	;how long those who are asked for games are waited on, and the panel's width and how far in it is
	+fetch_patience (* 60 +second) +panel_w 400 +panel_in 8)

(defun table-panel-place ()
	; (table-panel-place)
	;the panel where it goes over the picture, down its right side
	(bind '(w h) (. *backdrop* :get_size))
	(. *backdrop* :add_front *panel*)
	(.-> *panel* (:change (- w +panel_w +panel_in) +panel_in +panel_w (- h (* 2 +panel_in))) :dirty_all))

(defun table-panel-open? ()
	; (table-panel-open?) -> :t | :nil
	;a view that is hidden is in nothing
	(if (penv *panel*) :t))

(defun table-game-row (at)
	; (table-game-row at) -> button
	;a game of the list, how it ended, a draw as a half, and by who, when and what
	(enum-bind +games (elem-get games at) white black result date event)
	(setq result (. game :result_as result))
	(def (defq button (Button)) :text (cat (if (eql result "1/2-1/2") "1/2" result) "  " (games-said white black date event)) :entry_at at :border 0
		:highlighted (eql at game_at) :flow_flags (bit-mask +flow_flag_right +flow_flag_align_vcenter))
	(view-variant button :font :font_body)
	(. button :connect +event_item))

(defun table-games-show (file what said)
	; (table-games-show file games said)
	;the list of a file's games in the panel, and what is said of them
	(setq games_file file games (ifn what (list)) game_at :nil)
	(. *said* :set_text said)
	(. *list* :set_count (length games))
	(.-> *list_scroll* :layout :dirty_all))

(defun table-games-open (file what)
	; (table-games-open file what)
	;a file on the disc, its games, and what they are
	(defq has (ifn (games-list file) (list)))
	(table-games-show file has (if (empty? has) (cat "no games in " file) (cat (str (length has)) " " what))))

(defun table-panel-show (on)
	; (table-panel-show :t | :nil)
	;the panel of games put up, the famous ones in it at first, or taken away
	(cond
		;in its place first, as what is in it is measured there
		(on (table-panel-place)
			(unless games_file (table-games-open (get :famous game) "famous games")))
		(:t (. *panel* :hide)))
	(def (. (elem-get (. *through* :children) (const (+ (- +event_last +event_first) 1))) :dirty) :highlighted on))

(defun table-game-pick (at)
	; (table-game-pick at)
	;a game of the list, from its start, playing itself, all of the board in sight
	(when (defq text (games-one games_file (elem-get games at)))
		(table-think-stop)
		(setq picked :nil made :nil after (list) used (list 0 0) game_at at running :t)
		(app-run-show *run* running)
		(. match :read text)
		(setq timed_at (. game :timed text))
		(. match :show 0)
		(table-auto :t)
		(. *list* :refresh)
		(table-panel-show :nil)
		(table-go)))

(defun table-games-ask (said file form)
	; (table-games-ask str file form)
	;games from elsewhere asked for, by a task of its own, (task-away), that gives (file games why); said while it
	;is at it. One at a time, as those who are asked would have it
	(cond
		((> fetch_till (pii-time)) (. *said* :set_text "still asking..."))
		(:t ;what may come yet of one that was given up on is not waited for
			(elem-set select +select_games (mail-mbox))
			(setq fetch_till (+ (pii-time) +fetch_patience))
			(. *said* :set_text said)
			(task-away file form (elem-get select +select_games)))))

(defun table-games-came (msg)
	; (table-games-came msg)
	;what was had, or what there was already, and why there is no more
	(setq fetch_till 0)
	(if (defq came (away-value msg))
		(progn
			(bind '(file has why) came)
			(defq many (length has) said (cat (str many) " games"))
			(cond
				((not why) (table-games-show file has said))
				((> many 0) (table-games-show file has (cat said " from before: " why)))
				((. *said* :set_text why))))
		(. *said* :set_text "that did not work")))
