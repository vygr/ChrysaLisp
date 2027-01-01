;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, games from elsewhere: a PGN of many games as a list of them, and
; a player's latest had from Lichess or Chess.com, each as anyone may ask,
; with no account. All of it is for a task of its own, (task-away), so the
; window goes on: what comes back is plain data.
;
; A game of a list is where it is in its file and who played it, when,
; for what and how it ended: its moves are read when it is shown.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/net/json_get.inc")
(import "lib/net/url.inc")

(enums +games 0
	(enum at extent white black result date event))

;who is asked
(enums +site 0
	(enum lichess chesscom))
(defq +site_names ''("Lichess" "Chess.com"))

;module
(env-push)

(defq +games_folder "downloads/chess/" +games_tags ''("White" "Black" "Result" "Date" "Event")
	;no more of a file than this are listed, and no more asked for, and of Chess.com, that gives a
	;month at a time, how many back are looked in for as many as are wanted
	+games_most 500 +games_wanted 100 +games_months 6
	+lichess "https://lichess.org/api/games/user/" +chesscom "https://api.chess.com/pub/player/")

(defun games-split (text)
	; (games-split text) -> ((at extent white black result date event) ...)
	;the games of a PGN, but those that are not by the rules of chess: another game with its men, or a
	;start that is not the usual one of it. A game begins at the first tag after what is not one
	(defq out (list) from 0 begun 0 tags (pmap) told :nil count 0
		done (lambda ()
			(and told (find (ifn (pfind tags "Variant") "Standard") '("Standard" "From Position" "Chess"))
				(push out (cat (list begun (- from begun)) (map (# (ifn (pfind tags %0) "?")) +games_tags))))
			(setq tags (pmap) told :nil begun from)))
	(while (and (< from (length text)) (< (length out) +games_most))
		(if (= (% (++ count) 256) 0) (task-slice))
		(defq end (ifn (find "\n" text from) (length text)) line (slice text from end))
		(cond
			((eql (first line) "[")
				(if told (done))
				(defq gap (find " " line) open (find "\q" line) shut (rfind "\q" line))
				(and gap open (<= open (- shut 2))
					(pinsert tags (slice line 1 gap) (slice line (inc open) (dec shut)))))
			((find (first line) '(:nil "\r")))
			(:t (setq told :t)))
		(setq from (min (length text) (inc end))))
	(if (< (length out) +games_most) (done))
	out)

(defun games-list (file)
	; (games-list file) -> :nil | games
	;of a file, :nil if it is not there
	(if (defq text (load file)) (games-split text)))

(defun games-file (site player)
	; (games-file +site player) -> path
	;where a player's games are kept
	(cat +games_folder (elem-get '("lichess_" "chesscom_") site) (url-encode (to-lower player)) ".pgn"))

(defun games-page (url)
	; (games-page url) -> (text why)
	;what an address gives, or why it is nothing
	(defq resp (http-get url))
	(if (defq why (http-why resp))
		(list :nil (if (starts-with "404" why) "no such player" why))
		(list (http-body-str resp) :nil)))

(defun games-chesscom (player)
	; (games-chesscom player) -> (text why)
	;the months of a player's, the last first, one asked for after another
	(bind '(text why) (games-page (cat +chesscom player "/games/archives")))
	(defq months (if why (list) (ifn (pfind (json-to-tre text) :archives) (list))) got (list))
	(some! (lambda (month)
			;only ever from where it was asked
			(when (starts-with +chesscom month)
				(bind '(text bad) (games-page (cat month "/pgn")))
				(if bad (setq why bad) (push got text "\n\n")))
			(>= (length (games-split (apply (const cat) (cat (list "") got)))) +games_wanted))
		(list months) :nil -1 (max 0 (- (length months) +games_months)))
	(if (empty? got) (list :nil why) (list (apply (const cat) got) :nil)))

(defun games-fetch (site player)
	; (games-fetch +site player) -> (file games why)
	;a player's latest games, kept, and the list of them; or why there are none, and then those that
	;were kept before, if there are
	(ensure-net-service)
	(defq file (games-file site player) name (url-encode (to-lower player)))
	(bind '(text why) (if (= site +site_lichess)
			(games-page (cat +lichess name "?clocks=true&max=" (str +games_wanted)))
			(games-chesscom name)))
	(defq games (if text (games-split text) (list)))
	(cond
		((nempty? games)
			;whole or not at all, as it may be read meanwhile
			(save text (defq part (cat file ".part")))
			(pii-rename part file)
			(list file games :nil))
		((list file (ifn (games-list file) (list)) (ifn why "no games")))))

(defun games-one (file game)
	; (games-one file game) -> :nil | str
	;the PGN of a game of a file's list, :nil if that is no more as it was
	(bind '(at extent &ignore) game)
	(and (defq text (load file)) (<= (+ at extent) (length text)) (slice text at (+ at extent))))

(defun games-name (player)
	; (games-name player) -> str
	;a player as said in a line, the last name alone of one written last name first
	(if (defq at (find "," player)) (slice player 0 at) player))

(defun games-year (date)
	; (games-year date) -> str
	;the year of a PGN's date, "" if it is not known
	(if (and (>= (length date) 4) (not (some! (# (not (find %0 "0123456789"))) (list date) :nil 0 4))) (slice date 0 4) ""))

(defun games-said (white black date event)
	; (games-said white black date event) -> str
	;a game in a line
	(cat (games-name white) " - " (games-name black)
		(if (eql (defq year (games-year date)) "") "" (cat ", " year))
		(if (find event '("?" "")) "" (cat ", " event))))

;module
(export-symbols '(games-split games-list games-file games-fetch games-one games-said))
(env-pop)
