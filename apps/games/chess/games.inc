;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, games from elsewhere: a player's latest had from Lichess or
; Chess.com, each as anyone may ask, with no account. All of it is for a task
; of its own, (task-away), so the window goes on: what comes back is plain
; data, as lib/table/games.inc has a list of games.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/games.inc")
(import "lib/net/json_get.inc")
(import "lib/net/url.inc")

;who is asked
(enums +site 0
	(enum lichess chesscom))
(defq +site_names ''("Lichess" "Chess.com"))

;module
(env-push)

(defq +games_folder "downloads/chess/"
	;no more are asked for than this, and of Chess.com, that gives a month at a time, how many back are looked in
	;for as many as are wanted
	+games_wanted 100 +games_months 6
	+lichess "https://lichess.org/api/games/user/" +chesscom "https://api.chess.com/pub/player/")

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

;module
(export-symbols '(games-file games-fetch))
(env-pop)
