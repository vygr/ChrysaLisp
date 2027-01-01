(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/consts/scodes.inc")
(import "lib/task/away.inc")
(import "lib/table/play.inc")
(import "./pieces.inc")
(import "./match.inc")
(import "./think.inc")
(import "./book.inc")
(import "./games.inc")

(enums +event +event_size
	(group site (enum lichess chesscom)))

(enums +select +select_size
	(enum book))

(defq
	;how a pawn is said to be made another, by its key
	*made_keys* (list +sc_q +sc_r +sc_b +sc_n))

(defq
	;the book, :nil till it is there, is it still to come, what the game is called by it, and of how much of what moves that is
	book :nil book_due :t opening "" opening_of :nil)

(table-window "Chess"
	:sites ((ui-buttons ("Lichess" "Chess.com") +event_lichess)))

(defun made-move (kind)
	; (made-move kind) -> :nil | move
	;of the moves that wait, the one that makes the pawn that
	(some (# (if (= (move-made %0) kind) %0)) made))

(defun made-pick (kind)
	; (made-pick kind)
	;what the pawn that waits is to be
	(if (defq move (made-move kind)) (table-move move)))

(defun opening-name ()
	; (opening-name) -> str
	;what the game's opening is called, "" if it is not known, worked out again only as the moves are others
	(defq moves (get :moves match) at (get :at match))
	(and book (nand opening_of (= (first opening_of) at) (eql (second opening_of) moves))
		(setq opening_of (list at moves) opening (ifn (book-name book (get :from match) moves at) "")))
	opening)

(defclass Chess () (Table-game "Chess" 101)
	; (Chess) -> game
	;its version, 101: the 2D Chess before this had 100
	(def this :mboxes (- +select_size +select_book) :famous (cat *app_root* "data/famous.pgn") :folder "chess" :ending ".pgn"
		:man_highs '(32 44 52 40 60 68) :man_half 7d :ended_texts +ended_texts)

	(defmethod :men ()
		; (. game :men) -> (men men)
		(table-men-sides (staunton)))

	(defmethod :thinker (task_mbox reply_mbox)
		; (. game :thinker task_mbox reply_mbox) -> think
		(Think task_mbox reply_mbox))

	(defmethod :open ()
		; (. game :open)
		(setq match (Match))
		(task-away (cat *app_root* "book.inc") '(book-ready) (elem-get select +select_book)))

	(defmethod :making ()
		; (. game :making) -> (what left)
		;the book, the once it is not kept
		(list "the book of openings" (if book_due 1 0)))

	(defmethod :timed (text)
		; (. game :timed text) -> :nil | ((us us) ...)
		(pgn-used (get :tags match) text (length (get :moves match))))

	(defmethod :event (id msg)
		; (. game :event id msg) -> :t | :nil
		;the latest games of the player named, from a site
		(when (within id +event_site)
			(defq site (- id +event_lichess) player (trim (get :clear_text *player*)) name (elem-get +site_names site))
			(if (eql player "") (. *said* :set_text (cat "type a player's name at " name))
				(table-games-ask (cat "asking " name " for " player "...") (cat *app_root* "games.inc") `(games-fetch ,site ,player)))
			:t))

	(defmethod :mail (idx msg)
		; (. game :mail idx msg)
		(if (away-value msg) (setq book (book-load)))
		(setq book_due :nil))

	(defmethod :key (key)
		; (. game :key scode) -> :t | :nil
		(when (and made (defq at (find key *made_keys*)))
			(made-pick (elem-get (list +man_queen +man_rook +man_bishop +man_knight) at))
			:t))

	(defmethod :choose (moves)
		; (. game :choose (move ...)) -> :nil | move
		;what a pawn is to be is by its key, and a second press where it is to go is a queen. One where else it may go
		;asks of that
		(cond
			((= (length moves) 1) (first moves))
			((and made (= (table-move-to (first made)) (table-move-to (first moves)))) (made-move +man_queen))
			((setq made moves) :nil)))

	(defmethod :known ()
		; (. game :known) -> :nil | move
		(and book (book-pick book (get :mind match))))

	(defmethod :asks ()
		; (. game :asks) -> :nil | str
		(if made "Q, R, B or N, or press again for a queen"))

	(defmethod :warns ()
		; (. game :warns) -> str
		(if (mind-checked? (get :mind match)) ", check" ""))

	(defmethod :called ()
		; (. game :called) -> str
		(opening-name)))

(defun main ()
	(table-main (Chess)))
