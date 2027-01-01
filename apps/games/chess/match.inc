;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, a match: what of one is its own, lib/table/match.inc, its rules, how a
; move is written, and a game as a PGN.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/match.inc")
(import "./game.inc")

(defclass Match () (Table-match +fen_start)
	; (Match) -> match
	(def this :mind (mind-new))
	(. this :start +fen_start (list))

	(defmethod :set_up (fen)
		; (. match :set_up fen) -> match
		(mind-set (get :mind this) fen)
		this)

	(defmethod :make (move)
		; (. match :make move) -> match
		(mind-play (get :mind this) move)
		this)

	(defmethod :moves ()
		; (. match :moves) -> (move ...)
		(mind-moves (get :mind this)))

	(defmethod :text (move)
		; (. match :text move) -> str
		(move-write (get :mind this) (get :legal this) move))

	(defmethod :how ()
		; (. match :how) -> +ended
		(game-ended (get :mind this) (get :legal this)))

	(defmethod :lost? (ended)
		; (. match :lost? +ended) -> :t | :nil
		(or (= ended +ended_resigned) (= ended +ended_mate)))

	(defmethod :leaps (own man at)
		; (. match :leaps own man at) -> :nil | (square ...)
		(if (= (logand man +man_kind) +man_knight) '()))

	(defmethod :black? ()
		; (. match :black?) -> :t | :nil
		(/= (getf (get :mind this) +mind_turn) 0))

	(defmethod :man (at)
		; (. match :man at) -> man
		;the man on a square, 0 for none
		(get-ubyte (get :mind this) (+ +mind_board at)))

	(defmethod :men ()
		; (. match :men) -> ((own man at slot) ...)
		;every man the game began with, as it stands where it is looked at: own, the square he began on, that he is
		;known by wherever he goes; what he is, a pawn made another is that; the square he is on, :nil if he is
		;taken; and his number among his side's, its pieces from 0 and its pawns from 8, those of a game from
		;some other start that are more than 8 pieces from 15 down
		(defq men (slice (get :began this) 0 -1) on (map (# (if (= %0 0) :nil (!))) men) places (slice on 0 -1)
			go (lambda (from to)
				(defq own (elem-get on from))
				(elem-set on from :nil)
				(elem-set on to own)
				(elem-set places own to)))
		(each! (lambda (move)
				(defq from (table-move-from move) to (table-move-to move) made (move-made move)
					gone (if (bits? move +step_passing) (logior (logand from +square_rank) (logand to +square_file)) to))
				(when (defq own (elem-get on gone))
					(elem-set on gone :nil)
					(elem-set places own :nil))
				(go from to)
				(if (bits? move +step_castled) (if (> to from) (go (inc to) (dec to)) (go (- to 2) (inc to))))
				(if (/= made 0) (elem-set men (elem-get on to) (logior made (logand (elem-get men (elem-get on to)) +man_black)))))
			(list (get :moves this)) 0 (get :at this))
		(defq counts (list 0 0 0 0))
		(reduce! (lambda (out began man at)
				(cond
					((= began 0) out)
					(:t (defq pawn (= (logand began +man_kind) +man_pawn) which (+ (if pawn 1 0) (if (bits? began +man_black) 2 0)) num (elem-get counts which))
						(elem-set counts which (inc num))
						(push out (list (!) man at (cond (pawn (+ num 8)) ((< num 8) num) ((- 23 num))))))))
			(list (get :began this) men places) (list)))

	(defmethod :write ()
		; (. match :write) -> str
		(defq tags (cat (get :tags this)))
		(pinsert tags "Result" (. this :result))
		(pgn-write tags (get :from this) (get :moves this) (. this :result)))

	(defmethod :read (text)
		; (. match :read text) -> :nil | word
		;the first game of a PGN, as far as it can be read, and the word that is no move, if any
		(bind '(tags moves result wrong) (pgn-read (mind-new) text))
		(def this :tags tags)
		(. this :start (ifn (pfind tags "FEN") +fen_start) moves)
		;what ended by a word is known by its result alone
		(if (= (. this :ended) +ended_not)
			(case result
				("1/2-1/2" (. this :say +ended_agreed))
				(("1-0" "0-1") (. this :say +ended_resigned result))))
		wrong))
