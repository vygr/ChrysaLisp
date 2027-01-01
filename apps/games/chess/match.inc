;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, a match: a game from where it starts, move by move, which place
; in it is looked at, and how it has ended, on the board or by a word. It
; is gone through either way, and a move made at a place that is not its end
; is the start of another way on from there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./game.inc")

(defclass Match () :nil
	; (Match) -> match
	(def this :mind (mind-new) :tags (pmap))
	(. this :start +fen_start (list))

	(defmethod :start (fen moves)
		; (. match :start fen moves) -> match
		;a game from there of those moves, looked at where it has got to
		(def this :fen fen :moves (list) :texts (list) :undone (list) :said :nil)
		(. this :show 0)
		(def this :began (map! (# (. this :man (!))) (list) 0 +squares))
		(each (# (. this :play %0)) moves)
		this)

	(defmethod :show (at)
		; (. match :show at) -> match
		;looked at after so many moves of it
		(defq moves (get :moves this) at (max 0 (min at (length moves))) mind (mind-set (get :mind this) (get :fen this)))
		(each! (# (mind-play mind %0)) (list moves) 0 at)
		(def this :at at :legal (mind-moves mind))
		this)

	(defmethod :last? ()
		; (. match :last?) -> :t | :nil
		(= (get :at this) (length (get :moves this))))

	(defmethod :play (move)
		; (. match :play move) -> match
		;a move, one of (:legal), made where it is looked at, what was after that, and what was taken back, let go of
		(raise :mind :at :legal :moves :texts)
		(def this :moves (push (slice moves 0 at) move) :texts (push (slice texts 0 at) (move-write mind legal move)) :undone (list) :said :nil)
		(mind-play mind move)
		(def this :at (inc at) :legal (mind-moves mind))
		this)

	(defmethod :undo (many)
		; (. match :undo many) -> match
		;so many moves taken back, kept for (:redo)
		(defq to (max 0 (- (get :at this) many)))
		(def this :undone (cat (slice (get :moves this) to -1) (get :undone this)) :moves (slice (get :moves this) 0 to) :texts (slice (get :texts this) 0 to) :said :nil)
		(. this :show to))

	(defmethod :redo ()
		; (. match :redo) -> match
		;the first of the moves taken back made again, if there are any, at the end of the game
		(defq undone (get :undone this))
		(when (nempty? undone)
			(. (. this :show (length (get :moves this))) :play (first undone))
			(def this :undone (rest undone)))
		this)

	(defmethod :say (ended &optional won)
		; (. match :say +ended [won]) -> match
		;ended by a word: the one to move gives it up, or both say it is a draw. Or won, as a PGN has it,
		;for what it does not say: the loser may have given up, or run out of time, in the other's turn
		(def this :said ended :won won)
		this)

	(defmethod :ended ()
		; (. match :ended) -> +ended
		;how it stands where it is looked at
		(ifn (and (. this :last?) (get :said this)) (game-ended (get :mind this) (get :legal this))))

	(defmethod :black? ()
		; (. match :black?) -> :t | :nil
		(/= (getf (get :mind this) +mind_turn) 0))

	(defmethod :result ()
		; (. match :result) -> str
		;as a PGN has it, of the end of it
		(defq at (get :at this) ended (. (. this :show (length (get :moves this))) :ended) black (. this :black?))
		(. this :show at)
		(cond
			((= ended +ended_not) "*")
			((within ended +ended_drawn) "1/2-1/2")
			((and (= ended +ended_resigned) (get :won this)))
			(black "1-0")
			("0-1")))

	(defmethod :to (from to)
		; (. match :to from to) -> (move ...)
		;the moves there are from a square to another, more than one if a pawn is to be made another man
		(filter (# (and (= (move-from %0) from) (= (move-to %0) to))) (get :legal this)))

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
				(defq from (move-from move) to (move-to move) made (move-made move)
					gone (if (bits? move +step_passing) (logior (logand from 0x70) (logand to 7)) to))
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
					(:t (defq pawn (= (logand began 7) +man_pawn) which (+ (if pawn 1 0) (if (bits? began +man_black) 2 0)) num (elem-get counts which))
						(elem-set counts which (inc num))
						(push out (list (!) man at (cond (pawn (+ num 8)) ((< num 8) num) ((- 23 num))))))))
			(list (get :began this) men places) (list)))

	(defmethod :write ()
		; (. match :write) -> str
		(defq tags (cat (get :tags this)))
		(pinsert tags "Result" (. this :result))
		(pgn-write tags (get :fen this) (get :moves this) (. this :result)))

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
