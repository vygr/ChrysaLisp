;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A match of a game of two sides: a game from where it starts, move by move,
; which place in it is looked at, and how it has ended, on the board or by a
; word. It is gone through either way, and a move made at a place that is not
; its end is the start of another way on from there.
;
; A move is a number, the square from in its low byte and the square to in the
; byte over it, ./squares.inc, and what more a game says of it over those.
;
; What a game is of is its own: a class of this one, that puts its board in
; :opens, what a new game starts from, has each of
; 	(:set_up from)	the board as a game that starts so begins
; 	(:make move)	a move made on it, one of (:moves)
; 	(:moves)	(move ...), what the one to move may do
; 	(:text move)	a move as it is written, before it is made
; 	(:how)		+ended, how it stands by the board
; 	(:black?)	is black to move
; 	(:man at)	the man on a square, 0 for none
; 	(:men)		((own man at slot) ...), every man the game began with: own, the
; 			square he began on, that he is known by wherever he goes, what he is,
; 			the square he is on, :nil if he is taken, and his number among his
; 			side's, for where he then stands
; 	(:write) (:read text)	the match as text, and back from it
; and then begins by (:start).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./squares.inc")
(import "././collections/collections.inc")

;how a game stands: it goes on, or it was ended by a word. How a game can end on its board is its own, after
;these, (enums +ended +ended_size ...)
(enums +ended 0
	(enum not resigned agreed))

;what (:men) says of each man
(enums +placed 0
	(enum own man at slot))

(defun table-move-from (move) (logand move +move_square))
(defun table-move-to (move) (logand (>> move +move_to) +move_square))

(defclass Table-match (opens) :nil
	; (Table-match opens) -> match
	(def this :opens opens :tags (pmap))

	(defmethod :start (from moves)
		; (. match :start from moves) -> match
		;a game from there of those moves, looked at where it has got to
		(def this :from from :moves (list) :texts (list) :undone (list) :said :nil)
		(. this :show 0)
		(def this :began (map! (# (. this :man (!))) (list) 0 +squares))
		(each (# (. this :play %0)) moves)
		this)

	(defmethod :show (at)
		; (. match :show at) -> match
		;looked at after so many moves of it
		(defq moves (get :moves this) at (max 0 (min at (length moves))))
		(. this :set_up (get :from this))
		(each! (# (. this :make %0)) (list moves) 0 at)
		(def this :at at :legal (. this :moves))
		this)

	(defmethod :last? ()
		; (. match :last?) -> :t | :nil
		(= (get :at this) (length (get :moves this))))

	(defmethod :play (move)
		; (. match :play move) -> match
		;a move, one of (:legal), made where it is looked at, what was after that, and what was taken back, let go of
		(raise :at :moves :texts)
		(def this :moves (push (slice moves 0 at) move) :texts (push (slice texts 0 at) (. this :text move)) :undone (list) :said :nil)
		(. this :make move)
		(def this :at (inc at) :legal (. this :moves))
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
		(ifn (and (. this :last?) (get :said this)) (. this :how)))

	(defmethod :lost? (ended)
		; (. match :lost? +ended) -> :t | :nil
		;is it the one to move who has lost, when it ends so, and no draw
		(= ended +ended_resigned))

	(defmethod :leaps (own man at)
		; (. match :leaps own man at) -> :nil | (square ...)
		;does a man who goes to a square, as the match has just come to where it is, leap there over others, and
		;what squares he comes down on between, or does he slide
		:nil)

	(defmethod :result ()
		; (. match :result) -> str
		;of the end of it, "1-0", "0-1", "1/2-1/2", or "*" for one that goes on
		(defq at (get :at this) ended (. (. this :show (length (get :moves this))) :ended) black (. this :black?))
		(. this :show at)
		(cond
			((= ended +ended_not) "*")
			((not (. this :lost? ended)) "1/2-1/2")
			((and (= ended +ended_resigned) (get :won this)))
			(black "1-0")
			("0-1")))

	(defmethod :to (from to)
		; (. match :to from to) -> (move ...)
		;the moves there are from a square to another, more than one if a pawn is to be made another man
		(filter (# (and (= (table-move-from %0) from) (= (table-move-to %0) to))) (get :legal this))))
