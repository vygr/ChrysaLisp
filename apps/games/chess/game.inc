;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, a game as those who play it write it: how it has ended, its
; moves in the notation of books, Nf3, exd5, O-O, and a whole game in and
; out as PGN, that all that plays chess knows. The rules are ./mind.inc's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/match.inc")
(import "lib/table/games.inc")
(import "./mind.inc")
(import "lib/text/searching.inc")

;how a game ends on the board, after what is said, lib/table/match.inc: one is mated, or it is drawn
(enums +ended +ended_size
	(enum mate stalemate repeated fifty bare))

(defq +ended_texts ''("" "Given up" "Drawn, by agreement" "Checkmate" "Stalemate" "Drawn, the same position a third time"
		"Drawn, fifty moves with nothing taken" "Drawn, too few men to win"))

;module
(env-push)

(defq +san_men "  NBRQK")

(defun game-seen (mind)
	; (game-seen mind) -> num
	;how many times the position has been before
	(defq key (getf mind +mind_key) seen 0)
	(each! (lambda () (if (= (get-long mind (+ +mind_keys (* (!) +long_size))) key) (++ seen))) '() 0 (getf mind +mind_past))
	seen)

(defun game-ended (mind moves)
	; (game-ended mind moves) -> +ended
	;how it stands with the one to move, by the moves there are, (mind-moves), just asked
	(cond
		((empty? moves) (if (mind-checked? mind) +ended_mate +ended_stalemate))
		((>= (getf mind +mind_quiet) 100) +ended_fifty)
		;a knight or a bishop is 10, and a pawn far more
		((<= (getf mind +mind_men) 10) +ended_bare)
		((>= (game-seen mind) 2) +ended_repeated)
		(+ended_not)))

(defun move-made (move) (logand (>> move +step_made) +man_kind))
(defun move-man (mind move)
	;the kind of man that moves
	(logand (get-ubyte mind (+ +mind_board (table-move-from move))) +man_kind))

(defun move-plain (mind moves move)
	; (move-plain mind moves move) -> str
	;a move as it is written, but not if it is check: which of two men it is is said if both could, by
	;its file if that tells them apart, else its rank, else both
	(defq kind (move-man mind move) from (table-move-from move) to (table-move-to move) made (move-made move) goes (square-text to)
		takes (if (or (/= (get-ubyte mind (+ +mind_board to)) 0) (bits? move +step_passing)) "x" ""))
	(cond
		((bits? move +step_castled) (if (> to from) "O-O" "O-O-O"))
		((= kind +man_pawn)
			(cat (if (eql takes "") "" (cat (first (square-text from)) takes)) goes
				(if (= made 0) "" (cat "=" (elem-get +san_men made)))))
		(:t (defq others (filter (# (and (= (table-move-to %0) to) (/= (table-move-from %0) from) (= (move-man mind %0) kind))) moves)
				which (square-text from))
			(cat (elem-get +san_men kind)
				(cond
					((empty? others) "")
					((notany (# (= (logand (table-move-from %0) +square_file) (logand from +square_file))) others) (first which))
					((notany (# (= (logand (table-move-from %0) +square_rank) (logand from +square_rank))) others) (second which))
					(which))
				takes goes))))

(defun move-write (mind moves move)
	; (move-write mind moves move) -> str
	;a move as it is written, one of those there are, with + if it is check and # if it is mate
	(defq after (cat mind))
	(mind-play after move)
	(defq answers (mind-moves after))
	(cat (move-plain mind moves move)
		(cond ((not (mind-checked? after)) "") ((empty? answers) "#") ("+"))))

(defun move-read (mind moves text)
	; (move-read mind moves str) -> :nil | move
	;the move that is written so, of those there are: what is said of it after, + # ! ?, left out, a
	;castling by noughts as well, and one by its squares, e2e4
	(while (and (nempty? text) (find (last text) "+#!?")) (setq text (most text)))
	(if (eql (first text) "0") (setq text (join (split text "0") "O") text (if (> (length text) 3) "O-O-O" "O-O")))
	(some (# (if (or (eql text (move-plain mind moves %0)) (eql text (move-text %0))) %0)) moves))

(defun pgn-read (mind text)
	; (pgn-read mind str) -> (tags moves result wrong)
	;a game of a PGN played on a mind from its start: its tags, its moves, how it says it ended, and the
	;first word that is no move there, :nil if all are
	(bind '(tags words) (games-words text))
	(defq moves (list) result "*" wrong :nil)
	(mind-set mind (ifn (pfind tags "FEN") +fen_start))
	(some (lambda (word)
			;a number may stand against its move, 1.e4
			(defq dot (rfind "." word))
			(and dot (find (first word) "0123456789") (setq word (slice word dot -1)))
			(cond
				((or (empty? word) (eql (first word) "$")) :nil)
				((find word +games_results) (setq result word) :t)
				((every (# (find %0 "0123456789")) word) :nil)
				((defq move (move-read mind (mind-moves mind) word))
					(push moves move) (mind-play mind move) :nil)
				(:t (setq wrong word))))
		words)
	(list tags moves result wrong))

(defun pgn-us (text)
	; (pgn-us text) -> us
	;a time as a PGN has it, h:mm:ss, its seconds in tenths or not
	(reduce (# (+ (* %0 60) (n2i (* (n2q (str-to-num %1)) (const (n2q +second)))))) (split text ":") 0))

(defun pgn-used (tags text count)
	; (pgn-used tags str count) -> :nil | ((us us) ...)
	;what white and then black had used of their time at each place of a game of so many moves, its start the
	;first, :nil if that is not told of every move, or its time is not by the game. What is told is what each had
	;left, with what is added for a move: of Chess.com that is so from the first move on, and of the rest from the
	;second, as no time is taken for the first; and there one who began with less has nothing added
	(defq left (map (# (pgn-us (slice text (+ (first (first %0)) (const (length "%clk "))) (second (first %0)))))
			(matches text "%clk [0-9]+:[0-9]+:[0-9]+[0-9.]*"))
		rule (split (ifn (pfind tags "TimeControl") "") "+") black (if (found? (ifn (pfind tags "FEN") "") " b ") 1 0))
	(when (and (> count 1) (= (length left) count) (<= 1 (length rule) 2)
			(every (lambda (part) (every (# (find %0 "0123456789")) part)) rule))
		(defq whole (* (str-to-num (first rule)) +second) more (if (second rule) (* (str-to-num (second rule)) +second) 0)
			begins (if (eql (pfind tags "Site") "Chess.com") (list (list (+ whole more) more) (list (+ whole more) more))
				(map (# (defq from (elem-get left (logand (+ %0 black) 1))) (list from (if (< from whole) 0 more))) '(0 1)))
			used (list 0 0))
		(reduce (lambda (out has)
				(defq side (logand (+ (!) black) 1))
				(bind '(from more) (elem-get begins side))
				(setq used (cat used))
				(elem-set used side (max (elem-get used side) (- (+ from (* more (>> (!) 1))) has)))
				(push out used))
			left (list used))))

(defun pgn-write (tags fen moves result)
	; (pgn-write tags fen moves result) -> str
	;a game as a PGN, of lines no longer than 79
	(defq mind (mind-set (mind-new) fen) tags (cat tags) words (list) number 0)
	(unless (eql fen +fen_start) (pinsert tags "SetUp" "1") (pinsert tags "FEN" fen))
	(each (lambda (move)
			(defq white (= (getf mind +mind_turn) 0))
			(if (or white (= number 0)) (push words (cat (str (++ number)) (if white "." "..."))))
			(push words (move-write mind (mind-moves mind) move))
			(mind-play mind move))
		moves)
	(games-write tags (push words result)))

;module
(export-symbols '(game-seen game-ended move-made move-man move-plain move-write move-read pgn-read pgn-used pgn-write))
(env-pop)
