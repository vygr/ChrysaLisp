;assures apps/games/chess/men apps/games/chess/mind apps/games/chess/lisp lib/table/match lib/table/games
;assures apps/games/chess/game apps/games/chess/match apps/games/chess/think apps/games/chess/thinker
;assures apps/games/chess/pieces apps/games/chess/book apps/games/chess/games
;stands on the files of apps/games/chess/data/ .tsv .pgn
(import "apps/games/chess/think.inc")
(import "apps/games/chess/pieces.inc")
(import "lib/table/men.inc")
(import "apps/games/chess/match.inc")
(import "apps/games/chess/book.inc")
(import "apps/games/chess/games.inc")

(report-header "Chess: its rules, its notation, and that it plays")

(defq cg_mind (mind-new))

;how many positions there are so many moves on is known: one rule wrong and none of these is right
(assert-list-eq "starts with another many positions so many moves on" '()
	(filter (lambda ((what fen deep want)) (/= want (mind-count (mind-set cg_mind fen) deep))) '(("the start" "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1" 4 197281)
		("castling and pins" "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1" 3 97862)
		("in passing, along a rank" "8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1" 4 43238)
		("a pawn made another man" "r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1" 3 9467)
		("a rook taken where it stood" "rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8" 3 62379))))

(defun cg-kept (mind)
	(getf-> mind +mind_key +mind_worth +mind_men +mind_king +mind_king_black))

(defun cg-steady (games)
	; (cg-steady games) -> :nil | fen
	;games of moves at random: the key and the worth kept as each is made are those of the position set
	;afresh, the first where they are not
	(defq fresh (mind-new) wrong :nil)
	(times games
		(mind-set cg_mind +fen_start)
		(defq left 150)
		(while (and (not wrong) (>= (-- left) 0) (nempty? (defq moves (mind-moves cg_mind))))
			(mind-play cg_mind (elem-get moves (random (length moves))))
			(unless (every (const =) (cg-kept cg_mind) (cg-kept (mind-set fresh (mind-fen cg_mind))))
				(setq wrong (mind-fen cg_mind)))))
	wrong)
(assert-eq "what is kept as moves are made is what is there" :nil (cg-steady 6))

(defun cg-ended (fen &rest texts)
	; (cg-ended fen text ...) -> +ended
	(mind-set cg_mind fen)
	(each (# (mind-play cg_mind (move-read cg_mind (mind-moves cg_mind) %0))) texts)
	(game-ended cg_mind (mind-moves cg_mind)))
(assert-list-eq "mate, stalemate, a third time but not a second, nor if it may not castle now, fifty moves, and too few men, where a pawn is enough"
	(list +ended_mate +ended_stalemate +ended_not +ended_repeated +ended_not +ended_fifty +ended_bare +ended_not)
	(list (cg-ended +fen_start "f3" "e5" "g4" "Qh4#") (cg-ended "7k/8/6K1/8/8/8/8/5Q2 w - - 0 1" "Qf7")
		(cg-ended +fen_start "Nf3" "Nf6" "Ng1" "Ng8") (cg-ended +fen_start "Nf3" "Nf6" "Ng1" "Ng8" "Nf3" "Nf6" "Ng1" "Ng8")
		(cg-ended "r3k3/8/8/8/8/8/8/4K2R w K - 0 1" "Ke2" "Kd7" "Ke1" "Ke8" "Ke2" "Kd7" "Ke1" "Ke8")
		(cg-ended "4k3/8/8/8/8/8/8/4K2R w - - 99 80" "Rh2") (cg-ended "4k3/8/8/8/8/8/4p3/4KB2 w - - 0 1" "Bxe2")
		(cg-ended "4k3/8/8/8/8/4p3/8/4K3 w - - 0 1")))

;Morphy, Paris, 1858, with all a file may have between its moves
(defq cg_pgn "[Event \qThe Opera\q]\n[White \qMorphy\q]\n[Black \qDuke and Count\q]\n[Result \q1-0\q]\n\n1.e4 e5 2. Nf3 d6 {Philidor's (his own)} 3. d4 Bg4 $6 (3... exd4 4. Nxd4 (4. Qxd4 a6) Nf6) 4. dxe5 Bxf3 ; the bishop\n5. Qxf3 dxe5 6. Bc4 Nf6 7. Qb3 Qe7 8. Nc3 c6 9. Bg5 b5? 10. Nxb5 cxb5 11. Bxb5+ Nbd7 12. O-O-O Rd8 13. Rxd7 Rxd7 14. Rd1 Qe6 15. Bxd7+ Nxd7 16. Qb8+! Nxb8 17. Rd8# 1-0\n\n[Event \qAnother\q]\n\n1. d4 *\n"
	cg_out "")
(bind '(tags moves result wrong) (pgn-read cg_mind cg_pgn))
(assert-list-eq "by whom it is, how it ended and where it came to" '(:nil "Morphy" "1-0" "1n1Rkb1r/p4ppp/4q3/4p1B1/4P3/8/PPP2PPP/2K5 b k - 1")
	(list wrong (pfind tags "White") result (mind-fen cg_mind)))
(setq cg_out (pgn-write tags +fen_start moves result))
(assert-list-eq "it is written as books have it, and what is written is read the same" '(:t :t :t)
	(list (if (found? cg_out "11. Bxb5+ Nbd7 12. O-O-O Rd8 13. Rxd7") :t) (if (found? cg_out "17. Rd8# 1-0") :t)
		(eql (str moves) (str (second (pgn-read cg_mind cg_out))))))
(assert-eq "a move that is not one is said" "Ke3" (last (pgn-read cg_mind "1. e4 e5 2. Ke3 *")))

(defun cg-plain (fen from to)
	(mind-set cg_mind fen)
	(defq moves (mind-moves cg_mind))
	(move-plain cg_mind moves (move-read cg_mind moves (cat from to))))
(assert-list-eq "two rooks told by their files, by their ranks, and three queens by both" '("Rad1" "R1a3" "Qh4e1")
	(list (cg-plain "4k3/8/8/8/8/8/4K3/R6R w - - 0 1" "a1" "d1") (cg-plain "4k3/8/8/R7/8/8/4K3/R7 w - - 0 1" "a1" "a3")
		(cg-plain "k7/8/8/8/4Q2Q/8/8/K6Q w - - 0 1" "h4" "e1")))

(defq cg_match (Match))
(defun cg-go (&rest texts)
	(each (# (. cg_match :play (move-read (get :mind cg_match) (get :legal cg_match) %0))) texts))
(cg-go "e4" "e5" "Nf3" "Nc6")
(. cg_match :show 2)
(cg-go "f4")
(assert-list-eq "a move made there is another way on" '("e4" "e5" "f4") (get :texts cg_match))
(. cg_match :undo 2)
;made again in the order they were, those of two goes at taking back as well, and not once another is made
(. cg_match :undo 1)
(. (. cg_match :redo) :redo)
(assert-list-eq "taken back in two goes, and two made again" '(("e4" "e5") 2 1) (list (get :texts cg_match) (get :at cg_match) (length (get :undone cg_match))))
(. cg_match :undo 1)
(cg-go "c5")
(assert-list-eq "another made, and nothing is left to make again" '("e4" "c5") (get :texts (. cg_match :redo)))
(. cg_match :undo 1)
(. cg_match :say +ended_resigned)
(defq cg_again (Match))
(. cg_again :read (. cg_match :write))
(assert-list-eq "black, to move, gives it up, and has when it is read again" (list "1-0" +ended_resigned) (list (. cg_match :result) (. cg_again :ended)))
(. cg_match :start "8/P6k/8/8/8/8/8/K7 w - - 0 1" (list))
(assert-eq "a pawn may be made four men" 4 (length (. cg_match :to (square-of "a7") (square-of "a8"))))

;who is where: one taken is off the board, one taken in passing too, a rook goes as he castles, a pawn is what
;he is made, and each is still the man he began as
(defun cg-men (fen at &rest texts)
	; (cg-men fen at text ...) -> ((began man now) ...)
	;of the men there are after so many of the moves, those who are not as they began
	(. cg_match :start fen (list))
	(apply (const cg-go) texts)
	(. cg_match :show at)
	(defq began (mind-set (mind-new) fen))
	(map (lambda ((own man at &ignore)) (list (square-text own) man (if at (square-text at))))
		(filter (lambda ((own man at &ignore)) (nand (eql own at) (= man (get-ubyte began (+ +mind_board own))))) (. cg_match :men))))
(defq cg_passing '("e4" "a6" "e5" "d5" "exd6" "h6" "Nf3" "h5" "Be2" "h4" "O-O"))
(assert-list-eq "taken in passing, and castled" '(("e1" 6 "g1") ("f1" 3 "e2") ("g1" 2 "f3") ("h1" 4 "f1") ("e2" 1 "d6") ("a7" 9 "a6") ("d7" 9 :nil) ("h7" 9 "h4"))
	(apply (const cg-men) (cat (list +fen_start 11) cg_passing)))
(assert-list-eq "and back on the board as it is looked at before that" '(("e2" 1 "e5") ("a7" 9 "a6") ("d7" 9 "d5"))
	(apply (const cg-men) (cat (list +fen_start 4) cg_passing)))
(assert-list-eq "a pawn that is a queen, and is taken" '(("g7" 5 :nil) ("h8" 12 "g8"))
	(cg-men "4k2r/6P1/8/8/8/8/8/K7 w - - 0 1" 2 "g8=Q+" "Rxg8"))
;each has a place of his own behind the board, whatever a game starts from
(defun cg-slots (fen)
	(. cg_match :start fen (list))
	(sort (map (lambda ((own man & slot)) (+ (* (logand man +man_black) 2) slot)) (. cg_match :men)) (const -)))
(assert-list-eq "no two men have the one place behind the board" '(32 32 17)
	(map (# (length (reduce (lambda (out slot) (if (find slot out) out (push out slot))) (cg-slots %0) (list))))
		(list +fen_start "qqqqkqqq/qqqqqqqq/8/8/8/8/PPPPPPPP/RNBQKBNR w KQ - 0 1" "4k3/8/8/8/8/8/PPPPPPQQ/QQQQKQQQ w - - 0 1")))

;it is thought of by a farm, as the app has it
(defq cg_select (list (mail-mbox) (mail-mbox) (mail-mbox)) cg_think (Think (first cg_select) (second cg_select) 3))
(defun cg-thought (fen)
	; (cg-thought fen) -> str
	;the best move, once there is no more to be known
	(. cg_think :begin (mind-set cg_mind fen))
	(until (. cg_think :known?)
		(mail-timeout (third cg_select) +second 0)
		(defq msg (mail-read (elem-get cg_select (defq idx (mail-select cg_select)))))
		(case idx
			(0 (. cg_think :launched msg))
			(1 (. cg_think :heard msg))
			(:t (. cg_think :refresh))))
	(. cg_think :stop)
	(move-text (get :best cg_think)))
(assert-list-eq "a mate in three, black's, and how far off it is" (list "d6d1" (- +worth_mate 5))
	(list (cg-thought "1k1r4/pp1b1R2/3q2pp/4p3/2B5/4Q3/PPP2B2/2K5 b - - 0 1") (get :worth cg_think)))

;black's pieces are white's of black's stuffs, and both stand on the board
(defq cg_sides (table-men-sides (staunton)) cg_stuff (lambda (shape) (n2i (elem-get shape (+ +nest_shape_size +nest_band_stuff)))))
(assert-list-eq "what each side's pawn is of" (list +part_white_body +part_black_body) (map (# (cg_stuff (first (first (first %0))))) cg_sides))
;the book, of three lines: a place is come to by another way than the line that names it
(defq cg_book (book-read '("eco\tname\tpgn\nA\tOne\t1. d4 Nf6 2. c4\nB\tTwo\t1. c4 Nf6\nC\tThree\t1. d4 d5\n"))
	cg_book (push (most cg_book) (split (last cg_book) "\n")) cg_match (Match))
(assert-list-eq "a move of the book is as heavy as the lines through it, the heaviest first" '(("d2d4" 2) ("c2c4" 1))
	(map (# (list (move-text (first %0)) (second %0))) (book-moves cg_book (get :mind cg_match))))
(. cg_match :read "1. c4 Nf6 2. d4 e6 *")
(assert-list-eq "an opening is called by the last place with a name, whichever way it was come to" '("One" "Two" :nil)
	(map (# (book-name cg_book +fen_start (get :moves cg_match) %0)) '(4 2 1)))
(defq cg_book (book-load) cg_picks (map (lambda (&ignore) (book-pick cg_book (mind-set cg_mind +fen_start))) '(0 1 2 3 4 5 6 7)))
(assert-list-eq "the whole book is read, a seldom line is not played, and out of it there is none" '(:t :t :nil "Indian Defense: Normal Variation")
	(list (every (# (if (find %0 (mind-moves (mind-set cg_mind +fen_start))) :t)) cg_picks)
		(not (some (# (eql (move-text %0) "g2g4")) cg_picks))
		(book-pick cg_book (mind-set cg_mind "8/8/4k3/8/8/4K3/4P3/8 w - - 0 1"))
		(book-name cg_book +fen_start (get :moves cg_match) 4)))

;the times of a game, as each site has them: what is added counts from the first move or from the second, one who
;began with half has none, and a day for a move is no clock's
(defq cg_timed (lambda (site rule a b c d)
	(defq text (cat "[Site \q" site "\q]\n[TimeControl \q" rule "\q]\n\n1. e4 {[%clk 0:0" a "]} 1... e5 {[%clk 0:0" b "]} 2. Nf3 {[%clk 0:0" c "]} 2... Nc6 {[%clk 0:0" d "]} *"))
	(. cg_match :read text)
	(pgn-used (get :tags cg_match) text (length (get :moves cg_match)))))
(assert-list-eq "what each side had used after each move, by the site's own way of telling it"
	'(((0 0) (500000 0) (500000 2000000) (3500000 2000000) (3500000 2000000)) ((0 0) (0 0) (0 0) (4000000 0) (4000000 5000000)) :nil)
	(list (cg_timed "Chess.com" "180+1" "3:00.5" "2:59" "2:58.5" "3:00")
		(cg_timed "https://lichess.org/x" "180+2" "3:00" "1:30" "2:58" "1:25")
		(cg_timed "Chess.com" "1/86400" "3:00" "3:00" "3:00" "3:00")))

;a file of many games, as the sites give them, what is told of a move over two lines
(defq cg_file "[Event \qX\q]\r\n[White \qA, b\q]\r\n[Black \qC\q]\r\n[Date \q1999.??.??\q]\r\n[Result \q0-1\q]\r\n\r\n1. e4 {so\r\n[%clk 0:03]} 0-1\r\n\r\n\r\n[White \qD\q]\n[Variant \qAtomic\q]\n\n1. e4 *\n\n[White \qE\q]\n[Variant \qStandard\q]\n\n1. d4 1/2-1/2"
	cg_games (games-split cg_file))
(assert-list-eq "each game of a file is said and shown as its own, but those of another game than chess" '(("A, b" "C" "0-1" 1 "0-1") ("E" "?" "?" 1 "1/2-1/2"))
	(map (lambda (game)
		(. cg_match :read (slice cg_file (first game) (+ (first game) (second game))))
		(cat (slice game +games_white (inc +games_result)) (list (length (get :moves cg_match)) (. cg_match :result)))) cg_games))
(assert-list-eq "a game in a line, without what is not known of it" '("A - C, 1999, X" "D - E")
	(list (games-said "A, b" "C" "1999.??.??" "X") (games-said "D" "E" "????.??.??" "?")))
(assert-list-eq "a game won in the other's turn is that one's, and kept as that" '("0-1" "0-1")
	(list (progn (. cg_match :read "1. e4 0-1") (. cg_match :result)) (progn (. cg_match :read (. cg_match :write)) (. cg_match :result))))
(defq cg_famous "apps/games/chess/data/famous.pgn")
(assert-list-eq "every famous game is by the rules to its end, and ends as it is said to" '()
	(filter (lambda (game)
		(defq wrong (. cg_match :read (games-one cg_famous game)))
		(or wrong (nql (. cg_match :result) (elem-get game +games_result)))) (games-list cg_famous)))
