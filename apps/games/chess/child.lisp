(defq *app_root* (path-to-file))

(import "lib/task/child.inc")
(import "./app.inc")

;piece map accses
(defmacro piece-map (%0 i)
	`(elem-get (second ,%0) (find ,i ,(first (eval %0)))))

;description of a pieces check influence
(enums +vector 0
	(enum dx dy len))

;description of a pieces movement and capture action
(enums +move +vector_size
	(enum flag))

;check test, array of pieces that must not be on this vectors from the king
(enums +test 0
	(enum pieces vectors))

;control parameters
(defq max_ply 10 max_chess_moves (/ 218 2) max_search_entries 10000)

;piece values, in centipawns
(defq +king_value 100000 +queen_value 900 +rook_value 500
	+bishop_value 330 +knight_value 320 +pawn_value 100
	+mate_value (* +king_value 10) +timeout_value (* +mate_value 2))

;piece capture actions, per vector
(defq +no_capture 0 +may_capture 1 +must_capture 2)

;map board square contents to piece type/color
(defq piece_type_map (list "PRNBKQprnbkq "
		(list +black +black +black +black +black +black
			+white +white +white +white +white +white +empty)))

;piece move vectors and capture actions
(defq black_pawn_moves (list
		(nums 0 1 0 +no_capture) (nums -1 1 1 +must_capture) (nums 1 1 1 +must_capture))
	white_pawn_moves (list
		(nums 0 -1 0 +no_capture) (nums -1 -1 1 +must_capture) (nums 1 -1 1 +must_capture))
	rook_moves (list
		(nums 0 -1 7 +may_capture) (nums -1 0 7 +may_capture) (nums 0 1 7 +may_capture) (nums 1 0 7 +may_capture))
	bishop_moves (list
		(nums -1 -1 7 +may_capture) (nums 1 1 7 +may_capture) (nums -1 1 7 +may_capture) (nums 1 -1 7 +may_capture))
	knight_moves (list
		(nums -2 1 1 +may_capture) (nums 2 -1 1 +may_capture) (nums 2 1 1 +may_capture) (nums -2 -1 1 +may_capture)
		(nums -1 -2 1 +may_capture) (nums -1 2 1 +may_capture) (nums 1 -2 1 +may_capture) (nums 1 2 1 +may_capture))
	queen_moves (list
		(nums 0 -1 7 +may_capture) (nums -1 0 7 +may_capture) (nums 0 1 7 +may_capture) (nums 1 0 7 +may_capture)
		(nums -1 -1 7 +may_capture) (nums 1 1 7 +may_capture) (nums -1 1 7 +may_capture) (nums 1 -1 7 +may_capture))
	king_moves (list
		(nums 0 -1 1 +may_capture) (nums -1 0 1 +may_capture) (nums 0 1 1 +may_capture) (nums 1 0 1 +may_capture)
		(nums -1 -1 1 +may_capture) (nums 1 1 1 +may_capture) (nums -1 1 1 +may_capture) (nums 1 -1 1 +may_capture)))

;map piece to its movement possibilities
(defq moves_map (list "PpRrBbNnQqKk"
		(list black_pawn_moves white_pawn_moves rook_moves rook_moves bishop_moves bishop_moves
			knight_moves knight_moves queen_moves queen_moves king_moves king_moves)))

;piece check vectors, king is tested for being on these vectors for check tests
(defq black_pawn_vectors (list (nums -1 1 1) (nums 1 1 1))
	white_pawn_vectors (list (nums -1 -1 1) (nums 1 -1 1))
	bishop_vectors (list (nums -1 -1 7) (nums 1 1 7) (nums -1 1 7) (nums 1 -1 7))
	rook_vectors (list (nums 0 -1 7) (nums -1 0 7) (nums 0 1 7) (nums 1 0 7))
	knight_vectors (list (nums -1 -2 1) (nums -1 2 1) (nums -2 -1 1) (nums -2 1 1)
		(nums 1 -2 1) (nums 1 2 1) (nums 2 -1 1) (nums 2 1 1))
	queen_vectors (list (nums -1 -1 7) (nums 1 1 7) (nums -1 1 7) (nums 1 -1 7)
		(nums 0 -1 7) (nums -1 0 7) (nums 0 1 7) (nums 1 0 7))
	king_vectors (list (nums -1 -1 1) (nums 1 1 1) (nums -1 1 1) (nums 1 -1 1)
		(nums 0 -1 1) (nums -1 0 1) (nums 0 1 1) (nums 1 0 1)))

;check tests, piece types given can not be on the vectors given
(defq black_tests (list
		(list "qb" bishop_vectors) (list "qr" rook_vectors) (list "n" knight_vectors)
		(list "k" king_vectors) (list "p" black_pawn_vectors))
	white_tests (list
		(list "QB" bishop_vectors) (list "QR" rook_vectors) (list "N" knight_vectors)
		(list "K" king_vectors) (list "P" white_pawn_vectors)))

;the values of a piece for board evaluation: one of each square it may be
;on, and what it is worth wherever it is
(enums +eval 0
	(erange square +chess_squares)
	(enum worth))

;pawn values for board evaluation
(defq white_pawn_eval_values (nums
		0 0 0 0 0 0 0 0
		50 50 50 50 50 50 50 50
		10 10 20 30 30 20 10 10
		5 5 10 25 25 10 5 5
		0 0 0 20 20 0 0 0
		5 -5 -10 0 0 -10 -5 5
		5 10 10 -20 -20 10 10 5
		0 0 0 0 0 0 0 0 +pawn_value)
	black_pawn_eval_values (nums
		0 0 0 0 0 0 0 0
		5 10 10 -20 -20 10 10 5
		5 -5 -10 0 0 -10 -5 5
		0 0 0 20 20 0 0 0
		5 5 10 25 25 10 5 5
		10 10 20 30 30 20 10 10
		50 50 50 50 50 50 50 50
		0 0 0 0 0 0 0 0 +pawn_value))

;knight values for board evaluation
(defq white_knight_eval_values (nums
		-50 -40 -30 -30 -30 -30 -40 -50
		-40 -20 0 0 0 0 -20 -40
		-30 0 10 15 15 10 0 -30
		-30 5 15 20 20 15 5 -30
		-30 0 15 20 20 15 0 -30
		-30 5 10 15 15 10 5 -30
		-40 -20 0 5 5 0 -20 -40
		-50 -40 -30 -30 -30 -30 -40 -50 +knight_value)
	black_knight_eval_values (nums
		-50 -40 -30 -30 -30 -30 -40 -50
		-40 -20 0 5 5 0 -20 -40
		-30 5 10 15 15 10 5 -30
		-30 0 15 20 20 15 0 -30
		-30 5 15 20 20 15 5 -30
		-30 0 10 15 15 10 0 -30
		-40 -20 0 0 0 0 -20 -40
		-50 -40 -30 -30 -30 -30 -40 -50 +knight_value))

;bishop values for board evaluation
(defq white_bishop_eval_values (nums
		-20 -10 -10 -10 -10 -10 -10 -20
		-10 0 0 0 0 0 0 -10
		-10 0 5 10 10 5 0 -10
		-10 5 5 10 10 5 5 -10
		-10 0 10 10 10 10 0 -10
		-10 10 10 10 10 10 10 -10
		-10 5 0 0 0 0 5 -10
		-20 -10 -10 -10 -10 -10 -10 -20 +bishop_value)
	black_bishop_eval_values (nums
		-20 -10 -10 -10 -10 -10 -10 -20
		-10 5 0 0 0 0 5 -10
		-10 10 10 10 10 10 10 -10
		-10 0 10 10 10 10 0 -10
		-10 5 5 10 10 5 5 -10
		-10 0 5 10 10 5 0 -10
		-10 0 0 0 0 0 0 -10
		-20 -10 -10 -10 -10 -10 -10 -20 +bishop_value))

;rook values for board evaluation
(defq white_rook_eval_values (nums
		0 0 0 0 0 0 0 0
		5 10 10 10 10 10 10 5
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		0 0 0 5 5 0 0 0 +rook_value)
	black_rook_eval_values (nums
		0 0 0 5 5 0 0 0
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		5 10 10 10 10 10 10 5
		0 0 0 0 0 0 0 0 +rook_value))

;queen values for board evaluation
(defq white_queen_eval_values (nums
		-20 -10 -10 -5 -5 -10 -10 -20
		-10 0 0 0 0 0 0 -10
		-10 0 5 5 5 5 0 -10
		-5 0 5 5 5 5 0 -5
		0 0 5 5 5 5 0 -5
		-10 5 5 5 5 5 0 -10
		-10 0 5 0 0 0 0 -10
		-20 -10 -10 -5 -5 -10 -10 -20 +queen_value)
	black_queen_eval_values (nums
		-20 -10 -10 -5 -5 -10 -10 -20
		-10 0 5 0 0 0 0 -10
		-10 5 5 5 5 5 0 -10
		0 0 5 5 5 5 0 -5
		-5 0 5 5 5 5 0 -5
		-10 0 5 5 5 5 0 -10
		-10 0 0 0 0 0 0 -10
		-20 -10 -10 -5 -5 -10 -10 -20 +queen_value))

;king values for board evaluation
(defq white_king_eval_values (nums
		-30 -40 -40 -50 -50 -40 -40 -30
		-30 -40 -40 -50 -50 -40 -40 -30
		-30 -40 -40 -50 -50 -40 -40 -30
		-30 -40 -40 -50 -50 -40 -40 -30
		-20 -30 -30 -40 -40 -30 -30 -20
		-10 -20 -20 -20 -20 -20 -20 -10
		20 20 0 0 0 0 20 20
		20 30 10 0 0 10 30 20 +king_value)
	black_king_eval_values (nums
		20 30 10 0 0 10 30 20
		20 20 0 0 0 0 20 20
		-10 -20 -20 -20 -20 -20 -20 -10
		-20 -30 -30 -40 -40 -30 -30 -20
		-30 -40 -40 -50 -50 -40 -40 -30
		-30 -40 -40 -50 -50 -40 -40 -30
		-30 -40 -40 -50 -50 -40 -40 -30
		-30 -40 -40 -50 -50 -40 -40 -30 +king_value))

;map piece to evaluation value table
(defq piece_evaluation_map (list "KQRBNPkqrbnp"
		(list black_king_eval_values black_queen_eval_values black_rook_eval_values
			black_bishop_eval_values black_knight_eval_values black_pawn_eval_values
			white_king_eval_values white_queen_eval_values white_rook_eval_values
			white_bishop_eval_values white_knight_eval_values white_pawn_eval_values)))

;generate all first hit pieces from index position along given vectors
(defun piece-scans (brd index vectors)
	(defq yield "" cx (logand index 7) cy (>> index 3))
	(each! (lambda ((dx dy len))
			(defq x cx y cy)
			(while (>= (-- len) 0)
				(cond
					((and (<= 0 (++ x dx) 7) (<= 0 (++ y dy) 7))
						;still on the board
						(unless (eql (defq piece (elem-get brd (+ (* y 8) x))) " ")
							;not +empty square so yield piece
							(setq yield (cat yield piece) len 0)))
					(:t ;off the edge
						(setq len 0))))) (list vectors)) yield)

;native versions
(ffi (cat *app_root* "piece_scans") piece-scans)
; (piece-scans brd index vectors) -> pieces

;test if king of given color is in check
(defun in-check (brd color)
	;find king index on board
	(if (= color +black)
		(defq king_index (find "K" brd) tests black_tests)
		(defq king_index (find "k" brd) tests white_tests))
	;return in check or not
	(some! (lambda ((pieces vectors))
			(defq hit_pieces (piece-scans brd king_index vectors) pieces (list pieces))
			(some! (lambda (piece)
					(find piece hit_pieces)) pieces)) (list tests)))

;evaluate (score) a board for the color given
(defun evaluate (brd color)
	(defq black_score 0 white_score 0)
	(each! (lambda (piece)
			;add score for position on the board, piece type, near center, clear lines etc
			(unless (eql piece " ")
				(defq eval_values (piece-map piece_evaluation_map piece))
				(if (> (code piece) (ascii-code "Z"))
					(setq white_score (+ white_score (elem-get eval_values +eval_worth) (elem-get eval_values (!))))
					(setq black_score (+ black_score (elem-get eval_values +eval_worth) (elem-get eval_values (!))))))) (list brd) 0 +chess_squares)
	(* (- white_score black_score) color))

;generate all boards for a piece index and moves possibility, filtering out boards where king is in check
(defun piece-moves (yield brd index color moves)
	(defq piece (elem-get brd index) cx (logand index 7) cy (>> index 3)
		promote (if (= color +black) '("QRBN") '("qrbn")))

	;castling generation
	(when (eql piece "K")
		(when (and (eql (elem-get brd +chess_board_black_short) " ")
				(eql (elem-get brd 5) " ")
				(eql (elem-get brd 6) " ")
				(not (in-check brd color))
				(not (in-check (replace brd 4 6 " K") color))
				(not (in-check (replace brd 4 7 "  K") color)))
			(defq newbrd (cat (slice brd 0 4) " RK " (slice brd 8 +chess_squares) "xx" (slice brd +chess_board_white_short -1)))
			(push yield newbrd))
		(when (and (eql (elem-get brd +chess_board_black_long) " ")
				(eql (second brd) " ")
				(eql (third brd) " ")
				(eql (elem-get brd 3) " ")
				(not (in-check brd color))
				(not (in-check (replace brd 3 5 "K ") color))
				(not (in-check (replace brd 2 5 "K  ") color)))
			(defq newbrd (cat "  KR " (slice brd 5 +chess_squares) "xx" (slice brd +chess_board_white_short -1)))
			(push yield newbrd)))

	(when (eql piece "k")
		(when (and (eql (elem-get brd +chess_board_white_short) " ")
				(eql (elem-get brd 61) " ")
				(eql (elem-get brd 62) " ")
				(not (in-check brd color))
				(not (in-check (replace brd 60 62 " k") color))
				(not (in-check (replace brd 60 63 "  k") color)))
			(defq newbrd (cat (slice brd 0 60) " rk " (slice brd +chess_squares +chess_board_white_short) "xx"))
			(push yield newbrd))
		(when (and (eql (elem-get brd +chess_board_white_long) " ")
				(eql (elem-get brd 57) " ")
				(eql (elem-get brd 58) " ")
				(eql (elem-get brd 59) " ")
				(not (in-check brd color))
				(not (in-check (replace brd 59 61 "k ") color))
				(not (in-check (replace brd 58 61 "k  ") color)))
			(defq newbrd (cat (slice brd 0 56) "  kr " (slice brd 61 +chess_board_white_short) "xx"))
			(push yield newbrd)))

	(each! (lambda ((dx dy len flag))
			(defq x cx y cy)
			;special length for pawns so we can adjust for starting 2 hop
			(when (= len 0)
				(setq len 1)
				(if (eql piece "P")
					(if (= y 1) (setq len 2))
					(if (= y 6) (setq len 2))))
			(while (>= (-- len) 0)
				(cond
					((and (<= 0 (++ x dx) 7) (<= 0 (++ y dy) 7))
						(defq newindex (+ (* y 8) x) newpiece (elem-get brd newindex)
							newtype (piece-map piece_type_map newpiece))
						(cond
							((= newtype color)
								;hit one of our own piece type (+black hit +black etc)
								(setq len 0))
							((and (= flag +no_capture) (/= newtype +empty))
								;not supposed to capture and not +empty square
								(setq len 0))
							((and (= flag +must_capture) (= newtype +empty))
								;must capture and got +empty square
								(setq len 0))
							(:t ;try this move
								(defq newbrd (cat (slice brd 0 index) " " (slice brd (inc index) -1)))
								;update castling rights dynamically on string
								(enum-bind +chess_board newbrd black_short black_long white_short white_long)
								(if (eql piece "K") (setq black_short "x" black_long "x"))
								(if (eql piece "k") (setq white_short "x" white_long "x"))
								(and (eql piece "R") (= index 0) (setq black_long "x"))
								(and (eql piece "R") (= index 7) (setq black_short "x"))
								(and (eql piece "r") (= index 56) (setq white_long "x"))
								(and (eql piece "r") (= index 63) (setq white_short "x"))
								(if (= newindex 0) (setq black_long "x"))
								(if (= newindex 7) (setq black_short "x"))
								(if (= newindex 56) (setq white_long "x"))
								(if (= newindex 63) (setq white_short "x"))
								(if (or (nql black_short (elem-get newbrd +chess_board_black_short))
										(nql black_long (elem-get newbrd +chess_board_black_long))
										(nql white_short (elem-get newbrd +chess_board_white_short))
										(nql white_long (elem-get newbrd +chess_board_white_long)))
									(setq newbrd (cat (slice newbrd 0 +chess_squares)
										black_short black_long white_short white_long)))
								(cond
									((and (or (= y 0) (= y 7)) (or (eql piece "P") (eql piece "p")))
										;try all the pawn promotion possibilities
										(each! (lambda (promote_piece)
												(defq promo_brd (cat (slice newbrd 0 newindex) promote_piece (slice newbrd (inc newindex) -1)))
												(unless (in-check promo_brd color)
													(push yield promo_brd))) promote))
									(:t ;generate this as a possible move
										(setq newbrd (cat (slice newbrd 0 newindex) piece (slice newbrd (inc newindex) -1)))
										(unless (in-check newbrd color)
											(push yield newbrd))))
								(and (= flag +may_capture) (/= newtype +empty)
									;may capture and we did so !
									(setq len 0)))))
					(:t ;gone off the board
						(setq len 0))))) (list moves)))

;generate all moves (boards) for the given colours turn
(defun all-moves (brd color)
	;enumerate the board square by square
	(defq yield (list) is_black (= color +black))
	(each! (lambda (piece)
			(unless (eql piece " ")
				(when (eql (< (code piece) (ascii-code "Z")) is_black)
					;one of our pieces ! so gather all boards from possible moves of this piece
					(task-slice)
					(piece-moves yield brd (!) color (piece-map moves_map piece))))) (list brd) 0 +chess_squares) yield)

;generate next moves (boards) from the given colours square
(defun next-moves (yield brd color idx)
	(defq is_black (= color +black))
	(some! (lambda (piece)
			(cond
				((eql piece " ") :nil)
				((eql (< (code piece) (ascii-code "Z")) is_black)
					;one of our pieces ! so gather all boards from possible moves of this piece
					(task-slice)
					(piece-moves yield brd (!) color (piece-map moves_map piece))
					(if (nempty? yield) (inc (!)))))) (list brd) :nil idx +chess_squares))

;generate next move (board) for the given colours turn
(defun next-move (ctx brd color)
	(bind '(brds idx) (setd ctx (list (list) 0)))
	(cond
		((defq cbrd (pop brds))
			(list ctx cbrd))
		((setq idx (next-moves brds brd color idx))
			(list (list brds idx) (pop brds)))
		('(:nil :nil))))

;negamax iterative search
(defun negamax (brd color alpha beta ply)
	(defq stack (list (list brd color alpha beta ply :nil +min_int)) ret_value +max_int)
	(while (nempty? stack)
		(bind '(brd color alpha beta ply ctx value) (pop stack))
		(setq value (max value (neg ret_value)) alpha (max alpha value)
			ret_value (cond
				((mail-poll select) (clear stack) +timeout_value)
				((>= (- (pii-time) start_time) max_time_per_move) (clear stack) +timeout_value)
				((= ply 0) (evaluate brd color))
				((>= alpha beta) value)
				((not (bind '(ctx cbrd) (next-move ctx brd color))) value)
				((push stack (list brd color alpha beta ply ctx value)
						(list cbrd (neg color) (neg beta) (neg alpha) (dec ply) :nil +min_int))
					+max_int))))
	ret_value)

;send msg to parent, sequenced, kind a +chess_reply
(defun reply (kind data)
	(mail-send reply_mbox
		(setf-> (cat (str-alloc +reply_size) data)
			(+reply_seq next_seq)
			(+reply_type kind)))
	(++ next_seq))

;best move for given board position for given color
(defun best-move (brd color history)
	;start move time, scored and biased ply0 boards
	(defq start_time (pii-time) nbrd :nil pbrd :nil ply0_brds
			(map (lambda (brd)
					(list (evaluate brd color)
						(* +queen_value (reduce (lambda (cnt past_brd) (if (eql past_brd brd) (inc cnt) cnt)) history 0))
						brd)) (all-moves brd color)))
	;iterative deepening of ply so we always have a best move to go with if the time expires
	(some! (lambda ()
			(defq ply (!))
			(reply +chess_reply_said (str (LF) "Ply" ply " "))
			(defq value +min_int alpha +min_int beta +max_int timeout
					(some! (lambda (ply0_brd)
							(bind '(& bias brd) ply0_brd)
							(elem-set ply0_brd 0 (defq score
										(neg (negamax brd (neg color) (neg beta) (neg alpha) (dec ply)))))
							(cond
								((or (<= (- score bias) value) (= (abs score) +timeout_value))
									(reply +chess_reply_said "."))
								(:t (setq value score pbrd brd)
									(reply +chess_reply_said "*")))
							(setq alpha (max alpha value))
							(cond
								((= (abs score) +timeout_value)
									+timeout_value)
								((>= alpha beta))))
						(list (sort ply0_brds (lambda (a b) (- (first b) (first a)))))))
			(if (num? timeout) :t
				(setq nbrd (if pbrd pbrd nbrd) pbrd :nil))) '() :nil 1 max_ply)
	nbrd)

(defun work (msg mbox)
	; (work msg mbox)
	;a job, answered with a move or with all of them. The search looks at
	;select, to leave off when there is word to stop
	(defq select (list mbox))
	(defq reply_mbox (getf msg +chess_job_reply)
		max_time_per_move (getf msg +chess_job_move_time)
		job_type (getf msg +chess_job_type)
		color (getf msg +chess_job_color)
		brd (slice msg +chess_job_board (+ +chess_job_board +chess_board_size))
		history (list) history_offset (+ +chess_job_board +chess_board_size)
		next_seq 0)
	(while (< history_offset (length msg))
		(push history (slice msg history_offset (setq history_offset (+ history_offset +chess_board_size)))))
	(if (= job_type +chess_kind_move)
		(progn
			;next move
			(defq new_brd (best-move brd color history))
			(cond
				((not new_brd)
					(if (in-check brd color)
						(reply +chess_reply_ended (cat (LF) "** Checkmate **" (LF)))
						(reply +chess_reply_ended (cat (LF) "** Stalemate **" (LF)))))
				((>= (reduce (lambda (cnt past_brd)
								(if (eql past_brd brd) (inc cnt) cnt)) history 0) 3)
					(reply +chess_reply_ended (cat (LF) "** Draw **" (LF))))
				(:t (reply +chess_reply_board new_brd))))
		;get moves
		;return list of legal boards for `color`
		(defq legal_boards (all-moves brd color))
		(if (empty? legal_boards)
			(if (in-check brd color)
				(reply +chess_reply_ended (cat (LF) "** Checkmate **" (LF)))
				(reply +chess_reply_ended (cat (LF) "** Stalemate **" (LF))))
			(reply +chess_reply_moves (apply (const cat) legal_boards)))))

(defun main ()
	(child-loop (const (* 5 +second)) (const work)))
