;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, the rules and the player: a mind is a str that has a game in it,
; as its engine, ./lisp.vp, has it, and room to think of it. Its moves are
; numbers, a (bits +step) of ./men.inc, and a position goes in and comes
; out as text, FEN, that all that plays chess knows.
;
; A game is played on by (mind-play). It is thought of by (mind-ask), what
; is wanted, and (mind-think), so many positions at a time, so that the
; task that thinks may read its mail between.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "class/buf/lisp.inc")
(import "./men.inc")

(defq +fen_start "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
	;the men as FEN has them, white's and then black's, each at its number
	+fen_men " PNBRQK  pnbrqk " +fen_rights "KQkq")

;module
(env-push)

(ffi (cat (path-to-file) "mind") mind-do)
; (mind-do mind do arg [table]) -> num

;what each kind of man is worth, in the middle of a game and at its end, in hundredths of a pawn, how
;much of the middle it is, and its row of these tables
(enums +worth_of 0
	(enum middle ending weight squares ending_squares))

;what a man is worth more or less for the square it is on, as white sees the board, a8 first
(defq +pawn_squares ''(
		0 0 0 0 0 0 0 0
		50 50 50 50 50 50 50 50
		10 10 20 30 30 20 10 10
		5 5 10 25 25 10 5 5
		0 0 0 20 20 0 0 0
		5 -5 -10 0 0 -10 -5 5
		5 10 10 -20 -20 10 10 5
		0 0 0 0 0 0 0 0)
	+pawn_ending ''(
		0 0 0 0 0 0 0 0
		100 100 100 100 100 100 100 100
		60 60 60 60 60 60 60 60
		30 30 30 30 30 30 30 30
		12 12 12 12 12 12 12 12
		4 4 4 4 4 4 4 4
		0 0 0 0 0 0 0 0
		0 0 0 0 0 0 0 0)
	+knight_squares ''(
		-50 -40 -30 -30 -30 -30 -40 -50
		-40 -20 0 0 0 0 -20 -40
		-30 0 10 15 15 10 0 -30
		-30 5 15 20 20 15 5 -30
		-30 0 15 20 20 15 0 -30
		-30 5 10 15 15 10 5 -30
		-40 -20 0 5 5 0 -20 -40
		-50 -40 -30 -30 -30 -30 -40 -50)
	+bishop_squares ''(
		-20 -10 -10 -10 -10 -10 -10 -20
		-10 0 0 0 0 0 0 -10
		-10 0 5 10 10 5 0 -10
		-10 5 5 10 10 5 5 -10
		-10 0 10 10 10 10 0 -10
		-10 10 10 10 10 10 10 -10
		-10 5 0 0 0 0 5 -10
		-20 -10 -10 -10 -10 -10 -10 -20)
	+rook_squares ''(
		0 0 0 0 0 0 0 0
		5 10 10 10 10 10 10 5
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		-5 0 0 0 0 0 0 -5
		0 0 0 5 5 0 0 0)
	+queen_squares ''(
		-20 -10 -10 -5 -5 -10 -10 -20
		-10 0 0 0 0 0 0 -10
		-10 0 5 5 5 5 0 -10
		-5 0 5 5 5 5 0 -5
		0 0 5 5 5 5 0 -5
		-10 5 5 5 5 5 0 -10
		-10 0 5 0 0 0 0 -10
		-20 -10 -10 -5 -5 -10 -10 -20)
	+king_squares ''(
		-30 -40 -40 -50 -50 -40 -40 -30
		-30 -40 -40 -50 -50 -40 -40 -30
		-30 -40 -40 -50 -50 -40 -40 -30
		-30 -40 -40 -50 -50 -40 -40 -30
		-20 -30 -30 -40 -40 -30 -30 -20
		-10 -20 -20 -20 -20 -20 -20 -10
		20 20 0 0 0 0 20 20
		20 30 10 0 0 10 30 20)
	+king_ending ''(
		-50 -40 -30 -20 -20 -30 -40 -50
		-30 -20 -10 0 0 -10 -20 -30
		-30 -10 20 30 30 20 -10 -30
		-30 -10 30 40 40 30 -10 -30
		-30 -10 30 40 40 30 -10 -30
		-30 -10 20 30 30 20 -10 -30
		-30 -30 0 0 0 0 -30 -30
		-50 -30 -30 -30 -30 -30 -30 -50)
	;what is left of the rights by the square a king or a rook goes from, or is taken on
	+rights_all (bit-mask +right_white_short +right_white_long +right_black_short +right_black_long)
	;more than a man is worth that taking it might win by where it leaves the rest
	+price_over 200)

(defq +worths (list quote (list
	(list 100 120 +men_pawn +pawn_squares +pawn_ending)
	(list 320 300 10 +knight_squares +knight_squares)
	(list 330 320 10 +bishop_squares +bishop_squares)
	(list 500 530 22 +rook_squares +rook_squares)
	(list 950 950 43 +queen_squares +queen_squares)
	(list 0 0 0 +king_squares +king_ending))))

(defun mind-key ()
	;the next of a run of keys that is the same for every mind, so a table may be shared
	(setq seed (logxor seed (>> seed 12)) seed (logxor seed (<< seed 25)) seed (logxor seed (>> seed 27)))
	(* seed 2685821657736338717))

(defun square-text (at)
	; (square-text at) -> str
	(cat (elem-get "abcdefgh" (logand at +square_file)) (elem-get "12345678" (>> at +square_rank_bit))))

(defun square-of (text)
	; (square-of str) -> at
	(+ (find (first text) "abcdefgh") (* +rank (find (second text) "12345678"))))

(defun mind-set (mind fen)
	; (mind-set mind fen) -> mind
	;a game that starts from there, none of the positions before it known. What was thought before is
	;kept, how good a move has been
	(bind '(men turn &optional rights passing quiet &ignore) (split fen " "))
	(defq turn (if (eql turn "b") +man_black 0) at +square_rank worth 0 weight 0
		rights (reduce (# (logior %0 (if (defq i (find %1 +fen_rights)) (<< 1 i) 0))) (ifn rights "-") 0)
		passing (if (or (not passing) (eql passing "-")) 0 (square-of passing)))
	(each! (lambda () (set-byte mind (+ +mind_board (!)) 0)) '() 0 +squares)
	(defq key (logxor (if (= turn 0) 0 (getf mind +mind_turn_key)) (get-long mind (+ +mind_rights_keys (* rights +long_size)))
			(get-long mind (+ +mind_passing_keys (* passing +long_size)))))
	(each (lambda (c)
			(cond
				((eql c "/") (setq at (- (logand at +square_rank) +rank)))
				((defq man (find c (slice +fen_men 1 -1)))
					(++ man)
					(defq stood (+ +mind_stood (* (+ (* man +squares) at) +stood_size)))
					(set-byte mind (+ +mind_board at) man)
					(setq key (logxor key (get-long mind (+ stood +stood_key))) worth (+ worth (get-long mind (+ stood +stood_worth)))
						weight (+ weight (get-int mind (+ +mind_weights (* man +int_size)))))
					(if (= (logand man +man_kind) +man_king)
						(set-int mind (+ +mind_king (>> (logand man +man_black) 1)) at))
					(++ at))
				(:t (setq at (+ at (str-to-num c))))))
		men)
	(setf-> mind (+mind_key key) (+mind_turn turn) (+mind_rights rights) (+mind_passing passing)
		(+mind_quiet (if quiet (str-to-num quiet) 0)) (+mind_worth worth) (+mind_men weight) (+mind_past 0) (+mind_ply -1)))

(defun mind-new ()
	; (mind-new) -> mind
	;a mind with all it knows before any game: what each man is worth on each square, and the keys
	(defq mind (pad "" +mind_size "\x00") seed 88172645463325252)
	(each (lambda ((middle ending weight squares ending_squares))
			(defq kind (inc (!)) base +mind_stood)
			(set-int mind (+ +mind_weights (* kind +int_size)) weight)
			(set-int mind (+ +mind_weights (* (+ kind +man_black) +int_size)) weight)
			(set-int mind (+ +mind_prices (* kind +int_size)) (+ middle +price_over))
			(set-int mind (+ +mind_prices (* (+ kind +man_black) +int_size)) (+ middle +price_over))
			(each (lambda (more more_ending)
					(defq file (logand (!) 7) row (>> (!) 3)
						worth (+ middle more (<< (+ ending more_ending) +worth_bits)))
					(each (lambda (man rank by)
							(defq at (+ base (* (+ (* man +squares) (* rank +rank) file) +stood_size)))
							(set-long mind (+ at +stood_key) (mind-key))
							(set-long mind (+ at +stood_worth) (* by worth)))
						(list kind (+ kind +man_black)) (list (- 7 row) row) '(1 -1)))
				squares ending_squares))
		+worths)
	(each! (lambda () (set-long mind (+ +mind_rights_keys (* (!) +long_size)) (mind-key))) '() 0 16)
	;none is 0, a1, that no pawn comes to in passing, and has no key
	(each! (lambda () (set-long mind (+ +mind_passing_keys (* (!) +long_size)) (mind-key))) '() 1 +squares)
	(setf mind +mind_turn_key (mind-key))
	(each! (lambda () (set-byte mind (+ +mind_left (!)) +rights_all)) '() 0 +squares)
	(each (# (set-byte mind (+ +mind_left %0) (logand +rights_all (lognot %1))))
		(list +at_e1 +at_h1 +at_a1 +at_e8 +at_h8 +at_a8)
		(list (bit-mask +right_white_short +right_white_long) +right_white_short +right_white_long
			(bit-mask +right_black_short +right_black_long) +right_black_short +right_black_long))
	(mind-set mind +fen_start))

(defun mind-fen (mind)
	; (mind-fen mind) -> fen
	;the position, but for how many moves there have been, which a mind does not keep
	(defq men (map! (lambda ()
				(defq rank (* (- 7 (!)) +rank) gap 0 out "")
				(each! (lambda ()
						(defq man (get-ubyte mind (+ +mind_board rank (!))))
						(cond
							((= man 0) (++ gap))
							(:t (setq out (cat out (if (> gap 0) (str gap) "") (elem-get +fen_men man)) gap 0)))) '() 0 8)
				(if (> gap 0) (cat out (str gap)) out)) '() 0 8)
		rights (getf mind +mind_rights) passing (getf mind +mind_passing)
		kept (join (filter (# (bits? rights (<< 1 (find %0 +fen_rights)))) +fen_rights) ""))
	(cat (join men "/") (if (= (getf mind +mind_turn) 0) " w " " b ") (if (empty? kept) "-" kept) " "
		(if (= passing 0) "-" (square-text passing)) " " (str (getf mind +mind_quiet))))

(defun mind-moves (mind)
	; (mind-moves mind) -> (move ...)
	;all the moves there are, none that leaves its king to be taken. If there are none it is mate, or
	;stalemate, by (mind-checked?), that is of when this was last asked
	(map! (lambda () (get-long mind (+ +mind_moves (* (!) +long_size))))
		'() 0 (mind-do mind +do_moves 0)))

(defun mind-checked? (mind)
	; (mind-checked? mind) -> :t | :nil
	(/= (getf mind +mind_checked) 0))

(defun mind-play (mind move)
	; (mind-play mind move) -> :t | :nil
	;a move of the list made, :nil if it leaves its king to be taken, and then it is not
	(= (mind-do mind +do_play move) 0))

(defun mind-count (mind deep)
	; (mind-count mind deep) -> num
	;how many positions there are that many moves on, what proves the rules
	(mind-do mind +do_count deep))

(defun mind-state (mind)
	; (mind-state mind) -> str
	;the game as it is now, and the positions there have been that may come again, to go to another mind
	(cat (slice mind 0 +mind_left) (slice mind +mind_keys (+ +mind_keys (* (getf mind +mind_past) +long_size)))))

(defun mind-state-set (mind state)
	; (mind-state-set mind state) -> mind
	(defq kept (- (length state) +mind_left))
	;none is a type to (obj-set), not a size
	(if (> kept 0) (obj-set mind (+ +str_data +mind_keys) kept (slice state +mind_left -1)))
	(obj-set mind +str_data +mind_left (slice state 0 +mind_left)))

(defun mind-table (power &optional key)
	; (mind-table power [key]) -> :nil | table
	;room to keep what is known of 2 to the power positions, that all who think on this machine may
	;share, by its key
	(if key (buf (* (<< 1 power) +seen_size) key) (buf (* (<< 1 power) +seen_size))))

(defun mind-ask (mind alpha beta deep)
	; (mind-ask mind alpha beta deep) -> mind
	;how good is it for the one to move, so many moves deep: between those two, or no more than that it
	;is one of them or past it
	(setf-> mind (+mind_alpha alpha) (+mind_beta beta) (+mind_depth deep) (+mind_ply -1) (+mind_nodes 0)))

(defun mind-think (mind table many)
	; (mind-think mind table many) -> :t | :nil
	;gone on with for so many positions more: :t if it is done, how good is its +mind_value and by what
	;move its +mind_best
	(setf mind +mind_until (+ (getf mind +mind_nodes) many))
	(= (mind-do mind +do_think 0 table) 1))

(defun move-text (move)
	; (move-text move) -> str
	;a move by its squares, e2e4, and what a pawn is made, e7e8q
	(defq made (logand (>> move +step_made) +man_kind))
	(cat (square-text (logand move +move_square)) (square-text (logand (>> move +step_to) +move_square))
		(if (= made 0) "" (elem-get +fen_men (+ made +man_black)))))

;module
(export-symbols '(mind-do mind-new mind-set mind-fen mind-moves mind-checked? mind-play mind-count mind-state mind-state-set mind-table mind-ask mind-think
	move-text square-text square-of))
(env-pop)
