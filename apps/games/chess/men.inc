;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, names only: what its engine, ./lisp.vp, and its Lisp, ./mind.inc,
; both say of the men, of a move and of a mind, the one block of memory
; that is a game as the engine has it and all it thinks with.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/squares.inc")

;what stands on a square, one of black's with +man_black in it as well
(enums +man 0
	(enum none pawn knight bishop rook queen king))

(defq +man_kinds 16)

;who may still castle, and to which side
(bits +right 0
	(bit white_short white_long black_short black_long))

;where the kings and the rooks begin
(defq +at_a1 0x00 +at_e1 0x04 +at_h1 0x07 +at_a8 0x70 +at_e8 0x74 +at_h8 0x77)

;a move is a number: the square from, the square to a byte up, what a pawn is made on the last rank,
;and over that what kind it is: a pawn's two squares, a pawn taken in passing, a castling. In a list
;of moves what it is thought to be worth is in the high half
(defq +step_to +move_to +step_made 16 +step_worth 32 +step_all 0x3fffff)
(bits +step 19
	(bit double passing castled))

;what a man is by the square it is on, by kind and square: what it does to the key of a position,
;and what it is worth, for white, its worth in the middle of a game and over that at the end of one
(structure +stood 0
	(long key worth))

;one ply of what is being thought of: what it was before its move, to put back; what is wanted of it;
;how far it has got
(structure +ply 0
	(long key)
	(int worth men rights passing quiet taken)
	(int alpha beta depth best was_alpha legal checked stage judged)
	(uint move best_move hash_move killer other_killer)
	(long next end))

;how a ply waits for the one under it: to see if it may pass, one looked at less deep, one asked only
;if it is better, or one asked how good it is
(enums +wait 0
	(enum pass less asked whole))

(defq +plies_most 120 +keys_most 640 +moves_most 12000
	;what mate is worth, less how far off it is, and more than anything is. Each is under 16 bits
	+worth_mate 30000 +worth_mates 29000 +worth_most 32000
	;so many: a worth in the middle of a game has one at its end over it
	+worth_bits 16
	;how much of a game is its middle, by the men there are: the pawns are counted over it
	+men_most 256 +men_pawn 0x10000)

(structure +mind 0
	(struct board +squares)
	(long key nodes until)
	;where each king is, black's after white's, whose turn it is, 0 or +man_black, and the rest of a position
	(int king king_black turn rights passing quiet worth men past)
	;what is asked, and what is answered
	(int alpha beta depth value checked ply age)
	(uint best)
	;how many of the table there are, less one
	(long mask)
	;the rights left as a man goes from or comes to a square
	(struct left +squares)
	;how much of the middle of a game each man is
	(align)
	(struct weights (* +man_kinds +int_size))
	;and what taking it wins, at the most
	(struct prices (* +man_kinds +int_size))
	(struct rights_keys (* 16 +long_size))
	(struct passing_keys (* +squares +long_size))
	(long turn_key)
	;the keys of the positions there have been since one that can not come again
	(struct keys (* +keys_most +long_size))
	(struct stood (* +man_kinds +squares +stood_size))
	;how often a man to a square has been good
	(struct good (* +man_kinds +squares +int_size))
	(struct plies (* +plies_most +ply_size))
	(struct moves (* +moves_most +long_size)))

;what the engine is asked to do
(enums +do 0
	(enum moves play count think))

;what of the table there is for a position: its key, with the rest in it, so one half written by
;another is no match, and a move, its worth, how deep, how old, and if it is that, or less, or more
(structure +seen 0
	(long key data))
(defq +seen_worth 32 +seen_depth 48 +seen_bound 56 +seen_age 58 +seen_depth_mask 0xff +seen_bound_mask 0x3)
(enums +sure 0
	(enum none exact over under))
