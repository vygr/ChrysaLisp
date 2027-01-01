;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Solitaire, names only: what the native of its solver, ./lisp.vp, and its
; Lisp, ./solve.inc, both say of a search.
;
; A position is a number: a bit for each marble, by its hole, and over them
; what it scores, the less the better. A jump changes both by what it is, so
; one number is all there is to keep of a position.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/class/struct.inc")

;where in a position its score is, how many scores there may be, and the most jumps of a board
;and the one of none after them; the most ;positions kept of a level, 2 to this, and so many times that are looked at to keep them from; and how
;many places the table of those has, 2 to this
(defq +solve_score_at 48 +solve_score_kinds 1024 +solve_jumps_room 129 +solve_keep_bit 18 +solve_keep_most (<< 1 +solve_keep_bit)
	+solve_next_most (* 3 +solve_keep_most) +solve_set_bit 20 +solve_set_mask (dec (<< 1 +solve_set_bit))
	;what a position is stirred by to be looked for in it
	+solve_stir 0x1e3779b97f4a7c15)

;a jump: its three holes, which two of them a marble is in, and what it does to the score
(structure +solve_jump 0
	(long all had worth))

;a search: the level it is at, where that begins of all that are kept, how many it has and how many of those
;have been gone on from; the next level so far, numbered from base on, that is never again what it was so that the
;table is never cleared; how many are to be kept, and was any not
(structure +solve 0
	(long from count at base next keep cut found)
	;how many of the next level there are of each score
	(struct scores (* +solve_score_kinds +int_size))
	;the jumps, and one of none after them
	(struct jumps (* +solve_jumps_room +solve_jump_size)))

;and its memory: the table, by a number of the next level each, the next level, and all that are kept, level
;after level
(structure +solve_mem 0
	(struct set (<< +int_size +solve_set_bit))
	(struct next (* +solve_next_most +long_size))
	(offset kept))

;what it is asked: so many of a level gone on from, the best of the next kept, and where one came from
(enums +solve_do 0
	(enum grow keep back))

;what comes of a search: one marble left; that it can not be; or that no way was found, and there may be one. And
;of who asked, that it waits for that, or has waited long enough
(enums +solved 0
	(enum way no_way not_found asked lost))
