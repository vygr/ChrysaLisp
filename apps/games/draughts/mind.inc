;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Draughts, how good a position is and the best move of it, by looking so
; many moves deep. It is never left where the one to move has to take, as how
; good that is is not known till the taking is done, and a move that is the
; only one there is costs no depth.
;
; A mind is what a game is to who thinks of it, (position past): past the keys
; of the positions there have been since the last that can not come again.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "class/buf/lisp.inc")
(import "./rules.inc")

;what a win is worth, less how many moves off it is, and more than anything is
(defq +worth_mate 30000 +worth_most 32000)

;what the table has of a position: its key, mixed with the rest, so one half written by another is no match, and
;then which of its moves is best, how deep was looked, if its worth is that, or more or less, and its worth
(structure +seen 0
	(long key data))
(enums +sure 0
	(enum exact over under))
;a mind is the game: where it is at, and the key of each position there has been that can come again
(enums +mind 0
	(enum position past))
;a ply that is being looked at: its position and its moves, the one thought best, the one that was last
;tried, how deep is left, the worth it was given to beat and each side has, the best so far and which that
;is, its key and where in the table it goes
(enums +frame 0
	(enum position moves hint tried left was_alpha beta alpha best which key at))

;module
(env-push)

(defq +seen_move 0xff +seen_deep 8 +seen_sure 16 +seen_worth 24 +seen_byte 0xff
	;no move has been tried, or is hinted at, and the hint is the one to try; and how often it is asked to go on
	+move_none -1 +move_hint -2 +ask_every 1024
	;how deep is looked at most, all the taking that there is with it
	+plies_most 80
	;the worth of a man on each square as his side sees the board, its own edge first: to keep that edge till
	;late, to go on, and by the middle
	+man_worths ''(
		108 100 108 100
		100 101 102 100
		101 105 104 101
		102 106 107 104
		106 110 109 105
		110 113 113 110
		118 120 120 118
		100 100 100 100)
	;and of a king, the long way from corner to corner the best of it
	+king_worths ''(
		144 146 148 156
		146 150 156 146
		146 156 158 148
		156 160 154 148
		148 154 160 156
		148 158 156 146
		146 156 150 146
		156 148 146 144)
	;a count of men is over the worth of them, and what is ahead gains by each there is less of
	+worth_count 16 +worth_mask 0xffff +worth_fewer 2
	;a position's bits are looked up so many at a time
	+part_bits 12 +part_mask 0xfff)

(defun worth-parts (worths)
	; (worth-parts (worth ...)) -> (nums nums nums)
	;the worth of each set of men there may be in each third of a position's bits
	(defq by_bit (map! (# 0) (list) 0 36))
	(each (lambda (bit worth) (elem-set by_bit (- 63 (nlz bit)) (+ worth (<< 1 +worth_count)))) *bits* worths)
	(map (lambda (from)
		(reduce! (lambda (out worth) (cat out (map (# (+ %0 worth)) out)))
			(list by_bit) (list 0) from (+ from +part_bits))) (list 0 +part_bits (* 2 +part_bits))))

(defq *man_black* (worth-parts +man_worths) *man_white* (worth-parts (reverse +man_worths))
	*kings_worth* (worth-parts +king_worths))

(defun parts-worth (parts mask)
	; (parts-worth parts mask) -> num
	(+ (elem-get (first parts) (logand mask +part_mask)) (elem-get (second parts) (logand (>> mask +part_bits) +part_mask)) (elem-get (third parts) (>> mask (const (* 2 +part_bits))))))

(defun position-worth (position)
	; (position-worth position) -> num
	;how good it is for the one to move, by who is there
	(enum-bind +position position black white kings turn)
	(defq men (lognot kings) ours (+ (parts-worth *man_black* (logand black men)) (parts-worth *kings_worth* (logand black kings)))
		theirs (+ (parts-worth *man_white* (logand white men)) (parts-worth *kings_worth* (logand white kings)))
		many (>> ours +worth_count) against (>> theirs +worth_count) ours (logand ours +worth_mask) theirs (logand theirs +worth_mask)
		ahead (- ours theirs) fewer (* +worth_fewer (- (const (* 2 +men_side)) many against))
		ahead (cond ((> many against) (+ ahead fewer)) ((< many against) (- ahead fewer)) (ahead)))
	(if (= turn +turn_black) ahead (neg ahead)))

(defun position-key (position)
	; (position-key position) -> num
	(enum-bind +position position black white kings turn)
	(defq key (logxor (* black 0x1e3779b97f4a7c15) (* white 0x3f58476d1ce4e5b9) (* kings 0x14d049bb133111eb) turn))
	(>>> (logxor key (>>> key 29)) 1))

(defun mind-table (power &optional key)
	; (mind-table power [key]) -> :nil | table
	;room to keep what is known of 2 to the power positions, that all who think on this machine share, by its key
	(if key (buf (* (<< 1 power) +seen_size) key) (buf (* (<< 1 power) +seen_size))))

(defun mind-search (mind deep table mask on)
	; (mind-search mind deep table mask lambda) -> (done nodes worth move)
	;looked at so deep, mask the last of the table's positions, (on) asked every so many positions if it is to go on
	(defq keys (cat (elem-get mind +mind_past)) stack (list) next (elem-get mind +mind_position) alpha (neg +worth_most) beta +worth_most left deep worth :nil
		nodes 0 going :t best_move 0 best_worth 0)
	(while going
		(when next
			;into a position: what it is worth is known at once, or its moves are to be gone through
			(++ nodes)
			(if (= (% nodes +ask_every) 0) (setq going (on)))
			(defq key (position-key next) ply (length stack) at (* (logand key mask) +seen_size) hint +move_none)
			(cond
				((and (> ply 0) (find key keys)) (setq worth 0))
				((empty? (defq moves (draughts-moves next))) (setq worth (- ply +worth_mate)))
				((or (and (<= left 0) (< (first moves) (const (<< 1 +move_taken)))) (>= ply +plies_most)) (setq worth (position-worth next)))
				(:t (defq data (buf-get table (+ at +seen_data) +type_long))
					(when (= (logxor (buf-get table at +type_long) data) key)
						(setq hint (logand data +seen_move))
						(defq sure (logand (>> data +seen_sure) +seen_byte) was (- (>>> data +seen_worth) +worth_most))
						(and (> ply 0) (>= (logand (>> data +seen_deep) +seen_byte) (max left 0))
							(or (= sure +sure_exact) (and (= sure +sure_over) (>= was beta)) (and (= sure +sure_under) (<= was alpha)))
							(setq worth was)))
					(unless worth
						(push keys key)
						;the one thought best goes first
						(push stack (list next moves (if (< hint (length moves)) hint +move_none) +move_none left alpha beta alpha (neg +worth_most) 0 key at)))))
			(setq next :nil))
		(cond
			((empty? stack) (setq going :nil))
			(:t (defq frame (last stack))
				(enum-bind +frame frame position moves hint tried left was_alpha beta alpha best which key at)
				(when worth
					;what the move just tried came to
					(defq got (neg worth))
					(setq worth :nil)
					(when (> got best)
						(elem-set frame +frame_best (setq best got)) (elem-set frame +frame_which (setq which (if (>= tried 0) tried hint)))
						(if (> got alpha) (elem-set frame +frame_alpha (setq alpha got)))))
				;the next to try: the hint first, and it is not tried again
				(defq todo (if (= tried +move_none) (if (or (= hint +move_none) (/= best (neg +worth_most))) 0 +move_hint) (inc tried)))
				(and (>= todo 0) (= todo hint) (++ todo))
				(cond
					((or (>= alpha beta) (>= todo (length moves)))
						(pop stack) (pop keys)
						(and (/= left 0) (< (abs best) (const (- +worth_mate 1000)))
							(defq data (+ which (<< (max left 0) +seen_deep) (<< (cond ((<= best was_alpha) +sure_under) ((>= best beta) +sure_over) (+sure_exact)) +seen_sure) (<< (+ best +worth_most) +seen_worth)))
							(buf-set (buf-set table (+ at +seen_data) +type_long data) at +type_long (logxor key data)))
						(setq worth best best_worth best best_move (elem-get moves which))
						(if (empty? stack) (setq going :nil)))
					(:t (if (>= todo 0) (elem-set frame +frame_tried todo))
						(setq next (draughts-play position (elem-get moves (if (= todo +move_hint) hint todo)))
							left (if (= (length moves) 1) left (dec left)) beta (neg alpha) alpha (neg (elem-get frame +frame_beta))))))))
	(list (and (empty? stack) (nil? next)) nodes best_worth best_move))

(defun mind-state (mind)
	; (mind-state mind) -> str
	;to go to another, (mind-of)
	(join (map (const str) (cat (elem-get mind +mind_position) (elem-get mind +mind_past))) " "))

(defun mind-of (state)
	; (mind-of state) -> mind
	(defq nums (map (const str-to-num) (split state " ")))
	(list (slice nums 0 +position_size) (slice nums +position_size -1)))

;module
(export-symbols '(*man_black* *man_white* *kings_worth* position-worth position-key mind-table mind-search mind-state mind-of))
(env-pop)
