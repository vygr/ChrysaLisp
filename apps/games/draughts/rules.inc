;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Draughts, its rules, the English ones: 8 by 8, twelve men each, black
; first. A man goes forward only, a king either way, a square at a time. Who
; can take must, and goes on taking till there is no more, and a man who
; comes to the far edge is a king, and his move is over.
;
; A position is (black white kings turn), a bit to a square in each, turn
; +turn_black or +turn_white. The bits are of the 32 dark squares, 1 to 32 as
; draughts numbers them, black's own edge first, with one left out after
; each eight, so that a step is 4 or 5 bits up or down wherever it is from,
; and one off the board is to a bit that is left out.
;
; A move is a number as a table has it, lib/table/match.inc, and over its two
; squares the bits of all it takes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/match.inc")

(enums +turn 0
	(enum black white))
(enums +position 0
	(enum black white kings turn))

(defq +move_taken 16
	;the dark squares, those of a rank, and the men a side begins with
	+darks 32 +darks_rank 4 +men_side 12)

;module
(env-push)

(defun square-bits ()
	; (square-bits) -> (bit ...)
	;the bit of each of the 32 squares
	(map! (# (<< 1 (+ (!) (/ (!) (const (* 2 +darks_rank)))))) (list) 0 +darks))

(defun square-codes ()
	; (square-codes) -> (at ...)
	;where each of the 32 squares is on a table's board, ./squares.inc there: 1 is b8 and 29 a1
	(map! (# (defq row (/ (!) +darks_rank)) (+ (* (- 7 row) +rank) (* (% (!) +darks_rank) 2) (logand (inc row) 1))) (list) 0 +darks))

(defq *bits* (square-bits) *codes* (square-codes)
	+squares_all (reduce (const logior) *bits*)
	;black's men at the start, and white's, and the far edge of each
	+black_opens (reduce (const logior) (slice *bits* 0 +men_side)) +white_opens (reduce (const logior) (slice *bits* (- +darks +men_side) +darks))
	+kings_black (reduce (const logior) (slice *bits* (- +darks +darks_rank) +darks)) +kings_white (reduce (const logior) (slice *bits* 0 +darks_rank))
	;no two powers of 2 up to 36 leave the same over 37: a square's code by its bit so
	+bit_mod 37
	*bit_codes* (reduce! (lambda (out bit code) (elem-set out (% bit +bit_mod) code)) (list *bits* *codes*) (cap +bit_mod (map! (const (# 0)) (list) 0 +bit_mod)))
	*code_bits* (reduce! (lambda (out bit code) (elem-set out code bit)) (list *bits* *codes*) (map! (const (# 0)) (list) 0 +squares))
	;the ways of a man of each side, and of a king, by how many bits a step is
	*ways* '((4 5) (-4 -5)) *king_ways* '(4 5 -4 -5))

(defun bit-code (bit)
	; (bit-code bit) -> at
	(elem-get *bit_codes* (% bit +bit_mod)))

(defun code-bit (at)
	; (code-bit at) -> bit
	;0 for one that is no dark square
	(elem-get *code_bits* at))

(defun square-num (at)
	; (square-num at) -> num
	;as draughts numbers it, 1 to 32
	(inc (find at *codes*)))

(defun bits-go (mask way)
	; (bits-go mask way) -> mask
	(if (> way 0) (<< mask way) (>>> mask (neg way))))

(defun draughts-opens ()
	; (draughts-opens) -> position
	(list +black_opens +white_opens 0 +turn_black))

(defun draughts-takers (position)
	; (draughts-takers position) -> bits
	;those of the one to move who can take
	(enum-bind +position position black white kings turn)
	(defq own (if (= turn +turn_black) black white) other (if (= turn +turn_black) white black) clear (logand +squares_all (lognot (logior black white))) ours (logand own kings) forward (elem-get *ways* turn))
	(reduce (lambda (out way)
		(logior out (logand (if (find way forward) own ours) (bits-go (logand other (bits-go clear (neg way))) (neg way)))))
		*king_ways* 0))

(defun taking-paths (position from)
	; (taking-paths position bit) -> ((taken bit ...) ...)
	;all the ways one who can take may: who he takes, and each square he is on from first to last
	(enum-bind +position position black white kings turn)
	(defq other (if (= turn +turn_black) white black) clear (logior from (logand +squares_all (lognot (logior black white))))
		king (bits? kings from) ways (if king *king_ways* (elem-get *ways* turn)) edge (cond (king 0) ((= turn +turn_black) +kings_black) (+kings_white))
		out (list) todo (list (list 0 from)))
	(while (defq path (pop todo))
		(defq taken (first path) at (last path) on :nil)
		;the far edge ends it, for a man
		(unless (bits? at edge)
			(each (lambda (way)
				(defq over (logand (bits-go at way) other (lognot taken)) to (logand (bits-go over way) clear))
				(when (/= to 0)
					(setq on :t)
					(push todo (cat (list (logior taken over)) (rest path) (list to))))) ways))
		(unless on (push out path)))
	out)

(defun draughts-moves (position)
	; (draughts-moves position) -> (move ...)
	(enum-bind +position position black white kings turn)
	(defq takers (draughts-takers position) out (list))
	(cond
		((/= takers 0)
			(while (/= takers 0)
				(defq from (logand takers (neg takers)))
				(setq takers (logxor takers from))
				(each (lambda (path)
					(defq move (+ (bit-code from) (<< (bit-code (last path)) +move_to) (<< (first path) +move_taken)))
					;the same taken the other way round is the same move
					(unless (find move out) (push out move)))
					(taking-paths position from))))
		(:t (defq own (if (= turn +turn_black) black white) ours (logand own kings) clear (logand +squares_all (lognot (logior black white))) forward (elem-get *ways* turn))
			(each (lambda (way)
				(defq tos (logand (bits-go (if (find way forward) own ours) way) clear))
				(while (/= tos 0)
					(defq to (logand tos (neg tos)))
					(setq tos (logxor tos to))
					(push out (+ (bit-code (bits-go to (neg way))) (<< (bit-code to) +move_to)))))
				*king_ways*)))
	out)

(defun draughts-play (position move)
	; (draughts-play position move) -> position
	(enum-bind +position position black white kings turn)
	(defq from (code-bit (table-move-from move)) to (code-bit (table-move-to move)) taken (>> move +move_taken) left (lognot taken)
		king (or (bits? kings from) (bits? to (if (= turn +turn_black) +kings_black +kings_white)))
		kings (logand kings left (lognot from)) kings (if king (logior kings to) kings))
	(if (= turn +turn_black)
		(list (logior (logand black (lognot from)) to) (logand white left) kings +turn_white)
		(list (logand black left) (logior (logand white (lognot from)) to) kings +turn_black)))

(defun draughts-path (position move)
	; (draughts-path position move) -> (at ...)
	;each square a move is on, its first and its last with those between
	(defq taken (>> move +move_taken) from (table-move-from move) to (table-move-to move))
	(if (= taken 0) (list from to)
		(map! (const bit-code) (slice (filter (# (and (= (first %0) taken) (= (bit-code (last %0)) to))) (taking-paths position (code-bit from))) 0 1) 1)))

(defun draughts-text (position move)
	; (draughts-text position move) -> str
	;as it is written, 11-15, 15x22, and each square he is on of one who takes more than the one, 26x17x10x1
	(join (map (# (str (square-num %0))) (draughts-path position move)) (if (= (>> move +move_taken) 0) "-" "x")))

(defun draughts-read (position moves text)
	; (draughts-read position (move ...) text) -> :nil | move
	;the move a text is, of those there are: 15x22, or with squares between, if more than one way would go there
	(defq nums (map (const str-to-num) (split text "-x")) best :nil)
	(when (and (> (length nums) 1) (every (# (<= 1 %0 +darks)) nums))
		(defq codes (map (# (elem-get *codes* (dec %0))) nums) could (filter (# (and (= (table-move-from %0) (first codes)) (= (table-move-to %0) (last codes)))) moves))
		(ifn (some (# (if (eql (draughts-text position %0) text) %0)) could) (if (nempty? could) (first could)))))

;module
(export-symbols '(bit-code code-bit square-num draughts-opens draughts-takers draughts-moves draughts-play draughts-path draughts-text draughts-read *bits* *codes* *bit_codes* *code_bits* *ways* *king_ways* +squares_all +kings_black +kings_white))
(env-pop)
