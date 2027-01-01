;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A table for a game of two sides on a board, names only: its squares and
; who stands on them, as a game's Lisp and its engine, in VP, both have them.
;
; A square is a byte, its rank over its file, a1 0, h8 0x77: one a step
; takes off the board has a bit of +off_board. A man is a number, what kind he
; is from 1 up, +man_kind, and +man_black if he is black's; 0 is none.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq +man_kind 7 +man_black 8 +off_board 0x88 +squares 128 +rank 16)
