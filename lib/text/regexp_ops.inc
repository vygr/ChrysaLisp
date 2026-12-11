;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a regexp program's kinds
;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the kinds of a regexp's elements, lib/text/regexp.inc, and of its program,
;four longs an element, that the native of lib/text/lisp.vp runs: a test of
;the character, in a class, not in it, or any; a split, its one or two ways
;on; ^, $ and a whole word's edge; and a group's start and end, its slot
(defq +rx_in 0 +rx_out 1 +rx_any 2 +rx_split 3 +rx_bol 4 +rx_eol 5 +rx_word 6
	+rx_open 7 +rx_close 8)

;the ways a run is told where a match may begin: anywhere, a character of a
;class, one not of it; and a plain literal, run by no program at all
(defq +rx_way_any 0 +rx_way_in 1 +rx_way_out 2 +rx_way_literal 3)
