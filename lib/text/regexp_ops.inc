;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a regexp program's kinds
;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the kinds of a regexp's elements, lib/text/regexp.inc, and of its program,
;four longs an element, that the native of lib/text/lisp.vp runs: a test of
;the character, in a class, not in it, or any; a split, its one or two ways
;on; ^, $ and a whole word's edge; and a group's start and end, its slot
(defq +rx_in 0 +rx_out 1 +rx_any 2 +rx_split 3 +rx_bol 4 +rx_eol 5 +rx_word 6
	+rx_open 7 +rx_close 8)

;longs an element, and a step of a chain
(defq +rx_elem_size 4)

;a chain's literal, two or more characters compared, a kind of no program
(defq +rx_lit 9)

;the edges of a word: a whole word's, !, as ChrysaLisp has words, my-name
;one; and \b and \B, one and not one, as grep and others have them
(defq +rx_edge_whole 0 +rx_edge_is 1 +rx_edge_not 2)

;what a ^ is the start of: the text, or any line of it
(defq +rx_text 0 +rx_line 1)

;the ways a run is told where a match may begin: anywhere, a character of a
;class, one not of it
(defq +rx_way_any 0 +rx_way_in 1 +rx_way_out 2)

;the tiers of a compiled pattern, what runs it: its program; a plain
;literal, no program at all; a chain of steps, none ever taken back; and
;plain literals, any of them. The last is not in the pattern compiled,
;that has the tier an older native runs it by, but known by its words
(defq +rx_tier_program 0 +rx_tier_literal 1 +rx_tier_chain 2 +rx_tier_words 3
	+rx_tier_made 4)

;a compiled pattern's fields: the natives of a text and of lines, the way
;and the first set, the program, the classes, the count of slots, the tier,
;the text a match must hold, the tables, the words, its own native code, 0
;till it is asked for and :nil if it can not be, and what every match holds.
;An older native is given them too: a new one goes at the end
(defq +rx_meta_search 0 +rx_meta_lines 1 +rx_meta_way 2 +rx_meta_first 3 +rx_meta_prog 4
	+rx_meta_classes 5 +rx_meta_slots 6 +rx_meta_tier 7 +rx_meta_need 8 +rx_meta_tables 9
	+rx_meta_words 10 +rx_meta_own 11 +rx_meta_held 12)
