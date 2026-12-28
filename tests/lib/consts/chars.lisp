(report-header "Chars: the ones written as numbers are ASCII's, and a key with no char is its scancode over them all")
(import "lib/consts/chars.inc")
(import "lib/consts/scodes.inc")

;NUL BS HT LF VT FF CR ESC " and DEL, as ANSI X3.4 has them
(assert-list-eq "those with no letter of their own" '(0 8 9 10 11 12 13 27 0x22 127)
	(list +char_nul +char_backspace +char_tab +char_lf +char_vt +char_ff +char_cr +char_esc +char_double_quote +char_delete))
(assert-list-eq "and as a string has them" (map (const code) '("\t" "\n" "\r" "\q")) (list +char_tab +char_lf +char_cr +char_double_quote))
(assert-list-eq "the digits and the letters are runs, and case is 32" '(9 25 25 32 32 32 32 32 32)
	(map (const -) (list +char_9 +char_z +char_Z +char_a +char_b +char_o +char_u +char_x +char_z)
		(list +char_0 +char_a +char_A +char_A +char_B +char_O +char_U +char_X +char_Z)))
(assert-list-eq "what is opened is not what closes it" '(1 2 2 2)
	(map (const -) (list +char_rrb +char_rsb +char_rcb +char_gt) (list +char_lrb +char_lsb +char_lcb +char_lt)))

(defq kh_bit (<< 1 30))
(assert-list-eq "a key is its scancode and bit 30" (map (# (+ %0 kh_bit)) (list +sc_home +sc_end +sc_right +sc_left +sc_down +sc_up +sc_kp_enter))
	(list +key_home +key_end +key_right +key_left +key_down +key_up +key_kp_enter))
