;;;;;;;;;;;;;;;;
; char constants
;;;;;;;;;;;;;;;;

(defq
	+char_nul 0
	+char_backspace 8
	+char_delete 127
	+char_tab 9
	+char_lf 10
	+char_vt 11
	+char_ff 12
	+char_cr 13
	+char_esc 27
	+char_double_quote 34
	+char_plusminus 241
	+char_pound 156
	+char_space (ascii-code " ")
	+char_underscore (ascii-code "_")
	+char_ampersand (ascii-code "&")
	+char_pipe (ascii-code "|")
	+char_hash (ascii-code "#")
	+char_lrb (ascii-code "(")
	+char_rrb (ascii-code ")")
	+char_lsb (ascii-code "[")
	+char_rsb (ascii-code "]")
	+char_lcb (ascii-code "{")
	+char_rcb (ascii-code "}")
	+char_quote (ascii-code "'")
	+char_tick (ascii-code "`")
	+char_comma (ascii-code ",")
	+char_tilde (ascii-code "~")
	+char_grave (ascii-code "§")
	+char_semi (ascii-code ";")
	+char_colon (ascii-code ":")
	+char_dot (ascii-code ".")
	+char_at (ascii-code "@")
	+char_lt (ascii-code "<")
	+char_gt (ascii-code ">")
	+char_equal (ascii-code "=")
	+char_plus (ascii-code "+")
	+char_minus (ascii-code "-")
	+char_multiply (ascii-code "*")
	+char_divide (ascii-code "/")
	+char_question (ascii-code "?")
	+char_caret (ascii-code "^")
	+char_0 (ascii-code "0")
	+char_9 (ascii-code "9")
	+char_a (ascii-code "a")
	+char_A (ascii-code "A")
	+char_b (ascii-code "b")
	+char_B (ascii-code "B")
	+char_o (ascii-code "o")
	+char_O (ascii-code "O")
	+char_u (ascii-code "u")
	+char_U (ascii-code "U")
	+char_x (ascii-code "x")
	+char_X (ascii-code "X")
	+char_z (ascii-code "z")
	+char_Z (ascii-code "Z")
	+char_backslash (ascii-code {\}))

;the key of a key message, +ev_msg_key_key, of a key that has no char: its
;scancode, lib/consts/scodes.inc, and bit 30, so it is no char
(defq
	+key_home 0x4000004A +key_end 0x4000004D
	+key_right 0x4000004f +key_left 0x40000050
	+key_down 0x40000051 +key_up 0x40000052
	+key_kp_enter 0x40000058)
