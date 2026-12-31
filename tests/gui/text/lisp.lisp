(report-header "Text: as much of it as is drawn, the room it asks for, and its paper by its state")
;nothing before it, so what it needs and does not import is an error here
(import "gui/text/lisp.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "././ctx/draws.inc")

;the most of a text, cut between characters
(defun tx-of (num) (apply (const cat) (map! (const (lambda () "a")) '() 0 num)))
(assert-list-eq "none, it exactly, and one more, cut to it" (list "" (tx-of +text_most) (tx-of +text_most))
	(map (const text-most) (list "" (tx-of +text_most) (tx-of (inc +text_most)))))
(each (lambda (code)
		;a character over the end by each of its bytes but the first, and one that ends at it
		(defq char (num-to-utf8 code) size (length char))
		(assert-list-eq (cat "a character of " (str size) " bytes, with each less than all of them in, is not there, and with all, is")
			(map! (# (- +text_most (if (= (!) size) 0 (!)))) '() 1 (inc size))
			(map! (# (length (text-most (cat (tx-of (- +text_most (!))) char "zz")))) '() 1 (inc size))))
	'(0xe9 0x1f600))

;the room it asks for
(ui-window tx_window ()
	(ui-text tx_text (:text "some words")))
(defq tx_bounds (font-glyph-bounds (get :font tx_text) "some words"))
(assert-list-eq "the room of its text in its font" tx_bounds (. tx_text :constraint))
(def tx_text :min_width 500 :min_height 1)
(assert-list-eq "or the least it is told, each way" (list 500 (second tx_bounds)) (. tx_text :constraint))
(undef tx_text :min_width :min_height)
(def tx_text :text (tx-of 600))
(assert-list-eq "of a long one, that of what is drawn" (font-glyph-bounds (get :font tx_text) (tx-of +text_most))
	(. tx_text :constraint))

;what is behind the text
(. tx_text :set_bounds 0 0 40 20)
(def tx_text :text "x")
(defun tx-paper (paper state)
	(def tx_text :paper paper :state state :paper_highlight 0xffc06020 :paper_select 0x80102030)
	(draws-filled (draws-of tx_text)))
(assert-list-eq "all of it its paper, the theme's wash over that when it is selected, the highlight's when that is what it is, both, the wash over that, and pressed alone, no other"
	'(((0xff406080 0 0 40 20)) ((0xff406080 0 0 40 20) (0x80102030 0 0 40 20)) ((0xffc06020 0 0 40 20))
		((0xffc06020 0 0 40 20) (0x80102030 0 0 40 20)) ((0xff406080 0 0 40 20)))
	(map (# (tx-paper 0xff406080 %0)) (list 0 +text_state_selected +text_state_highlight (bit-mask +text_state_highlight +text_state_selected) +text_state_pressed)))
