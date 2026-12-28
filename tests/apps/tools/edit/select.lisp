(report-header "Edit: what its keys select, and the window told of it")
(import "./edit_kit.inc")
(import "apps/tools/edit/app_impl.lisp")
(ek-start (Editor-edit))

(ek-text "alpha beta\n(one (two three) four)\n\nlast" 0 0)
(defun es-key (key x y)
	; (es-key key x y) -> (picked width height)
	;what is selected from a place, and how wide and high the status bar
	;says it is
	(. *edit* :set_cursor x y)
	(refresh)
	(ek-key key)
	(list (ek-picked) (get :text *sw*) (get :text *sh*)))
(test-cases
	(es-key "w" 8 0) '("beta" "4" "0")
	;at either end of a word too, and of a space between two, the one it ends
	(es-key "w" 6 0) '("beta" "4" "0")
	(es-key "w" 10 0) '("beta" "4" "0")
	(es-key "w" 5 0) '("alpha" "5" "0")
	(es-key "w" 0 2) '("" "0" "0")
	(es-key "l" 3 1) '("(one (two three) four)\n" "0" "1")
	(es-key "p" 4 1) '("alpha beta\n(one (two three) four)\n" "0" "2")
	(es-key "p" 2 3) '("last\n" "0" "1")
	(es-key "b" 8 1) '("(two three)" "11" "0")
	(es-key "b" 1 1) '("(one (two three) four)" "22" "0")
	;in no brackets there is no block
	(es-key "b" 3 0) '("" "0" "0")
	(es-key "/" 18 1) '("four" "4" "0")
	(es-key "/" 0 1) '("(one (two three) four)" "22" "0")
	(es-key "a" 3 1) '("alpha beta\n(one (two three) four)\n\nlast\n" "0" "4"))
;a paragraph and a block are buttons too
(. *edit* :set_cursor 8 1)
((. *event_map* :find +event_block))
(assert-eq "by its button" "(two three)" (ek-picked))
(assert-eq "nothing selected is changed" "alpha beta\n(one (two three) four)\n\nlast\n" (ek-now))
