(report-header "Edit: what its keys cut, copy and paste")
(import "./edit_kit.inc")
(import "apps/tools/edit/app_impl.lisp")
(ek-start (Editor-edit))

(defq +ec_text "alpha beta\n(one (two three) four)\n\nlast para\nof two")
(defun ec-cut (key x y)
	; (ec-cut key x y) -> (clip text)
	(ek-text +ec_text x y)
	(list (ek-key key) (ek-now)))
(test-cases
	(ec-cut "W" 8 0) '("beta" "alpha \n(one (two three) four)\n\nlast para\nof two\n")
	(ec-cut "L" 8 0) '("alpha beta\n" "(one (two three) four)\n\nlast para\nof two\n")
	;the block the cursor is in, its brackets too
	(ec-cut "B" 8 1) '("(two three)" "alpha beta\n(one  four)\n\nlast para\nof two\n")
	(ec-cut "B" 2 1) '("(one (two three) four)" "alpha beta\n\n\nlast para\nof two\n")
	;a form is a word, or all of the brackets it is on
	(ec-cut "?" 2 1) '("one" "alpha beta\n( (two three) four)\n\nlast para\nof two\n")
	(ec-cut "?" 5 1) '("(two three)" "alpha beta\n(one  four)\n\nlast para\nof two\n")
	(first (ec-cut "P" 2 4)) "last para\nof two\n"
	(first (ec-cut "P" 2 0)) "alpha beta\n(one (two three) four)\n")

;copied, the text is as it was
(ek-text +ec_text 8 0)
(ek-key "w")
(defq ec_copied (ek-key "c"))
(assert-list-eq "copied, and still there" (list "beta" (cat +ec_text "\n")) (list ec_copied (ek-now)))
(assert-list-eq "with none selected there is nothing to copy" '("" "alpha beta\n") (progn (ek-text "alpha beta" 3 0) (list (ek-key "c") (ek-now))))

;pasted over what is selected, and at the cursor if none is
(ek-text "alpha beta" 0 0)
(ek-key "W")
(ek-key "v")
(defq ec_steps (list (ek-now)))
(. *edit* :set_cursor 7 0)
(ek-key "w")
(ek-key "v")
(push ec_steps (ek-now))
(ek-key "z")
(assert-list-eq "cut and pasted back is as it was, in place of the word selected, and undone" '("alpha beta\n" "alpha alpha\n" "alpha beta\n") (push ec_steps (ek-now)))

;two cursors: each its own
(ek-text "one two\nred blue" 0 0)
(. (. *edit* :get_buffer) :set_cursors (list (nums 0 0 0 0 0) (nums 0 1 0 1 0)))
(defq ec_each (list (ek-key "W") (ek-now)))
(ek-key "v")
(assert-list-eq "a word for each, gone from each, and each its own back" '("one\fred" " two\n blue\n" "one two\nred blue\n") (push ec_each (ek-now)))
