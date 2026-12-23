;the text buffer's selections grown up, down and to either end, brackets,
;the focus, parts pasted one to a cursor, marks gone back to and on to, and
;what the display is given. Each cursor is (cx cy ax ay), the caret first.
;A buffer keeps an empty line after the last of its text
(report-header "Text Buffer: selections, brackets, focus, parts and marks")

(import "lib/text/buffer.inc")

(defun tbs-at (text cx cy &optional ax ay)
	; (tbs-at text cx cy [ax ay]) -> buffer
	(defq b (Buffer +buffer_flag_undo))
	(. b :insert text)
	(. b :set_cursor cx cy (ifn ax cx) (ifn ay cy))
	b)

(defun tbs-does (text cx cy ax ay method)
	; (tbs-does text cx cy ax ay method) -> (cx cy ax ay)
	;where the cursor is after it
	(defq b (tbs-at text cx cy ax ay))
	(. b method)
	(. b :get_cursor))

(defun tbs-text (b)
	; (tbs-text buffer) -> str
	(apply (const cat) (cat (list "") (. b :get_buffer_lines))))

; --- a selection grown: the caret goes, the anchor stays ---

(defq tbs_three "abcdef\nxy\nmnopqr")
(test-cases
	(tbs-does tbs_three 4 2 4 2 :up_select) '(2 1 4 2)
	(tbs-does tbs_three 1 2 3 2 :up_select) '(1 1 3 2)
	(tbs-does tbs_three 3 0 5 0 :up_select) '(0 0 5 0)
	(tbs-does tbs_three 1 0 1 0 :down_select) '(1 1 1 0)
	(tbs-does tbs_three 5 0 2 0 :down_select) '(2 1 2 0)
	(tbs-does tbs_three 1 2 0 2 :down_select) '(0 3 0 2)
	(tbs-does tbs_three 0 3 0 2 :down_select) '(0 3 0 2)
	(tbs-does tbs_three 1 1 2 1 :top_select) '(0 0 2 1)
	(tbs-does tbs_three 1 1 0 1 :bottom_select) '(0 3 0 1))

;a line shorter than the column: the column is kept for the next that is not
(defq tbs_b (tbs-at tbs_three 5 0))
(. (. tbs_b :down_select) :down_select)
(assert-list-eq "down past a short line, the column again" '(5 2 5 0) (. tbs_b :get_cursor))
(. (. tbs_b :up_select) :up_select)
(assert-list-eq "and up again, nothing selected" '(5 0 5 0) (. tbs_b :get_cursor))

; --- what is in what ---

(test-cases
	(csr-within (nums 0 0 5 2) (nums 1 1 2 1)) :t
	(csr-within (nums 5 2 0 0) (nums 2 1 1 1)) :t
	(csr-within (nums 1 1 4 1) (nums 1 1 4 1)) :t
	(csr-within (nums 1 1 4 1) (nums 0 1 4 1)) :nil
	(csr-within (nums 1 1 4 1) (nums 1 1 5 1)) :nil
	(csr-within (nums 1 1 4 1) (nums 1 0 2 1)) :nil
	(csr-within (nums 1 1 4 1) (nums 2 1 2 2)) :nil
	(blank-line? "\n") :t
	(blank-line? " \t \n") :t
	(blank-line? "") :t
	(blank-line? " x\n") :nil)

; --- the focus: only what is in it is kept ---

(defq tbs_b (tbs-at tbs_three 0 0) tbs_all (list (nums 1 0 1 0) (nums 1 1 1 1) (nums 1 2 1 2)))
(assert-list-eq "no focus, all are kept" tbs_all (. tbs_b :filter_cursors tbs_all))
(defq tbs_none (. tbs_b :get_focus))
(. tbs_b :set_focus (nums 0 1 2 1))
(assert-true "it is set" (nql (str tbs_none) (str (. tbs_b :get_focus))))
(assert-list-eq "only the one in it" '((1 1 1 1)) (. tbs_b :filter_cursors tbs_all))
(. tbs_b :set_cursor 6 2 0 2)
(. tbs_b :set_focus)
(assert-list-eq "with none given, what is selected" '((1 2 1 2)) (. tbs_b :filter_cursors tbs_all))
(. tbs_b :set_focus +invalid_focus)
(assert-list-eq "and none again" tbs_all (. tbs_b :filter_cursors tbs_all))

; --- what is selected, and if it has been changed ---

(test-cases
	(. (tbs-at tbs_three 1 0 4 0) :get_primary_text) "bcd"
	(. (tbs-at tbs_three 4 0 1 0) :get_primary_text) "bcd"
	(. (tbs-at tbs_three 3 0 2 2) :get_primary_text) "def"
	(if (. (tbs-at tbs_three 0 0) :get_modified) :t) :t
	(if (. (Buffer) :get_modified) :t) :nil
	(if (. (Buffer) :get_syntax_engine) :t) :t)

; --- parts, one to a cursor, an empty one only takes away ---

(defq tbs_b (tbs-at "one two\nthree" 0 0 3 0))
(. tbs_b :add_cursor 0 1 5 1)
(assert-list-eq "what each has selected" '("one" "three") (. tbs_b :copy_parts))
(. tbs_b :paste_parts '("" "3"))
(assert-eq "each has its own" " two\n3\n\n" (tbs-text tbs_b))
(. tbs_b :undo)
(assert-eq "and in one undo they are back" "one two\nthree\n\n" (tbs-text tbs_b))

; --- brackets, out one at a time, and none is no move ---

(defun tbs-bracket (cx method)
	; (tbs-bracket cx method) -> cx
	(defq b (Buffer +buffer_flag_syntax))
	(. b :insert "a (b (c d) e) f")
	(. b :set_cursor cx 0 cx 0)
	(. b method)
	(first (. b :get_cursor)))
(test-cases
	(tbs-bracket 7 :left_bracket) 5
	(tbs-bracket 4 :left_bracket) 2
	(tbs-bracket 7 :right_bracket) 9
	(tbs-bracket 11 :right_bracket) 12
	(tbs-bracket 1 :left_bracket) 1
	(tbs-bracket 14 :right_bracket) 14)

; --- marks: back to one, and on again as far as one ---

(defq tbs_b (Buffer +buffer_flag_undo) tbs_marks (list))
(each (lambda (text) (. tbs_b :insert text) (push tbs_marks (. tbs_b :get_mark))) '("a" "b" "c"))
(assert-true "each change has a mark after the last" (< (first tbs_marks) (second tbs_marks) (third tbs_marks)))
(. tbs_b :rewind)
(assert-eq "all the way back" "\n\n" (tbs-text tbs_b))
(. tbs_b :forwardwind (second tbs_marks))
(assert-eq "on as far as the second" "ab\n\n" (tbs-text tbs_b))
(. tbs_b :forwardwind)
(assert-eq "and to the end" "abc\n\n" (tbs-text tbs_b))
(. tbs_b :rewind (first tbs_marks))
(assert-eq "back to after the first" "a\n\n" (tbs-text tbs_b))

; --- the display: the lines, how far they are scrolled, and the caret ---

(defclass Tbs-vdu () :nil
	(defmethod :load (lines &rest where)
		(def this :told where :many (length lines))
		this))
(defq tbs_vdu (Tbs-vdu))
(. (tbs-at tbs_three 1 2 4 2) :vdu_load tbs_vdu 7 8)
(assert-list-eq "vdu_load: scrolled to, and the caret" '(7 8 1 2) (get :told tbs_vdu))
(assert-eq "vdu_load: every line" 4 (get :many tbs_vdu))
