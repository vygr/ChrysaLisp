(report-header "Text Buffer: empty, the ends, joins, selections, several cursors, find, brackets, undo, parts, marks, load and save")

(import "lib/text/buffer.inc")
(import "lib/text/document.inc")

;a buffer always ends with one empty line, the end of file line, so the
;text "ab" is held as "ab\n" and "\n"

(defun be-new (&optional text flags)
	; a buffer holding text, the cursor left at the end of it
	(defq b (Buffer flags))
	(if text (. b :insert text))
	b)

(defun be-text (b)
	(apply (const cat) (. b :get_buffer_lines)))

(defun be-csr (b)
	(slice (. b :get_cursor) 0 4))

(defun be-csrs (b)
	(map (# (slice %0 0 4)) (. b :get_cursors_sorted)))

(defun be-run (b ops)
	; do each op, a method name, or a list of a method and its arguments
	(each (# (if (list? %0) (apply . (cat (list b) %0)) (. b %0))) ops)
	(list (be-text b) (be-csr b)))

(defun be-at (text cx cy &rest ops)
	; a buffer of text, the cursor put at cx cy, the ops done, gives (text cursor)
	(defq b (be-new text))
	(. b :set_cursor cx cy)
	(be-run b ops))

(defun be-sel (text cx cy ax ay &rest ops)
	; as be-at, with a selection, from the anchor ax ay to the cursor cx cy
	(defq b (be-new text))
	(. b :set_cursor cx cy ax ay)
	(be-run b ops))

; --- an empty buffer ---
(test-cases
	(be-text (be-new)) "\n"
	(be-text (be-new "")) "\n"
	(. (be-new) :get_size) '(0 0)
	(. (be-new) :copy) "")

;nothing moves the cursor, or changes the text
(assert-list-eq "what an empty buffer is changed by, or its cursor moved by" '()
	(filter (# (nql (str (be-at "" 0 0 %0)) (str '("\n" (0 0 0 0)))))
		'(:left :right :up :down :bottom :backspace :delete)))

; --- what text a buffer holds ---
(test-cases
	;a final line end makes no difference
	(be-text (be-new "a\n")) "a\n\n"
	(be-text (be-new "\n")) "\n\n"
	(be-csr (be-new "ab\ncd")) '(2 1 2 1)
	(be-csr (be-new "ab\ncd\n")) '(0 2 0 2)
	;a line is given with its line end
	(. (be-new "ab\ncd") :get_text_line 2) "\n")

; --- moving at the ends ---
(test-cases
	;at the start, left, up and backspace do nothing
	(be-at "ab\ncd" 0 0 :backspace) '("ab\ncd\n\n" (0 0 0 0))
	;left and right wrap from line to line
	(be-at "ab\ncd" 2 0 :right) '("ab\ncd\n\n" (0 1 0 1))
	(be-at "ab\ncd" 0 1 :left) '("ab\ncd\n\n" (2 0 2 0))
	;past the last text line is the end of file line
	(be-at "ab\ncd" 2 1 :right) '("ab\ncd\n\n" (0 2 0 2))
	(be-at "ab\ncd" 2 1 :down) '("ab\ncd\n\n" (0 2 0 2))
	;up and down onto a shorter line clip to its end
	(be-at "abc\nd" 3 0 :down) '("abc\nd\n\n" (1 1 1 1))
	(be-at "a\nbcd" 3 1 :up) '("a\nbcd\n\n" (1 0 1 0))
	;to the ends of the line, and of the text
	(be-at "ab\ncd" 1 1 :home) '("ab\ncd\n\n" (0 1 0 1))
	(be-at "ab\ncd" 1 0 :end) '("ab\ncd\n\n" (2 0 2 0))
	(be-at "ab\ncd" 1 1 :top) '("ab\ncd\n\n" (0 0 0 0))
	(be-at "ab\ncd" 1 0 :bottom) '("ab\ncd\n\n" (0 2 0 2))
	;over what is white space, to where it ends and to where it begins
	(be-at "  ABC  " 0 0 :right_white_space) '("  ABC  \n\n" (2 0 2 0))
	(be-at "  ABC  " 7 0 :left_white_space) '("  ABC  \n\n" (5 0 5 0)))

; --- deleting at a line end joins the lines, but the last line end stays ---
(test-cases
	(be-at "ab\ncd" 0 1 :backspace) '("abcd\n\n" (2 0 2 0))
	(be-at "ab\ncd" 2 0 :delete) '("abcd\n\n" (2 0 2 0))
	(be-at "ab\ncd" 2 1 :delete) '("ab\ncd\n\n" (2 1 2 1)))

; --- inserting ---
(test-cases
	(be-at "ab" 1 0 '(:insert "")) '("ab\n\n" (1 0 1 0))
	;a line end splits the line
	(be-at "ab" 1 0 '(:insert "\n\n")) '("a\n\nb\n\n" (0 2 0 2))
	(be-at "ab" 1 0 '(:insert "X\nY")) '("aX\nYb\n\n" (1 1 1 1)))

; --- selections, the anchor can be either side of the cursor ---
(test-cases
	(be-sel "abcd" 1 0 3 0 :backspace) '("ad\n\n" (1 0 1 0))
	;typing replaces the selection
	(be-sel "abcd" 1 0 3 0 '(:insert "X")) '("aXd\n\n" (2 0 2 0))
	(be-sel "ab\ncd" 1 0 1 1 '(:insert "X")) '("aXd\n\n" (2 0 2 0))
	;over several lines
	(be-sel "ab\ncd\nef" 1 0 1 2 :delete) '("af\n\n" (1 0 1 0))
	;all the text, which leaves one blank line, and all the lines, which leaves none
	(be-sel "ab\ncd\nef" 0 0 2 2 :delete) '("\n\n" (0 0 0 0))
	(be-sel "ab\ncd\nef" 0 0 0 3 :delete) '("\n" (0 0 0 0))
	;left and right drop the selection, at its start and its end
	(be-sel "abcd" 1 0 3 0 :left) '("abcd\n\n" (1 0 1 0))
	(be-sel "abcd" 3 0 1 0 :right) '("abcd\n\n" (3 0 3 0)))

; --- copy ---
(defun be-copy (text cx cy ax ay)
	(defq b (be-new text))
	(. b :set_cursor cx cy ax ay)
	(. b :copy))

(test-cases
	(be-copy "abcd" 3 0 1 0) "bc"
	(be-copy "ab\ncd" 1 0 1 1) "b\nc"
	(be-copy "ab\ncd" 0 0 0 2) "ab\ncd\n"
	(be-copy "abcd" 2 0 2 0) ""
	(. (be-new "ab\ncd") :icopy 1 1 1 0) "b\nc"
	(. (be-new "ab\ncd") :icopy 0 0 0 0) "")

; --- a cursor is clipped to the text ---
(test-cases
	(slice (. (be-new "ab\ncd") :clip_cursor 99 99) 0 4) '(0 2 0 2)
	(slice (. (be-new "ab\ncd") :clip_cursor -5 -5) 0 4) '(0 0 0 0)
	(slice (. (be-new "ab\ncd") :clip_cursor 1 1 99 99) 0 4) '(1 1 0 2))

; --- several cursors ---
(defun be-multi (text csrs &rest ops)
	; a buffer of text with a cursor for each of csrs, the ops done, gives (text cursors)
	(defq b (be-new text))
	(apply . (cat (list b :set_cursor) (first csrs)))
	(each! (# (apply . (cat (list b :add_cursor) %0))) (list csrs) 1 -1)
	(each (# (if (list? %0) (apply . (cat (list b) %0)) (. b %0))) ops)
	(list (be-text b) (be-csrs b)))

(test-cases
	;what is put in moves the cursors after it on the line
	(be-multi "ABC" '((3 0) (0 0)) '(:insert "!")) '("!ABC!\n\n" ((1 0 1 0) (5 0 5 0)))
	;a part to each cursor
	(be-multi "A\nB" '((1 0) (1 1)) '(:paste "1\f2")) '("A1\nB2\n\n" ((2 0 2 0) (2 1 2 1)))
	;a cursor added where one already is, is not added
	(be-multi "abc" '((1 0) (2 0) (1 0))) '("abc\n\n" ((1 0 1 0) (2 0 2 0)))
	;selections that overlap become one, ones that only touch stay two
	(be-multi "abcdef" '((0 0 3 0) (2 0 5 0))) '("abcdef\n\n" ((0 0 5 0)))
	(be-multi "abcdef" '((0 0 2 0) (2 0 4 0))) '("abcdef\n\n" ((0 0 2 0) (2 0 4 0)))
	;cursors that move to the same place become one
	(be-multi "abcdef" '((0 0 2 0) (3 0 5 0)) :home) '("abcdef\n\n" ((0 0 0 0)))
	;edits on different lines
	(be-multi "ab\ncd" '((1 0) (1 1)) '(:insert "\n")) '("a\nb\nc\nd\n\n" ((0 1 0 1) (0 3 0 3)))
	(be-multi "ab\ncd" '((1 0) (1 1)) :backspace) '("b\nd\n\n" ((0 0 0 0) (0 1 0 1)))
	;a join moves the cursor on the joined line
	(be-multi "ab\ncd" '((0 0) (0 1)) :backspace) '("abcd\n\n" ((0 0 0 0) (2 0 2 0)))
	(be-multi "ab\ncd" '((2 0) (2 1)) :delete) '("abcd\n\n" ((2 0 2 0) (4 0 4 0))))

;the one cursor left is the last, and with none it is at the top
(assert-list-eq "the primary cursor of three" '(1 2 1 2)
	(be-csr (. (. (. (be-new "A\nB\nC") :add_cursor 0 0) :add_cursor 0 1) :primary_cursor)))
(def (defq be_b (be-new "A")) :cursors '() :tcursors '())
(. be_b :primary_cursor)
(assert-list-eq "and of none" '(0 0 0 0) (be-csr be_b))

;from the first line of a selection to the last
(defq be_b (be-new "ABC\nDEF"))
(. be_b :set_cursor 0 1 2 1)
(. be_b :add_cursor 0 0 2 0)
(assert-list-eq "the extent of two selections" '(0 0 0 2) (. be_b :get_cursors_extent))
(. be_b :set_cursor 1 0 2 0)
(. be_b :floor_selection)
(assert-list-eq "a selection made of whole lines" '((0 1 0 0)) (be-csrs be_b))

;how far from the start of the text, and from the end, the line ends counted
(defq be_b (be-new "012\n456\n89"))
(assert-list-eq "at the start, inside, past the end" '((0 12) (6 6) (12 0))
	(map (# (list (. be_b :sof %0) (. be_b :eof %0))) (list (nums 0 0) (nums 2 1) (nums 1 3))))

; --- undo and redo, on a buffer made with +buffer_flag_undo ---
(defun be-undo (text &rest ops)
	(defq b (be-new text +buffer_flag_undo))
	(be-run b ops))

(test-cases
	(be-undo "ab" '(:insert "c") :undo :undo :redo :redo) '("abc\n\n" (3 0 3 0))
	;more undo or redo than there is does nothing more
	(first (be-undo "ab" :redo)) "ab\n\n"
	(first (be-undo "" :undo :redo)) "\n"
	;a new edit after an undo drops what could have been redone
	(first (be-undo "ab" '(:insert "c") :undo '(:insert "d") :redo)) "abd\n\n"
	(first (be-undo "ab\ncd" :backspace :backspace :backspace :undo :undo :undo)) "ab\ncd\n\n"
	;the cursor and its selection come back too
	(be-undo "ab\ncd" '(:set_cursor 0 1) :backspace :undo) '("ab\ncd\n\n" (0 1 0 1))
	(be-undo "abc" '(:set_cursor 0 0 3 0) :cut :undo) '("abc\n\n" (0 0 3 0))
	;rewind undoes everything, and it can all be redone
	(first (be-undo "ab" '(:insert "cd") :rewind :redo :redo)) "abcd\n\n"
	;after clear_undo there is nothing to undo
	(first (be-undo "ab" :clear_undo :undo)) "ab\n\n")

;several edits in one undoable are one step
(defq be_b (be-new "ab" +buffer_flag_undo))
(assert-eq "the first mark" 1 (. be_b :next_mark))
(undoable be_b (. be_b :insert "cd") (. be_b :insert "ef"))
(. be_b :undo)
(assert-eq "undoable group, undone as one" "ab\n\n" (be-text be_b))

;an edit at several cursors is one step, and the cursors come back
(defq be_b (be-new "a b a" +buffer_flag_undo))
(. be_b :set_cursor 0 0 1 0)
(. be_b :add_cursor 4 0 5 0)
(. be_b :insert "X")
(. be_b :undo)
(assert-list-eq "multi cursor undo cursors" '((0 0 1 0) (4 0 5 0)) (be-csrs be_b))
(. be_b :redo)
(assert-eq "multi cursor redo" "X b X\n\n" (be-text be_b))

;a buffer without the undo flag keeps no history
(defq be_b (be-new "ab"))
(. be_b :insert "c")
(. be_b :undo)
(assert-eq "no undo flag, undo does nothing" "abc\n\n" (be-text be_b))

; --- load and save, through a stream ---
(defun be-load (text)
	(defq b (Buffer))
	(. b :stream_load (string-stream text))
	b)

(defun be-save (b)
	(defq s (memory-stream))
	(. b :stream_save s)
	(stream-seek s 0 +from_start)
	(ifn (read-blk s 10000) ""))

(test-cases
	(be-text (be-load "")) "\n"
	(be-text (be-load "a\n\nb\n")) "a\n\nb\n\n"
	;a saved file ends with one line end, whether what was loaded did or not
	(be-save (be-load "a")) "a\n"
	(be-save (be-load "a\n\nb\n")) "a\n\nb\n"
	(be-save (be-new "typed")) "typed\n"
	;carriage returns are dropped on load
	(be-text (be-load "a\r\nb\r\n")) "a\nb\n\n"
	(second (. (be-load "abc\nde") :get_size)) 2)

(defq be_b (Buffer))
(. be_b :stream_load_hex (string-stream "File Content") 8)
(assert-true "eight bytes to a line, as hex" (found? (first (. be_b :get_buffer_lines)) "46 69 6C 65 20 43 6F 6E"))

; --- find ---
(defun be-found (text pattern)
	; the spans found on each line
	(defq b (be-load text))
	(. b :find pattern :nil :nil :nil)
	(map (# (if %0 (map (const first) %0) '())) (. b :get_buffer_found)))

(defun be-next (text pattern cx &rest ops)
	(defq b (be-load text))
	(. b :find pattern :nil :nil :nil)
	(. b :set_cursor cx 0)
	(each (# (. b %0)) ops)
	(be-csr b))

(test-cases
	(be-found "one two\nthree" "t") '(((4 5)) ((0 1)) ())
	(be-found "one two\nthree" "zz") '(() () ())
	;find_next selects the next match, and stays on the last one
	(be-next "aXa" "a" 0 :find_next :find_next :find_next) '(3 0 2 0)
	;with nothing before, or nothing found, the cursor stays
	(be-next "aXa" "a" 0 :find_prev) '(0 0 0 0)
	(be-next "aXa" "zz" 1 :find_next) '(1 0 1 0))

(defun be-finds (text &rest args)
	; the spans found on each line, by all of the options of :find
	(defq b (be-new text))
	(ifn (apply . (cat (list b :find) args)) :none
		(map (# (map (const first) (ifn %0 '()))) (. b :get_buffer_found))))

(test-cases
	;every option at once, and each of the three seen to matter
	(be-finds "run RUNNING xrun_ rUn" "r(u)n" :t :t :t) '(((0 3) (18 21)) ())
	(be-finds "run RUNNING xrun_ rUn" "r(u)n" :nil :t :t) '(((0 3) (4 7) (13 16) (18 21)) ())
	(be-finds "run RUNNING xrun_ rUn" "r(u)n" :t :t :nil) '(((0 3)) ())
	(be-finds "run RUNNING xrun_ rUn" "r(u)n" :t :nil :t) :none
	;an empty pattern, plain, finds nothing
	(be-finds "Sample" "" :nil :nil :nil) :none)

;what was found is kept, but not over a change of the options
(defq be_b (be-new "Test test TEST"))
(. be_b :find "test" :nil :nil :nil)
(. be_b :find "test" :nil :nil :t)
(assert-eq "found again as the options change" 3 (length (first (. be_b :get_buffer_found))))
(assert-list-eq "the last find" '("test" :nil :nil :t) (. be_b :get_last_find))

;a cursor to each of what is found, and added again they are the same
(defq be_b (be-new "Hello World\nHello Lisp") be_found (. be_b :find "Hello" :nil :nil :nil))
(. be_b :set_found_cursors be_found)
(. be_b :add_found_cursors be_found)
(assert-list-eq "a selection of each found" '((5 0 0 0) (5 1 0 1)) (be-csrs be_b))

;from one to the next, back, which leaves the caret at the start, and one more
(defq be_b (be-new "ABC ABC ABC"))
(. be_b :find "ABC" :nil :nil :nil)
(. be_b :set_cursor 0 0)
(defun be-goes (&rest ops) (each (# (. be_b %0)) ops) (be-csrs be_b))
(assert-list-eq "next, next, right and back, back, one more" '(((3 0 0 0)) ((7 0 4 0)) ((4 0 7 0)) ((0 0 3 0)) ((0 0 3 0) (7 0 4 0)))
	(list (be-goes :find_next) (be-goes :find_next) (be-goes :right :find_prev) (be-goes :find_prev) (be-goes :find_add_next)))

;every one of them copied, changed and pasted, in a document
(defq be_b (Document))
(. be_b :insert "a b a c a")
(. be_b :find "a" :nil :nil :nil)
(. be_b :set_cursor 0 0)
(be-goes :find_next :find_add_next :find_add_next)
(assert-eq "what is copied, a form feed between" "a\fa\fa" (. be_b :copy))
(. be_b :paste "X\fY\fZ")
(be-goes :select_word)
(assert-eq "and of the words pasted there" "X\fY\fZ" (. be_b :copy))

(defun tbs-at (text cx cy &optional ax ay)
	; (tbs-at text cx cy [ax ay]) -> buffer
	(defq b (Buffer +buffer_flag_undo))
	(. b :insert text)
	(. b :set_cursor cx cy (ifn ax cx) (ifn ay cy))
	b)
(defun tbs-does (text cx cy ax ay method)
	; (tbs-does text cx cy ax ay method) -> (cx cy ax ay)
	;where the cursor is after it
	(second (be-sel text cx cy ax ay method)))

; --- a selection grown: the caret goes, the anchor stays ---

(defq tbs_three "abcdef\nxy\nmnopqr")
(test-cases
	(tbs-does tbs_three 4 2 4 2 :up_select) '(2 1 4 2)
	(tbs-does tbs_three 1 2 3 2 :up_select) '(1 1 3 2)
	(tbs-does tbs_three 3 0 5 0 :up_select) '(0 0 5 0)
	(tbs-does tbs_three 1 0 1 0 :down_select) '(1 1 1 0)
	(tbs-does tbs_three 1 2 0 2 :down_select) '(0 3 0 2)
	(tbs-does tbs_three 0 3 0 2 :down_select) '(0 3 0 2)
	(tbs-does tbs_three 1 1 2 1 :top_select) '(0 0 2 1)
	(tbs-does tbs_three 1 1 0 1 :bottom_select) '(0 3 0 1)
	(tbs-does tbs_three 0 1 0 1 :right_select) '(1 1 0 1)
	(tbs-does tbs_three 1 1 1 1 :left_select) '(0 1 1 1)
	(tbs-does tbs_three 1 0 1 0 :end_select) '(6 0 1 0)
	(tbs-does tbs_three 1 0 1 0 :home_select) '(0 0 1 0)
	(tbs-does "  ABC  " 0 0 0 0 :right_white_space_select) '(2 0 0 0)
	(tbs-does "  ABC  " 7 0 7 0 :left_white_space_select) '(5 0 7 0))

;a line shorter than the column: the column is kept for the next that is not
(defq tbs_b (tbs-at tbs_three 5 0))
(. (. tbs_b :down_select) :down_select)
(assert-list-eq "down past a short line, the column again" '(5 2 5 0) (. tbs_b :get_cursor))
(. (. tbs_b :up_select) :up_select)
(assert-list-eq "and up again, nothing selected" '(5 0 5 0) (. tbs_b :get_cursor))

; --- what is in what ---

(test-cases
	(csr-within (nums 5 2 0 0) (nums 2 1 1 1)) :t
	(csr-within (nums 1 1 4 1) (nums 1 1 4 1)) :t
	(csr-within (nums 1 1 4 1) (nums 0 1 4 1)) :nil
	(csr-within (nums 1 1 4 1) (nums 1 1 5 1)) :nil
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
	(. (tbs-at tbs_three 3 0 2 2) :get_primary_text) "def"
	(if (. (tbs-at tbs_three 0 0) :get_modified) :t) :t
	(if (. (Buffer) :get_modified) :t) :nil
	(if (. (Buffer) :get_syntax_engine) :t) :t)

; --- parts, one to a cursor, an empty one only takes away ---

(defq tbs_b (tbs-at "one two\nthree" 0 0 3 0))
(. tbs_b :add_cursor 0 1 5 1)
(assert-list-eq "what each has selected" '("one" "three") (. tbs_b :copy_parts))
(. tbs_b :paste_parts '("" "3"))
(assert-eq "each has its own" " two\n3\n\n" (be-text tbs_b))
(. tbs_b :undo)
(assert-eq "and in one undo they are back" "one two\nthree\n\n" (be-text tbs_b))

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
	(tbs-bracket 7 :right_bracket) 9
	(tbs-bracket 11 :right_bracket) 12
	(tbs-bracket 1 :left_bracket) 1
	(tbs-bracket 14 :right_bracket) 14)

(assert-list-eq "selected to the bracket at the other end" '((9 0 5 0) (5 0 9 0))
	(map (lambda (cx method)
			(defq b (Buffer +buffer_flag_syntax))
			(. b :insert "a (b (c d) e) f")
			(. b :set_cursor cx 0)
			(. b method)
			(. b :get_cursor)) '(5 9) '(:right_bracket_select :left_bracket_select)))

; --- marks: back to one, and on again as far as one ---

(defq tbs_b (Buffer +buffer_flag_undo) tbs_marks (list))
(each (lambda (text) (. tbs_b :insert text) (push tbs_marks (. tbs_b :get_mark))) '("a" "b" "c"))
(assert-true "each change has a mark after the last" (< (first tbs_marks) (second tbs_marks) (third tbs_marks)))
(. tbs_b :rewind)
(assert-eq "all the way back" "\n\n" (be-text tbs_b))
(. tbs_b :forwardwind (second tbs_marks))
(assert-eq "on as far as the second" "ab\n\n" (be-text tbs_b))
(. tbs_b :forwardwind)
(assert-eq "and to the end" "abc\n\n" (be-text tbs_b))
(. tbs_b :rewind (first tbs_marks))
(assert-eq "back to after the first" "a\n\n" (be-text tbs_b))

; --- the display: the lines, how far they are scrolled, and the caret ---

(defclass Tbs-vdu () :nil
	(defmethod :load (lines &rest where)
		(def this :told where :many (length lines))
		this))
(defq tbs_vdu (Tbs-vdu))
(. (tbs-at tbs_three 1 2 4 2) :vdu_load tbs_vdu 7 8)
(assert-list-eq "vdu_load: scrolled to, and the caret" '(7 8 1 2) (get :told tbs_vdu))
(assert-eq "vdu_load: every line" 4 (get :many tbs_vdu))
