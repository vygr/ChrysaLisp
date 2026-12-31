(report-header "Edit: every (edit- ) call, find and replace with whole words, regexp, no matches, empty text, several cursors, a focus")

(import "lib/text/document.inc")
(import "lib/text/edit.inc")

(defq *file* "test.txt" *edit* (Document +buffer_flag_syntax))

(defun ee-doc (text)
	; the document holds just the text, the cursor at the top
	(edit-select-all) (edit-delete)
	(edit-set-focus +invalid_focus)
	(edit-insert text)
	(edit-top))

(defun ee-csr (text &rest ops)
	; where the cursor is after the ops
	(ee-doc text)
	(each (# (%0)) ops)
	(list (edit-cx) (edit-cy)))

(defun ee-copy (text &rest ops)
	; what is selected after the ops
	(ee-doc text)
	(each (# (%0)) ops)
	(edit-copy))

(defun ee-text (text &rest ops)
	; all the text after the ops, its blank lines out as (edit-get-text) does
	(ee-doc text)
	(each (# (%0)) ops)
	(edit-select-all)
	(edit-get-text))

; --- where each goes, from the top ---
(defq ee_three "Line 1\nLine 2\nLine 3")
(test-cases
	(ee-csr ee_three (# (edit-down 2)) (const edit-end)) '(6 2)
	(ee-csr ee_three (# (edit-down 2)) (const edit-end) (const edit-home) (# (edit-up 1))) '(0 1)
	(ee-csr ee_three (const edit-bottom)) '(0 3)
	(edit-eof?) :t
	(ee-csr ee_three (# (edit-right 3)) (const edit-left)) '(2 0)
	(edit-eof?) :nil
	(ee-csr "  word" (const edit-ws-right)) '(2 0)
	(ee-csr "  word" (# (edit-right 2)) (const edit-ws-left)) '(0 0)
	(ee-csr "(A) (B)" (# (edit-right 4)) (const edit-bracket-right)) '(6 0)
	(ee-csr "(A) (B)" (# (edit-right 6)) (const edit-bracket-left)) '(4 0))

; --- what each selects ---
(test-cases
	(ee-copy ee_three (# (edit-select-right 2))) "Li"
	(ee-copy ee_three (# (edit-right 3)) (# (edit-select-left 2))) "in"
	(ee-copy ee_three (# (edit-select-down 1))) "Line 1\n"
	(ee-copy ee_three (const edit-bottom) (# (edit-select-up 1))) "Line 3\n"
	(ee-copy ee_three (const edit-select-end)) "Line 1"
	(ee-copy ee_three (const edit-end) (const edit-select-home)) "Line 1"
	(ee-copy ee_three (# (edit-down 1)) (const edit-select-top)) "Line 1\n"
	(ee-copy ee_three (# (edit-down 2)) (const edit-select-bottom)) "Line 3\n"
	(ee-copy "  (bracket) " (const edit-select-ws-right)) "  "
	(ee-copy "  (bracket) " (const edit-end) (const edit-select-ws-left)) " "
	(ee-copy "(bracket)" (const edit-select-bracket-right)) "(bracket"
	(ee-copy "(bracket)" (# (edit-right 8)) (const edit-select-bracket-left)) "(bracket"
	(ee-copy "P1 L1\n\nSEP" (const edit-select-paragraph)) "P1 L1\n"
	(ee-copy "word1 word2" (const edit-select-word)) "word1"
	(ee-copy "(form (block))" (# (edit-right 7)) (const edit-select-block)) "(block)"
	(ee-copy "(form (block))" (# (edit-right 1)) (const edit-select-form)) "form"
	(ee-copy ee_three (const edit-select-line)) "Line 1\n"
	;one found, one more, and the one before
	(ee-copy ee_three (# (edit-find "Line")) (const edit-find-next) (const edit-find-add-next)) "Line\fLine"
	(ee-copy "(A) (B) (C)" (# (edit-find "B")) (const edit-find-next) (const edit-find-prev)) "B"
	;the last alone of every one found
	(ee-copy ee_three (# (edit-find "Line \\d" :x)) (const edit-add-cursors) (const edit-primary)) "Line 3")

; --- what each makes of the text ---
(test-cases
	(ee-text "a" (const edit-select-all) (const edit-indent)) "    a"
	(ee-text "    a" (const edit-outdent)) "a"
	(ee-text "ABC" (const edit-end) (# (edit-backspace 1))) "AB"
	(ee-text "ABC" (# (edit-delete 1))) "BC"
	(ee-text "code" (const edit-comment)) ";; code"
	(ee-text ";; code" (const edit-comment)) "code"
	(ee-text "C\nA\nB\nB" (const edit-select-all) (const edit-sort)) "A\nB\nB\nC"
	(ee-text "A\nB\nB" (const edit-select-all) (const edit-unique)) "A\nB"
	(ee-text "  text  " (const edit-trim)) "  text"
	(ee-text "code" (const edit-select-all) (# (edit-paste (cat (edit-cut) "pasted")))) "code\npasted"
	;at each of several cursors
	(ee-text "P1 L1\n\nSEP\n\nP2 L1" (# (edit-find "P\\d" :x)) (const edit-cursors) (const edit-split)) "P1\nL1\nSEP\nP2\nL1")
(defq ee_wrap (. *edit* :get_wrap_width))
(. *edit* :set_wrap_width 4)
(assert-eq "two paragraphs broken again to the width" "a b\nc\nSEP\ne f\ng"
	(ee-text "a b c\n\nSEP\n\ne f g" (# (edit-find "[ae]" :x)) (const edit-cursors) (const edit-reflow)))
(. *edit* :set_wrap_width ee_wrap)

(assert-eq "the file's name" "test.txt" (edit-get-filename))
(assert-list-eq "a text as parts, lines and form feeds, and one of them" '(("A" "B" "C") "A\nB\nC")
	(list (edit-split-text "A\nB\fC") (edit-join-text '("A" "B" "C"))))

(defun ee-replace (text rep pattern &rest flags)
	; put text in the document, find pattern, put a cursor on each match,
	; replace them, and give the text that results
	(ee-doc text)
	(apply edit-find (cat (list pattern) flags))
	(edit-cursors)
	(edit-replace rep)
	(edit-select-all)
	(edit-get-text))

(defun ee-count (text pattern &rest flags)
	; how many matches a find gives cursors for. There is always one cursor,
	; so count the cursors that have something selected.
	(ee-doc text)
	(apply edit-find (cat (list pattern) flags))
	(edit-cursors)
	(length (filter (lambda ((cx cy ax ay &ignore)) (or (/= cx ax) (/= cy ay)))
			(. *edit* :get_cursors))))

; --- plain find and replace ---
(test-cases
	(ee-replace "cat cats concat cat" "X" "cat") "X Xs conX X"
	(ee-replace "a.b axb" "X" "a.b") "X axb"
	;replace with nothing deletes
	(ee-replace "a-b-c" "" "-") "abc"
	;the replacement can hold the pattern
	(ee-replace "a b" "aa" "a") "aa b")

; --- whole words ---
(test-cases
	(ee-replace "cat cats concat cat" "X" "cat" :w) "X cats concat X"
	(ee-replace "cat\ncats\ncat" "X" "cat" :w) "X\ncats\nX")

; --- regexp, and regexp with whole words ---
(test-cases
	;the word breaks apply to every alternative
	(ee-replace "cat cats dog dogs" "X" "cat|dog" :x :w) "X cats X dogs"
	;capture groups, with and without whole words
	(ee-replace "tom@home ann@work" "$2:$1" "(\\w+)@(\\w+)" :x) "home:tom work:ann")

; --- ignore case ---
(test-cases
	(ee-count "Line line LINE" "LINE" :i) 3)

;ignore case replace, the matches are found in the text as it is
(test-cases
	(ee-replace "Line line LINE" "x" "line" :i) "x x x"
	(ee-replace "Line liner LINE" "x" "line" :i :w) "x liner x")

; --- nothing found leaves the text alone ---
(test-cases
	(ee-replace "some text" "X" "zzz") "some text"
	;an empty pattern finds nothing
	(ee-replace "some text" "X" "") "some text")

; --- an empty document ---
(test-cases
	(ee-replace "" "X" "a") "")

; --- replacing in a selection that has no match in it ---
(ee-doc "alpha beta")
(edit-find "gamma")
(edit-select-all)
(edit-replace "X")
(edit-select-all)
(assert-eq "replace over a selection with no match" "alpha beta" (edit-get-text))

; --- several cursors, one on every match of a find ---
(defun ee-multi (text pattern action &rest flags)
	; put text in the document, put a cursor on each match of pattern, run
	; the action, and give all the text, exactly as it is, less the line
	; end a document always finishes with
	(ee-doc text)
	(apply edit-find (cat (list pattern) flags))
	(edit-cursors)
	(action)
	(edit-select-all)
	(if (ends-with "\n" (defq all (. *edit* :copy))) (most all) all))

;typing, deleting and case changes happen at every cursor
(test-cases
	(ee-multi "a b a" "a" (# (edit-insert "X"))) "X b X"
	;typing replaces the selection, even with nothing
	(ee-multi "a b a" "a" (# (edit-insert ""))) " b "
	(ee-multi "a b a" "a" (const edit-delete)) " b "
	(ee-multi "ab cd ab" "ab" (const edit-upper)) "AB cd AB"
	(ee-multi "AB cd AB" "AB" (const edit-lower)) "ab cd ab"
	;matches that touch each other
	(ee-multi "aaa" "a" (# (edit-insert "bb"))) "bbbbbb"
	;matches on several lines
	(ee-multi "x\nx\nx" "x" (# (edit-insert "yy"))) "yy\nyy\nyy"
	;text with a line break in it, at every cursor
	(ee-multi "a,a" "a" (# (edit-insert "1\n2"))) "1\n2,1\n2"
	(ee-multi "a,a" "," (const edit-break)) "a\na")

;copy_parts gives each selection, in a list
(defq ee_parts (list))
(test-cases
	(ee-multi "ab b cd" "\\w+" (# (setq ee_parts (. *edit* :copy_parts))) :x) "ab b cd"
	ee_parts '("ab" "b" "cd"))

;paste, one part for each cursor
(test-cases
	;when the parts do not match the cursors, each cursor gets them all, as lines
	(ee-multi "a b a" "a" (# (edit-paste "same"))) "same\n b same\n"
	;paste_parts takes a list, so a part can be empty, which deletes
	(ee-multi "a b a" "a" (# (. *edit* :paste_parts (list "" "Z")))) " b Z"
	(ee-multi "a b a" "a" (# (. *edit* :paste_parts (list "" "")))) " b "
	(ee-multi "a b a" "a" (# (. *edit* :paste_parts (list "longer" "x")))) "longer b x")

;moving the cursors, then typing
(test-cases
	(ee-multi "a\nb\nc" "\\w" (# (edit-home) (edit-insert ">")) :x) ">a\n>b\n>c"
	(ee-multi "a\nb\nc" "\\w" (# (edit-end) (edit-insert ";")) :x) "a;\nb;\nc;"
	(ee-multi "ab\ncd" "\\w\\w" (# (edit-left) (edit-insert "<")) :x) "<ab\n<cd"
	(ee-multi "ab\ncd" "\\w\\w" (# (edit-right) (edit-insert ">")) :x) "ab>\ncd>")

;cursors that land on the same place become one
(test-cases
	(ee-multi "a a" "a" (# (edit-home) (edit-insert ">"))) ">a a"
	(ee-multi "a a" "a" (# (edit-end) (edit-insert "<"))) "a a<"
	(ee-multi "a\na" "a" (# (edit-top) (edit-insert "^"))) "^a\na")

; --- a focus: lines 1 to 3 of 5, and it goes with what is put in above it ---
(ee-doc "Line 1\nLine 2\nLine 3\nLine 4\nLine 5")
(. *edit* :set_cursor 0 1 0 4)
(edit-set-focus)
(defun ee-focus ()
	; the first line of the focus and the line after its last
	(defq f (edit-get-focus))
	(list (min (second f) (elem-get f 3)) (max (second f) (elem-get f 3))))
(edit-top)
(edit-find "Line")
(assert-list-eq "a find goes from one to the next in it, and round again" '(1 2 3 1)
	(map (lambda (&ignore) (unless (edit-find-next) (edit-top) (edit-find-next)) (edit-cy)) (str-alloc 4)))
(assert-list-eq "as it is, a line put in above it, and taken out" '((1 4) (2 5) (1 4))
	(list (ee-focus) (progn (edit-top) (edit-insert "NEW\n") (ee-focus)) (progn (edit-top) (edit-delete 4) (ee-focus))))
(edit-find "Line")
(edit-cursors)
(edit-filter-cursors)
(assert-list-eq "of a cursor on each found, those in it are kept" '(1 2 3)
	(map (const second) (. *edit* :get_cursors_sorted)))

;one paragraph of three found, made the focus, and only its words replaced
(ee-doc "Para 1: text word\n\nPara 2: word word\n\nPara 3: word text")
(edit-find "Para 2")
(edit-find-next)
(edit-select-paragraph)
(edit-set-focus)
(edit-find "word")
(edit-cursors)
(edit-filter-cursors)
(edit-replace "WORD")
(edit-select-all)
(assert-eq "replaced in the focus alone" "Para 1: text word\nPara 2: WORD WORD\nPara 3: word text" (edit-get-text))
(edit-set-focus +invalid_focus)
(assert-eq "no focus again" +invalid_focus (edit-get-focus))

; --- edit-print, the selected text, or its arguments ---
(test-cases
	(test-output (cat "(import {lib/text/edit.inc}) (defq *file* {t} *edit* (Document))"
			" (edit-insert {ab}) (edit-select-all) (edit-print) (edit-print {x} 1)"))
		"ab\nx1\n")
