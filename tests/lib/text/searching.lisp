(report-header "Searching: lines at once, a query of the find options, replacements, and edits for a buffer")

(import "lib/text/searching.inc")

;each line's own matches, places counted from its own start
(assert-list-eq "lines at once, some with none" '((((0 1)) ((2 3))) () (((1 2))))
	(matches-lines '("a1a" "xyz" "bab") "a"))
(assert-list-eq "a group's place after the whole's" '((((1 4) (2 3))))
	(matches-lines '("(<k>)") "<(\\w)>"))
(assert-list-eq "no lines" '() (matches-lines '() "a"))

;a dot is itself to found? and substr, anything to match? and matches
(assert-list-eq "text as it is, and a pattern" '(:nil :t) (list (found? "abc" "a.c") (match? "abc" "a.c")))
(assert-list-eq "each place of it, none over another" '(((0 2)) ((2 4))) (substr "aaaaa" "aa"))

;a text of many lines searched as one finds the lines each finds alone:
;an anchor, a ., a class that takes a line feed, a match of nothing, a
;word's edge, and what every match holds in a line that does not match
(defq lm_lines '("" "a b" "ab c" "" " foo.bar" "foo x" "bar foo" "-- x --" "aXb" "foobar" "")
	lm_text (join lm_lines "\n"))
(defun lm-same (pattern whole_words regexp)
	(bind '(alone &ignore) (query pattern whole_words regexp :nil))
	(bind '(many &ignore) (query pattern whole_words regexp :nil :t))
	(eql (str (filter (# (match? %0 alone)) lm_lines))
		(str (map (lambda ((s e)) (slice lm_text s e)) (partition (lines-matching lm_text many) 2)))))
(assert-list-eq "lines of a text, as each alone" '()
	(filter (# (not (lm-same %0 :nil :t))) '("^a" "a|^foo" "b$" "^$" "" "x*" "a.*b" "[^a]+" "\\W" "^[^a]*$"
		"a\\nb" "(foo).(bar)" "foo.+r" "!foo!" "[a\n]")))
(assert-list-eq "whole words, and text as it is" '(:t :t :t)
	(list (lm-same "foo" :t :nil) (lm-same "." :nil :nil) (lm-same "\n" :nil :nil)))

;the lines of a stream, a size that ends in one, at the end of one, and
;past the last, an empty line at the end kept
(assert-list-eq "whole lines, some at a time" '(("ab\n" "c") ("ab" "\nc") ("ab\n\nc") ("a\n"))
	(map (lambda ((text size))
			(defq in (string-stream (cat text)) out (list))
			(while (defq some_lines (read-lines in size)) (push out some_lines))
			out)
		'(("ab\n\nc\n" 3) ("ab\n\nc" 1) ("ab\n\nc" 100) ("a\n\n" 100))))

;a replacement is compiled the once, and is good for any text
(defq sg_swap (replace-compile "$2=$1"))
(assert-eq "the same str, the same thing made" sg_swap (replace-compile "$2=$1"))
(assert-list-eq "groups the other way round, in two texts" '("b=a" "2=1, 4=3")
	(list (replace-regex "a:b" "(\\w+):(\\w+)" sg_swap) (replace-regex "1:2, 3:4" "(\\w+):(\\w+)" sg_swap)))
(assert-eq "$0 is all that matched" "[a]b[a]" (replace-str "aba" "a" "[$0]"))
(assert-eq "a group twice" "abab" (replace-regex "ab" "(ab)" "$1$1"))
(assert-eq "a group the pattern does not have is nothing" "<>" (replace-regex "x" "(x)" "<$7>"))
(assert-eq "a group that took no part is nothing" "<><b>" (replace-regex "ab" "a|(b)" "<$1>"))
(assert-eq "a $ that is no group is itself" "$x5$x" (replace-str "a5a" "a" "$x"))
(assert-eq "taken out, by nothing" "bb" (replace-str "abab" "a" ""))

;an empty match is replaced too, at each place there is one, the end included
(test-cases
	(replace-regex "abc" "$" "<") "abc<"
	(replace-regex "" "$" "<") "<"
	(replace-regex "abc  " "\\s*$" "") "abc"
	(replace-regex "abc" "x*" "-") "-a-b-c-"
	(replace-regex "aaa" "a*" "-") "-"
	(replace-regex "abc" "^" ">") ">abc"
	(replace-regex "aaa" "a+" "b") "b"
	(replace-regex "abc" "x" "y") "abc"
	;a $ not followed by a group number is itself, groups go by where they open
	(replace-regex "price 10" "(\\d+)" "$$1") "price $10"
	(replace-regex "abcde" "a(b(c)d)e" "$2-$1-$0") "c-bcd-abcde")

;with nothing to look in, or for
(test-cases
	(replace-str "abc" "" "x") "abc"
	(replace-matches "abc" (list) "x") "abc"
	(replace-str-edits "" "a" "b") '()
	(found? "" "") :nil
	(substr "abc" "") '()
	(substr "abc" "abc") '(((0 3)))
	(substr "abc" "abcd") '()
	(found? "abc" "c") :t
	(replace-str "aaa" "aa" "b") "ba")

; --- query, a search built from the find options ---
(defun re-find (text pattern whole_words regexp)
	; the spans a query finds
	(bind '(meta &ignore) (query pattern whole_words regexp :nil))
	(map (const first) (matches text meta)))

(defun re-swap (text pattern rep whole_words regexp)
	(bind '(meta &ignore) (query pattern whole_words regexp :nil))
	(replace-matches text (matches text meta) rep))

;whole words, a plain pattern
(test-cases
	(re-find "the foxes jump" "fox" :t :nil) '()
	(re-find "firefox jumps" "fox" :t :nil) '()
	(re-find "fox,fox;fox" "fox" :t :nil) '((0 3) (4 7) (8 11))
	;a digit or underscore is part of a word
	(re-find "a fox_b" "fox" :t :nil) '()
	;regexp characters in a plain pattern are just text
	(re-find "axb" "a.b" :t :nil) '()
	(re-find "c++ rocks" "c++" :t :nil) '((0 3))
	;a pattern can be several words
	(re-find "foo bar" "o b" :t :nil) '()
	(re-swap "cat concat cat" "cat" "X" :t :nil) "X concat X")

;whole words, a regexp pattern, the word breaks apply to every alternative
(test-cases
	(re-find "the cat and dog" "cat|dog" :t :t) '((4 7) (12 15))
	(re-find "the cats and dogs" "cat|dog" :t :t) '()
	(re-find "concat dogma" "cat|dog" :t :t) '()
	;capture groups keep their numbers
	(re-swap "a cat or dog" "(c)at|(d)og" "[$0:$1$2]" :t :t) "a [cat:c] or [dog:d]"
	(re-swap "a cat or dogs" "(c)at|(d)og" "[$0:$1$2]" :t :t) "a [cat:c] or dogs"
	(re-swap "a cat or dogs" "(c)at|(d)og" "[$0:$1$2]" :nil :t) "a [cat:c] or [dog:d]s")

;an empty pattern stays empty, whole words or not, and ignore case lowers the pattern
(test-cases
	(second (query "" :t :nil :nil)) ""
	(second (query "" :t :t :nil)) ""
	(second (query "FOX" :nil :nil :t)) "fox"
	(re-find "The FOX" "fox" :t :nil) '()
	;plain text that is empty is never found, its meta there and finding nothing
	(nil? (first (query "" :nil :nil :nil))) :nil
	(re-find "abc" "" :nil :nil) '()
	(match? "abc" (first (query "" :nil :nil :nil))) :nil
	(matches-lines '("ab" "") (first (query "" :nil :nil :nil))) '(() ())
	;an empty regexp matches, taking nothing, at every place
	(re-find "ab" "" :nil :t) '((0 0) (1 1) (2 2)))

(bind '(re_meta &ignore) (query "FOX" :t :nil :t))
(assert-list-eq "ignore case, on lowered text" '(((4 7))) (matches (to-lower "The FOX") re_meta))

;edits, for a buffer: where, and what goes there. The text is not changed
(defq sg_text "one two three")
(assert-list-eq "edits by a pattern" (list (list 0 3 "eno") (list 4 7 "owt"))
	(replace-edits "one two" (matches "one two" "(\\w)(\\w)(\\w)") "$3$2$1"))
(assert-list-eq "edits by text as it is" (list (list 1 2 "N") (list 12 13 "E"))
	(cat (replace-str-edits sg_text "n" "N") (slice (replace-str-edits sg_text "e" "E") -2 -1)))
(assert-eq "it is as it was" "one two three" sg_text)
;the edits done from the last to the first come to what replace-matches gives
(defq sg_found (matches sg_text "t(\\w)") sg_done sg_text)
(reach (lambda ((start end rep)) (setq sg_done (cat (slice sg_done 0 start) rep (slice sg_done end -1))))
	(replace-edits sg_text sg_found "<$1>"))
(assert-eq "edits done last to first" "one <w>o <h>ree" sg_done)
(assert-eq "are what a replace gives" sg_done (replace-matches sg_text sg_found "<$1>"))
