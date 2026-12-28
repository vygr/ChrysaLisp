(report-header "Searching: lines at once, a replacement made ready and used again, and edits for a buffer")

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
