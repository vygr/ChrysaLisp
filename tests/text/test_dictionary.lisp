(report-header "Dictionary")

(import "lib/text/dictionary.inc")

; --- Words: each once, in order, whatever order they went in ---
(defq dict (Dictionary 31))
(each (# (. dict :insert_word %0)) '("pear" "apple" "fig" "apple" "banana" "applet"))
(assert-list-eq "words in order, once each" '("apple" "applet" "banana" "fig" "pear") (. dict :words))
(assert-eq "words counted" 5 (length (. dict :words)))

; --- Words: the same of the same words in any order, so one picked by
; number is the same on every node ---
(defq other (Dictionary 7))
(each (# (. other :insert_word %0)) '("fig" "banana" "pear" "applet" "apple"))
(assert-list-eq "words of any order the same" (. dict :words) (. other :words))

; --- Words: a word added after is in its place ---
(. dict :insert_word "cherry")
(assert-list-eq "a word added in order" '("apple" "applet" "banana" "cherry" "fig" "pear") (. dict :words))

; --- Matches: every word a prefix starts ---
(assert-list-eq "matches of a prefix" '("apple" "applet") (. dict :find_matches "app"))
(assert-list-eq "matches of a whole word" '("fig") (. dict :find_matches "fig"))
(assert-list-eq "no matches" '() (. dict :find_matches "zebra"))

; --- An empty dictionary ---
(assert-list-eq "no words" '() (. (Dictionary 7) :words))
(assert-list-eq "no matches of none" '() (. (Dictionary 7) :find_matches "a"))
