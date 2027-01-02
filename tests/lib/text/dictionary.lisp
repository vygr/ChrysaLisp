(report-header "Dictionary")

(import "lib/text/dictionary.inc")

; --- Words: each once, in order, whatever order they went in ---
(defq dict (Dictionary 31))
(each (# (. dict :insert_word %0)) '("pear" "apple" "fig" "apple" "banana" "applet"))
(assert-list-eq "words in order, once each" '("apple" "applet" "banana" "fig" "pear") (. dict :words))

; --- Words: a word added after is in its place ---
(. dict :insert_word "cherry")
(assert-list-eq "a word added in order" '("apple" "applet" "banana" "cherry" "fig" "pear") (. dict :words))

; --- Matches: every word a prefix starts ---
(assert-list-eq "matches of a prefix" '("apple" "applet") (. dict :find_matches "app"))
(assert-list-eq "matches of a whole word" '("fig") (. dict :find_matches "fig"))
(assert-list-eq "no matches" '() (. dict :find_matches "zebra"))
; --- Matches of any case, each ending as it is in the dictionary; those of
; a context by how often they are in it ---
(defq cased (Dictionary 7))
(each (# (. cased :insert_word %0)) '("Hello" "help" "HELD" "other" "hello"))
(assert-list-eq "matches of a prefix in any case" '("held" "hello" "help")
	(sort (map (const to-lower) (. cased :find_various "hel"))))
(assert-list-eq "as it was typed, the rest as it is" '("helD") (filter (# (ends-with "D" %0)) (. cased :find_various "hel")))
(assert-list-eq "those of a context first, the most used of them" '("helD" "help" "hello")
	(. cased :find_various "hel" '("help" "helD" "helD" "old")))
(assert-list-eq "none of a prefix there is none of" '() (. cased :find_various "zz"))

;what a prefix goes on with for certain, and the likeliest of a misspelt word
(assert-list-eq "as far as all agree" '("anana" "" "") (list (. dict :extend "b") (. dict :extend "apple") (. dict :extend "z")))
(assert-list-eq "two letters turned, one missing, one too many, and two away" '(("fig") ("cherry") ("pear") ("banana")) (map (# (. dict :spell %0)) '("fgi" "chery" "peaar" "bnnanna")))

; --- An empty dictionary ---
(assert-list-eq "no words" '() (. (Dictionary 7) :words))
(assert-list-eq "no matches of none" '() (. (Dictionary 7) :find_matches "a"))

; --- Loaded from a stream of lines: words of plain letters a to z only,
; split at spaces, neither too short nor too long ---
(defq loaded (. (Dictionary 31) :load_words (string-stream "ox cat horse Zebra\nit's dog elephant  mule\n") 3 5))
(assert-list-eq "loaded in bounds, plain" '("cat" "dog" "horse" "mule") (. loaded :words))
(assert-list-eq "none loaded of none" '() (. (. (Dictionary 7) :load_words (string-stream (cat "")) 1 9) :words))

; --- Picked by a number from 0 to 1, along the words in order ---
(assert-eq "picked at 0" "cat" (. loaded :pick 0d))
(assert-eq "picked at a half" "horse" (. loaded :pick 0.5d))
(assert-eq "picked near 1" "mule" (. loaded :pick 0.999d))
