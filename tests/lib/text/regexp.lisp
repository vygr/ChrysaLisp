(report-header "Regexp: empty text and patterns, classes, groups, lazy and greedy, chains, patterns not well formed")

(import "lib/text/regexp.inc")
(import "lib/text/searching.inc")

; --- match? with nothing to match, or nothing to match with ---
(test-cases
	(match? "" "") :t
	(match? "abc" "") :t
	(match? "" "a") :nil
	(match? "" "a*") :t
	(match? "" "a?") :t
	(match? "" "a+") :nil
	(match? "" ".") :nil
	(match? "" "^$") :t
	(match? "" "^a*?$") :t
	(match? "abc" "^abc$") :t
	(match? "abc" "^$") :nil)

; --- case, groups, alternation, repeats, any char, a word's edges ---
(test-cases
	;matching is case sensitive
	(match? "AbC" "abc") :nil
	(match? "abcabc" "(abc)+") :t
	(match? "ac" "a(b)?c") :t
	(match? "abd" "a(b|c)d") :t
	(match? "ac" "ab*c") :t
	(match? "ac" "ab+c") :nil
	(match? "abbbc" "ab+c") :t
	(match? "x" "a|x|b") :t
	(match? "ab" "[ab][ab]") :t
	;. matches a line end too
	(match? "a\nc" "a.c") :t
	;! is an edge of a word, the ends of the text too
	(match? "the fox" "!the") :t
	(match? "the fox" "fox!") :t
	(match? "a eql b" "!(eql|nql)!") :t
	(match? "a eqlx b" "!(eql|nql)!") :nil)

; --- the classes that go by a letter, and one of a range and a character ---
(test-cases
	(matches "12_a" "\\D+") '(((2 4)))
	(matches "a!? b" "\\W+") '(((1 4)))
	(matches "aBCd" "\\u+") '(((1 3)))
	(matches "ABcD" "\\l+") '(((2 3)))
	(matches "1aB_" "\\a+") '(((1 3)))
	(matches "-1aB_" "\\p+") '(((1 4)))
	(matches "xAf09g" "\\x+") '(((1 5)))
	(matches "a1_2-3" "[0-9_]+") '(((1 4)) ((5 6))))

; --- the edges of a word: ! as ChrysaLisp has them, \\b and \\B as others do ---
(test-cases
	(matches "my-name" "!name!") '()
	(matches "my-name" "\\bname\\b") '(((3 7)))
	(matches "a_b ab" "\\bb") '()
	(matches "ab b" "\\Bb") '(((1 2)))
	;the longest is not the one that ends at an edge
	(matches "a-" "[a-]+\\b") '(((0 1)))
	(match? "" "\\b") :nil
	(match? "" "\\B") :t)

; --- white space, and what is in brackets: an escape as it is outside, a ]
;first, a - last or beside a class ---
(test-cases
	(matches "a \n\tb" "\\s+") '(((1 4)))
	(matches "t \t\\" "[ \\t]+") '(((1 3)))
	(matches "a.b-c d" "[\\w.-]+") '(((0 5)) ((6 7)))
	(matches "b-1" "[a-\\d]+") '(((1 3)))
	(matches "a, b" "[^\\s,]+") '(((0 1)) ((3 4)))
	(matches "a]b" "[]a]+") '(((0 2)))
	(matches "a]b" "[^\\]]") '(((0 1)) ((2 3)))
	(match? "b" "[c-a]") :nil
	(match? "a" "[a") :nil)

; --- an alternative that takes nothing, an anchor alone or none at all ---
(test-cases
	(matches "a,b" ",|$") '(((1 2)) ((3 3)))
	(matches "a,b" "(,|$)") '(((1 2) (1 2)) ((3 3) (3 3)))
	(matches "ab b" "(a|)b") '(((0 2) (0 1)) ((3 4) (3 3)))
	(match? "a" "()*") :nil)

; --- a regexp for any case is of the same escapes ---
(test-cases
	(second (query "\\S\\D\\U\\uA\\\\S" :nil :t :t)) "\\S\\Du\\la\\\\s"
	(match? "ab" (first (query "\\u\\S" :nil :t :t))) :t)

; --- escaped characters match themselves only ---
(test-cases
	(match? "a.b" "a\\.b") :t
	(match? "axb" "a\\.b") :nil
	(match? "a+b" "a\\+b") :t
	(match? "a-b" "a\\-b") :t
	(match? "(a)" "\\(a\\)") :t
	(match? "ab" "a\\sb") :nil
	(match? "a\nb\tc\qd" "a\\nb\\tc\\qd") :t)

; --- a match is looked for only where it may begin: the characters every way
;out of the start can take, across alternatives, optional groups and asserts,
;one native skip to each; what is found is the same as at every place ---
(test-cases
	(matches "a nql b eql c" "(eql|nql)") '(((2 5) (2 5)) ((8 11) (8 11)))
	(matches "deflist lisf" "(de|li)(f|s)[a-z]*") '(((0 7) (0 2) (2 3)) ((8 12) (8 10) (10 11)))
	(matches "ab12cd" "[^a-z]+") '(((2 4)))
	(match? "  (def x" "^\\s*\\(def") :t
	(match? "x (def" "^\\s*\\(def") :nil)

; --- every group of the pattern is in each match, one that took no part in
;it (-1 -1): a way tried and given up writes nothing in the way that matched ---
(test-cases
	(matches "xx ac bc c" "(a|b)?c") '(((3 5) (3 4)) ((6 8) (6 7)) ((9 10) (-1 -1)))
	(matches "b" "(a)?(b)") '(((0 1) (-1 -1) (0 1)))
	(matches "x" "(y)|x") '(((0 1) (-1 -1)))
	(matches "ab" "(a(x)?)b") '(((0 2) (0 1) (-1 -1))))

; --- matches, each is ((start end) capture ...) ---
(test-cases
	(matches "" "a") '()
	(matches "xyz" "a") '()
	(matches "aaa" "a") '(((0 1)) ((1 2)) ((2 3)))
	;greedy, one match not three
	(matches "aaa" "a+") '(((0 3)))
	(matches "abab" "(a)(b)") '(((0 2) (0 1) (1 2)) ((2 4) (2 3) (3 4)))
	(matches "aa" "^a") '(((0 1)))
	(matches "aa" "a$") '(((1 2)))
	;^ is the start of the text, not of each line
	(matches "ab\nab" "^ab") '(((0 2))))

; --- plain text or another, no program run: the leftmost, and there the first given,
; --- as the program has it, given them in a group ---
(defq rw_high (char 233))
(assert-list-eq "one word or another, as the program finds them" '()
	(filter (lambda ((text words))
			(nql (str (map (const first) (matches text words)))
				(str (map (const first) (matches text (cat "(" words ")"))))))
		(list '("xabcab" "a|ab") '("xabcab" "ab|a") '("foobar foo" "foo|foobar|bar") '("aaaa" "aa|aaa") '("b" "bc|b")
			(list (cat "y" rw_high rw_high) (cat rw_high rw_high "|" rw_high))
			;more of them than there are bits
			'("hq zab i" "a|b|c|d|e|f|g|h|zab|i"))))
(test-cases
	(matches "a foobar" "foo|foobar|bar") '(((2 5)) ((5 8)))
	(match? "bc" "bd|cb") :nil)

; --- an engine keeps so many patterns and no more, one in use still good ---
(defq rk_engine (Regexp 11) rk_held (. rk_engine :compile "[a-c]+z"))
(each! (lambda () (. rk_engine :literal (cat "text " (str (!))))) '() 0 600)
(assert-true "patterns kept, a limit to them"
	(every (# (<= (. (get %0 rk_engine) :size) 256)) '(:meta_cache :literal_cache)))
(assert-list-eq "one held as they were let go of" '(((1 4))) (. rk_engine :search "xabz" rk_held))

; --- a lazy repeat takes the fewest, a greedy one the most, in one pattern too ---
(test-cases
	(matches "ab" "a??b") '(((0 2)))
	(matches "b" "a??b") '(((0 1)))
	(matches "abab" "a.*?b") '(((0 2)) ((2 4)))
	(matches "ababab" "a.+?b") '(((0 4)))
	(matches "axbyczc" "a.*?b.*c") '(((0 7)))
	(matches "axbyczc" "a.*b.*?c") '(((0 5)))
	(matches "axbyczc" "a.*?b.*?c") '(((0 5))))

; --- a pattern that needs no character can match at the very end of the text ---
(test-cases
	(match? "abc" "x$") :nil
	(matches "abc" "$") '(((3 3)))
	(matches "abc" "^") '(((0 0)))
	(matches "" "$") '(((0 0)))
	(matches "abc  " "\\s*$") '(((3 5)))
	;an empty match is found at every position, the end included
	(matches "abc" "") '(((0 0)) ((1 1)) ((2 2)) ((3 3)))
	(matches "abc" "b*") '(((0 0)) ((1 2)) ((2 2)) ((3 3)))
	;but not again after a match that took the text right up to the end
	(matches "aaa" "a*") '(((0 3)))
	;$ is also the end of a line
	(matches "a\nb" "$") '(((1 1)) ((3 3))))

; --- a chain, a pattern each of whose repeats nothing after it can take
;a character of, runs its steps in turn and takes none back: the same matches
;as every way tried; a lazy repeat at the end takes fewest, one before a
;character it can not take as many as there are; a run that fails fails as
;from any place in it; and a pattern that is not a chain, a repeat of a line
;feed before $, as before ---
(test-cases
	(matches "x12.5 y3.25 7." "[0-9]+\\.([0-9]+)") '(((1 5) (4 5)) ((7 11) (9 11)))
	(matches "aab ab b" "a+?b") '(((0 3)) ((4 6)))
	(matches "ab abb" "ab??") '(((0 1)) ((3 4)))
	(matches "abc" "a*?") '(((0 0)) ((1 1)) ((2 2)) ((3 3)))
	(matches "ab-cd-ef gh-ij" "\\w+-\\w+-\\w+") '(((0 8)))
	(matches "aaaa-b" "a+-") '(((0 5)))
	(matches "lock) x lock)" "lock\\)$") '(((8 13)))
	(matches "first second" "^\\S+") '(((0 5)))
	(matches "x;  ; y ;" "\\s+;") '(((2 5)) ((7 9)))
	(matches "AB-cd" "[^a-z]+[a-z]") '(((0 4)))
	(matches "a b\nc" "[a-z]+$") '(((2 3)) ((4 5)))
	(matches "a b\nc d" "[^ ]+$") '(((2 3)) ((6 7))))

; --- a pattern that runs its program is run only on a text that holds what
;every match holds, characters at the top of it each taken at least once ---
(test-cases
	(matches "a lock b" ".*lock") '(((0 6)))
	(matches "a b" ".*lock") '()
	(match? "a b" ".*lock") :nil
	(matches "x_1 y z_22" "(\\w+)_(\\d+)") '(((0 3) (0 1) (2 3)) ((6 10) (6 7) (8 10)))
	(matches "a eql b" "(eql|nql) ") '(((2 6) (2 5)))
	(matches "eql" "(eql|nql) ") '()
	(. (Regexp 11) :search_lines '("a lock" "none" "lock lock") ".*lock") '((((0 6))) () (((0 9)))))

; --- text to find as it is, no pattern: each place of it, and of nothing none ---
(test-cases
	(matches-lines '("a.c" "abc a.c") (first (query "a.c" :nil :nil :nil))) '((((0 3))) (((4 7))))
	(matches-lines '("ab" "") (first (query "" :nil :nil :nil))) '(() ()))

; --- one that is not well formed, half typed in a find, matches nothing and is
;no error, and is the same asked again ---
(assert-list-eq "a bracket not closed, one not opened, a repeat of nothing" '()
	(filter (# (or (match? "(aab+*)" %0) (match? "(aab+*)" %0) (nempty? (matches "(aab+*)" %0))))
		'("(a" "a)" "*a" "+" "a**" "[a" "a\\")))
