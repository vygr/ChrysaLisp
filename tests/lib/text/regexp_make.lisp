(report-header "Regexp: a pattern's own native code finds what the engine does")

;assures lib/text/regexp_scan lib/text/regexp_states
(import "lib/text/regexp.inc")
(import "lib/text/regexp_make.inc")
(import "lib/text/regexp_ops.inc")

;the pattern with its own code and without, two engines as each keeps its own
(defq rm_plain (Regexp 11) rm_own (Regexp 11)
	rm_texts (list "" "a" "ab12 cd_3" "  foo-bar-baz qux" "aaa bbb\nccc 12.5\n\nx" "abcdefgh ijklm" "\nab\n" "12.34.56"
		(cat "a" (char 0) "b 1" (char 0)) (cat (char 233) "ab" (char 200) " 9")))

(defun rm-differ (pattern to_line)
	; (rm-differ pattern to_line) -> (text ...)
	;the texts it does not find the same in, all if it got no code
	(defq plain (. rm_plain :compile pattern :nil to_line)
		own (regexp-native (. rm_own :compile pattern :nil to_line)))
	(filter (lambda (text)
			(nand (func? (elem-get own +rx_meta_own))
				(eql (str (. rm_plain :search text plain)) (str (. rm_own :search text own)))
				(eql (. rm_plain :match? text plain) (. rm_own :match? text own)))) rm_texts))

;each kind of step, the 0 after a text's last that a class not of it holds,
;and alternatives: which of two is taken, the least taken first, what is
;empty, groups, and what each assert asks of the character either side
(assert-list-eq "patterns whose own code finds other than the engine" '()
	(filter (# (or (nempty? (rm-differ %0 :nil)) (nempty? (rm-differ %0 :t)))) '("\\w\\w\\w\\s+\\w\\w" "\\w+-\\w+-\\w+" "\\w+\\s+\\w+" "[0-9]+\\.[0-9]+" "(\\w+)-(\\w+)"
		"^ab" "ab$" "^[ \\t]*$" "!\\w+!" "[^a-c]+" "a[^ ]b" "a.*" ".*" "\\s?\\d" "[ \\t]*$" "foo-\\S+"
		"\\b\\w+\\b" "\\w\\B[^a]" "\\b[ -]+\\b"
		"[a-c]+[0-2]*\\s*[d-f]*_?[3-5]?[x-z]*"
		"(a|ab)(c|bcd)?" "(ab|a)(bc)?" "(a|b)+c?" "a??b" "a*?b" "[0-2]?\\B" "\\S*[^\\W]b" "(a|)b" "2|$"
		"(foo|bar|baz)-" "(\\w+a|\\w+b)\\s+(c+)" "^(a|b)+$" "!(ab|qux)!" "\\b(ab|cd)\\B")))

;one of too many states is left to the engine, and still finds
(assert-eq "too many states, no code" :nil (elem-get (regexp-native
	(. rm_own :compile "(a|b)*a(a|b)(a|b)(a|b)(a|b)(a|b)(a|b)(a|b)")) +rx_meta_own))
