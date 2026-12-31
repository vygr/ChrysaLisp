(import "lib/net/json.inc")

(report-header "JSON Edges: empty input, nesting, escapes, control characters")
(assert-error "a sign and no number" (json-to-tre "-") "JSON parse error: invalid number")

; --- json-to-tre ---
(test-cases
	(json-to-tre "") :nil
	(json-to-tre "[[]]") '(())
	(json-to-tre "[1,[2,[3]]]") '(1 (2 (3)))
	(json-to-tre "  42  ") 42
	(json-to-tre "0") 0
	(json-to-tre "-0") 0
	(json-to-tre "1.5") 1.5
	(json-to-tre "\q\q") ""
	(json-to-tre "[null,true,false]") '(:nil :t :nil)
	(length (json-to-tre "{}")) 0)

(assert-true "json-to-tre {} is a pmap" (pmap? (json-to-tre "{}")))

; --- json-from-tre ---
(test-cases
	(json-from-tre (list)) "[]"
	(json-from-tre (pmap)) "{}"
	(json-from-tre "") "\q\q"
	(json-from-tre -1) "-1"
	(json-from-tre (list 1 (list 2) "a" :nil :t)) "[1,[2],\qa\q,null,true]"
	;a string with the letter q in it, this once gave :nil
	(json-from-tre "quick") "\qquick\q"
	(json-from-tre "back\\slash q") "\qback\\\\slash q\q")

; a control character JSON has no short name for goes by its number
(test-cases
	(json-from-tre (cat "x" (char 11) "y" (char 1) (char 31))) "\qx\\u000By\\u0001\\u001F\q"
	(json-from-tre (cat "\qa\q" (char 11) "\\\n")) "\q\\\qa\\\q\\u000B\\\\\\n\q"
	(json-to-tre (json-from-tre (cat "x" (char 11) "y"))) (cat "x" (char 11) "y"))
