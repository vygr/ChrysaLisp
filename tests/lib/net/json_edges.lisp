;assures lib/net/url
(import "lib/net/json.inc")
(import "lib/net/url.inc")

(report-header "JSON & URL Edges: empty input, nesting, escapes, bad percent codes")

; --- json-to-tre ---
(test-cases
	(json-to-tre "") :nil
	(json-to-tre "[]") '()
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
	(json-from-tre "plain") "\qplain\q"
	;a string with the letter q in it, this once gave :nil
	(json-from-tre "quick") "\qquick\q"
	(json-from-tre "a\qb") "\qa\\\qb\q"
	(json-from-tre "a\nb") "\qa\\nb\q"
	(json-from-tre "back\\slash") "\qback\\\\slash\q")

; --- round trips ---
(test-cases
	(json-from-tre (json-to-tre "{\qa\q:{\qb\q:[1,2]}}")) "{\qa\q:{\qb\q:[1,2]}}"
	(json-to-tre (json-from-tre "say \qhi\q quickly")) "say \qhi\q quickly"
	(json-to-tre (json-from-tre "back\\slash q")) "back\\slash q"
	(json-to-tre (json-from-tre (list 1 (list) "x"))) '(1 () "x"))

; --- url-encode and url-decode ---
(test-cases
	(url-encode "") ""
	(url-decode "") ""
	(url-encode "%") "%25"
	(url-decode "%41") "A"
	(url-decode "a%20") "a "
	;a % that is not a valid code is left as it is
	(url-decode "%") "%"
	(url-decode "%4") "%4"
	(url-decode "%zz") "%zz"
	(url-decode (url-encode "100% & more/less?")) "100% & more/less?")

; --- url-parse fills in what is missing ---
(defun ce-url (url &rest keys)
	(defq u (url-parse url))
	(map (# (pfind u %0)) keys))

(test-cases
	(ce-url "" :scheme :host :port :path :query :fragment) '("" "" 80 "/" "" "")
	(ce-url "http://host" :scheme :host :port :path) '("http" "host" 80 "/")
	(ce-url "http://host/" :host :path) '("host" "/")
	(ce-url "http://host:8080/a/b?x=1&y=2#frag" :host :port :path :query :fragment)
		'("host" 8080 "/a/b" "x=1&y=2" "frag")
	(ce-url "host/path" :scheme :host :path) '("" "host" "/path")
	(ce-url "/just/path" :host :path) '("" "/just/path"))

(defq ce_params (pfind (url-parse "http://host/?x=1&y=2") :params))
(assert-eq "url-parse params x" "1" (pfind ce_params :x))
(assert-eq "url-parse params y" "2" (pfind ce_params :y))

; --- url query strings ---
(defun ce-query (query &rest keys)
	(defq q (url-query-parse query))
	(map (# (pfind q %0)) keys))

(test-cases
	(length (url-query-parse "")) 0
	(length (url-query-parse "&&")) 0
	(ce-query "a=1" :a) '("1")
	;a key with no value has the empty string
	(ce-query "a=1&b" :a :b) '("1" "")
	(ce-query "a=&b=2" :a :b) '("" "2")
	;the last of a repeated key wins
	(ce-query "a=1&a=2" :a) '("2"))

; a control character JSON has no short name for goes by its number
(test-cases
	(json-from-tre (cat "x" (char 11) "y" (char 1) (char 31))) "\qx\\u000By\\u0001\\u001F\q"
	(json-from-tre (cat "\qa\q" (char 11) "\\\n")) "\q\\\qa\\\q\\u000B\\\\\\n\q"
	(json-to-tre (json-from-tre (cat "x" (char 11) "y"))) (cat "x" (char 11) "y"))
