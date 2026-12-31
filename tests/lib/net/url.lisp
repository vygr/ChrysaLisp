(import "lib/net/url.inc")

(report-header "Network: URL Codec")

; --- Encoding & Decoding ---
(assert-eq "url-encode special chars"
	"hello%20world%20%2F%20test"
	(url-encode "hello world / test"))

(assert-eq "url-encode query mode (+ for space)"
	"a+b+c"
	(url-encode "a b c" :t))

(assert-eq "url-decode query mode (+ to space)"
	"a b c"
	(url-decode "a+b+c" :t))

(assert-eq "url-decode lowercase hex"
	"hello/world"
	(url-decode "hello%2fworld"))

(assert-eq "url-encode unreserved fast path"
	"user_name-1.0~"
	(url-encode "user_name-1.0~"))

;nothing, and a % that is not a valid code left as it is
(test-cases
	(url-encode "") ""
	(url-decode "") ""
	(url-decode "%") "%"
	(url-decode "%4") "%4"
	(url-decode "%zz") "%zz"
	;a code is the last of the text
	(url-decode "a%20") "a ")

; --- Query Parsing & Formatting ---
(defq q (url-query-parse "foo=bar&num=42&space=hello+world"))

(assert-eq "url-query-format roundtrip"
	"foo=bar&num=42&space=hello+world"
	(url-query-format q))

; --- url-query-format container variety tests ---
(import "lib/collections/fmap.inc")
(import "lib/collections/lmap.inc")

(defq q_pairs '((:a "1") (:b "2")))
(assert-eq "url-query-format pairs list" "a=1&b=2" (url-query-format q_pairs))

(defq q_flat '(:a "1" :b "2"))
(assert-eq "url-query-format flat list" "a=1&b=2" (url-query-format q_flat))

(defq q_fmap (Fmap 5))
(. q_fmap :insert :x "10")
(. q_fmap :insert :y "20")
(assert-true "url-query-format Fmap"
	(find (url-query-format q_fmap) '("x=10&y=20" "y=20&x=10")))

(defq q_lmap (Lmap))
(. q_lmap :insert :foo "bar")
(assert-eq "url-query-format Lmap" "foo=bar" (url-query-format q_lmap))

(defq q_env (env 5))
(def q_env :alpha "one")
(assert-eq "url-query-format env" "alpha=one" (url-query-format q_env))

(assert-eq "url-query-parse, a leading question mark" "a=1&b=2" (url-query-format (url-query-parse "?a=1&b=2")))

(defun ce-query (query &rest keys)
	(defq q (url-query-parse query))
	(map (# (pfind q %0)) keys))

(test-cases
	(length (url-query-parse "")) 0
	(length (url-query-parse "&&")) 0
	;a key with no value has the empty string
	(ce-query "a=1&b" :a :b) '("1" "")
	(ce-query "a=&b=2" :a :b) '("" "2")
	;the last of a repeated key wins
	(ce-query "a=1&a=2" :a) '("2"))

; --- URL Parsing ---
(defq u1 (url-parse "http://example.com/index.html"))

(defq u2 (url-parse "https://alice@api.example.com:8443/v1/query?sort=desc#top"))
(assert-eq "url-parse complex params sort" "desc" (pfind (pfind u2 :params) :sort))

(assert-eq "url-format roundtrip"
	"https://alice@api.example.com:8443/v1/query?sort=desc#top"
	(url-format u2))

;what is missing is filled in
(defun ce-url (url &rest keys)
	(defq u (url-parse url))
	(map (# (pfind u %0)) keys))

(test-cases
	(ce-url "" :scheme :host :port :path :query :fragment) '("" "" 80 "/" "" "")
	(ce-url "http://host" :scheme :host :port :path) '("http" "host" 80 "/")
	(ce-url "host/path" :scheme :host :path) '("" "host" "/path")
	(ce-url "/just/path" :host :path) '("" "/just/path"))

(assert-eq "url-path-query helper"
	"/v1/query?sort=desc"
	(url-path-query u2))

(assert-eq "url-path-query default path"
	"/index.html"
	(url-path-query u1))

; --- Scheme Port Defaults ---
(assert-list-eq "the port of each scheme, 80 of one not known" '(80 443 21 1965 80)
	(map (const url-scheme-port) '("http" "https" "ftp" "gemini" "unknown")))

;where an address that has moved says to go
(assert-list-eq "url-moved: a whole address, one from the root, one from where it is"
	'("https://b.org/x?u=1" "https://b.org/x" "http://a.org:8080/y" "http://a.org:8080/p/y?z=http://c" "http://a.org:8080/z")
	(list (url-moved "http://a.org/p/q" "https://b.org/x?u=1") (url-moved "https://a.org/p/q" "//b.org/x")
		(url-moved "http://a.org:8080/p/q" "/y") (url-moved "http://a.org:8080/p/q?k=1" "y?z=http://c")
		(url-moved "http://a.org:8080/" "z")))

;where what is fetched from an address is kept: plain names, none that climbs out
(assert-eq "url-kept-path, the host and its folders" "downloads/x/host.com/a/b.mod"
	(url-kept-path "downloads/x" "https://host.com/a/b.mod"))
(assert-eq "url-kept-path, what is not plain made _" "downloads/x/host/a_20b_"
	(url-kept-path "downloads/x" "https://host/a%20b!"))
(assert-eq "url-kept-path, escapes undone first" "downloads/x/host/a_b_"
	(url-kept-path "downloads/x" "https://host/a%20b!" :t))
(assert-eq "url-kept-path, none climbs out" "downloads/x/host/etc"
	(url-kept-path "downloads/x" "https://host/../.././etc"))
