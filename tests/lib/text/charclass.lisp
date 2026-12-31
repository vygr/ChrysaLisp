(report-header "Char Classes & Escaping")

(import "lib/text/charclass.inc")

; --- Character Classes (bfind) ---
(defq cls (char-class "0-9A-F"))
(assert-true "bfind match digit" (bfind "5" cls))
(assert-true "bfind match hex"   (bfind "C" cls))
(assert-true "bfind miss"		(not (bfind "G" cls)))
(assert-list-eq "a class is a sorted set of its characters" '("a" "abcx" "0123456789abcdef" "ab")
	(map (const char-class) '("a-a" "a-cx" "0-9a-f" "bab")))

; --- Escaping: All standard character types ---
(assert-eq "escape empty" "" (escape ""))
(assert-eq "escape plain text" "abc XYZ 123" (escape "abc XYZ 123"))
(assert-eq "escape all control chars" "\\r\\f\\v\\n\\t\\q\\b\\\\" (escape "\r\f\v\n\t\q\b\\"))

; --- Unescaping: All standard character types ---
(assert-eq "unescape empty" "" (unescape ""))
(assert-eq "unescape plain text" "abc XYZ 123" (unescape "abc XYZ 123"))
(assert-eq "unescape all control chars" "\r\f\v\n\t\q\b\\" (unescape "\\r\\f\\v\\n\\t\\q\\b\\\\"))

; --- Unescaping: Hex escapes (\xNN) ---
(assert-eq "unescape hex null byte" (char 0) (unescape "\\x00"))
(assert-eq "unescape hex 0xFF" (char 255) (unescape "\\xff"))
(assert-eq "unescape hex mixed string" "Hello, World!" (unescape "Hello\\x2C\\x20World\\x21"))

; --- Unescaping: Unicode escapes (\uNNNN) ---
(assert-eq "unescape unicode null byte" (char 0) (unescape "\\u0000"))
(assert-eq "unescape unicode 2-byte max" (num-to-utf8 0x07ff) (unescape "\\u07FF"))
(assert-eq "unescape unicode 3-byte min" (num-to-utf8 0x0800) (unescape "\\u0800"))
(assert-eq "unescape unicode 3-byte max" (num-to-utf8 0xffff) (unescape "\\uFFFF"))
(assert-eq "unescape unicode surrogate pair lowercase" (num-to-utf8 0x1f602) (unescape "\\ud83d\\ude02"))
(assert-eq "unescape unicode interleaved" (cat "ABC" (num-to-utf8 0xe9) "D" (num-to-utf8 0x4e16) "E" (num-to-utf8 0x1f600) "F") (unescape "ABC\\u00e9D\\u4e16E\\uD83D\\uDE00F"))

; --- Unescaping: Edge cases & Fallbacks ---
(assert-eq "unescape unhandled escape char" "z" (unescape "\\z"))
(assert-eq "unescape trailing backslash" "test\\" (unescape "test\\"))
(assert-eq "unescape incomplete hex 1" "x" (unescape "\\x"))
(assert-eq "unescape incomplete hex 2" "x4" (unescape "\\x4"))
(assert-eq "unescape incomplete unicode 0" "u" (unescape "\\u"))
(assert-eq "unescape incomplete unicode 3" "u123" (unescape "\\u123"))
(assert-eq "unescape lone high surrogate" (num-to-utf8 0xd800) (unescape "\\uD800"))
(assert-eq "unescape lone high surrogate before char" (cat (num-to-utf8 0xd800) "x") (unescape "\\uD800x"))
(assert-eq "unescape high surrogate before non-low surrogate" (cat (num-to-utf8 0xd800) "A") (unescape "\\uD800\\u0041"))

; --- escape-regexp Tests ---
(assert-eq "escape-regexp empty" "" (escape-regexp ""))
(assert-eq "escape-regexp plain text" "Hello World 123" (escape-regexp "Hello World 123"))
(assert-eq "escape-regexp all metachars"
	"\\^\\$\\!\\.\\*\\+\\?\\|\\[\\]\\(\\)\\\\"
	(escape-regexp "^$!.*+?|[]()\\"))

; Functional match? verification using escaped regexp patterns
(assert-true "escape-regexp no match wildcard" (not (match? "1x2" (escape-regexp "1.2"))))
(assert-true "escape-regexp match literal brackets" (match? "[a-z]" (escape-regexp "[a-z]")))

; --- the scans, over what is in a class or what is not, forwards, and
;backwards, which give the index after the character they stop at ---
(defq re_cls (char-class "a-c") re_one (char-class "a"))
(test-cases
	(bskip re_cls "abcd" 4) 4
	(bskip re_cls "dabc" 0) 0
	(bskip +char_class_hex "decaf_coffee" 0) 5
	(bskipn re_cls "xyz" 0) 3
	(bskipn +char_class_space "abc  " 0) 3
	(rbskip re_cls "xabc" -1) 1
	(rbskip re_cls "abc" -1) 0
	(rbskip +char_class_digit "123abc" 3) 0
	(rbskipn re_cls "xy" -1) 0
	(rbskipn +char_class_space "  abc" 5) 2
	;of nothing
	(rbskip re_cls "" -1) 0
	(rbskipn re_cls "" -1) 0
	;a class of one character is a compare a byte
	(bskip re_one "aaa" 1) 3
	(bskipn re_one "bba" 0) 2
	(rbskip re_one "baa" -1) 1
	(rbskipn re_one "abb" -1) 1)

(assert-eq "str-only, what is not of the class a _" "a_b_9" (str-only "a/b 9" +char_class_alpha_num))
(assert-eq "of nothing, nothing" "" (str-only "" +char_class_alpha_num))
