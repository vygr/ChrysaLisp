(report-header "UTF-8: how long a character is, and a cell for each")

(import "lib/text/utf8.inc")

;bytes from \x80 to \xff are written as they are, so no editor makes others of them
(defq uc_dash "\xe2\x80\x94" uc_acute "\xc3\xa9" uc_face "\xf0\x9f\x98\x80")
(assert-true "a plain line is itself, no copy" (eql "plain ~ text" (utf8-cells "plain ~ text")))
(assert-list-eq "a character of two, of three and of four bytes is a cell each" '(97 0xe9 98 0x2014 99 0x1f600)
	(utf8-cells (cat "a" uc_acute "b" uc_dash "c" uc_face)))
(assert-list-eq "a byte that is no character is a dot, and one the end cuts short" '(0 97 0xe9 0)
	(utf8-cells (cat "\x80" "a" uc_acute "\xe2\x80")))
(assert-error "a list is no text" ((ffi "lib/text/utf8_codes") (list 1)) "(utf8-codes str) wrong_types")
(assert-list-eq "a tick, a space that does not break, and a mark that shows nothing" '(0x221a 32 97)
	(utf8-cells (cat "\xe2\x9c\x93\xc2\xa0\xef\xb8\x8f" "a")))
(assert-list-eq "so many characters on, from a place, and no further than the end" '(4 9 8 9) (map (# (utf8-place (cat "ab" uc_acute uc_dash "cd") %0 (if (= %0 2) 2 0))) '(3 9 5 50)))
