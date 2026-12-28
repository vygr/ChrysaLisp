(report-header "Two strs as long as each other, compared and put together")

(import "lib/crypto/same.inc")

(assert-eq "crypto-xor, a byte at a time" "\x03\x00\xff" (crypto-xor "\x01\x55\x0f" "\x02\x55\xf0"))
(assert-eq "of nothing, nothing" "" (crypto-xor "" ""))
(assert-list-eq "crypto-same?, the same, not, and not as long" '(:t :nil :nil :t)
	(list (crypto-same? "abc" "abc") (crypto-same? "abc" "abd") (crypto-same? "abc" "abcd") (crypto-same? "" "")))
