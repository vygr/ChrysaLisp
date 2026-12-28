(report-header "Base64: the vectors of RFC 4648, what is passed over, and what is not whole bytes")

(import "lib/text/base64.inc")

;RFC 4648, 10, both ways
(each (lambda ((plain coded))
		(assert-eq (cat "encoded, \q" plain "\q") coded (base64-encode plain))
		(assert-eq (cat "decoded, \q" coded "\q") plain (base64-decode coded)))
	'(("" "") ("f" "Zg==") ("fo" "Zm8=") ("foo" "Zm9v")
		("foob" "Zm9vYg==") ("fooba" "Zm9vYmE=") ("foobar" "Zm9vYmFy")))

;the two characters that are not letters or digits, and every byte there is
(assert-eq "the top of the alphabet" "+/+/" (base64-encode "\xfb\xff\xbf"))
(defq bs_all (apply (const cat) (map! (# (char (!))) '() 0 256)))
(assert-eq "256 bytes are 344 characters" 344 (length (base64-encode bs_all)))
(assert-true "every byte, there and back" (eql bs_all (base64-decode (base64-encode bs_all))))

;the lines of a PEM file
(assert-eq "the ends of lines are passed over" "foobar" (base64-decode "Zm9v\r\nYmFy\n"))
(assert-eq "what is after the = is not read" "f" (base64-decode "Zg==Zm9v"))
(assert-eq "with its = left off" "fo" (base64-decode "Zm8"))
(assert-eq "one character is not a byte" :nil (base64-decode "Z"))
(assert-eq "nor is the last of five" :nil (base64-decode "Zm9vZ"))
