(report-header "Crypto: ChaCha20 with Poly1305")
(import "lib/crypto/sha256.inc")
(import "lib/crypto/aead.inc")

(defun cr-hex (byte_data)
	(to-lower (apply (const cat) (map (# (byte-to-hex-str (code %0))) byte_data))))
(defun cr-unhex (text)
	;the bytes of a str of hex
	(hex-decode text))

;the example of RFC 8439, 2.8.2
(defq ae_key (apply (const cat) (map! (# (char (!))) '() 0x80 0xa0))
	ae_nonce (cr-unhex "070000004041424344454647")
	ae_aad (cr-unhex "50515253c0c1c2c3c4c5c6c7")
	ae_plain "Ladies and Gentlemen of the class of '99: If I could offer you only one tip for the future, sunscreen would be it."
	ae_sealed (aead-seal ae_key ae_nonce ae_aad ae_plain))
(assert-eq "RFC 8439, what is hidden"
	"d31a8d34648e60db7b86afbc53ef7ec2a4aded51296e08fea9e2b5a736ee62d63dbea45e8ca9671282fafb69da92728b1a71de0a9e060b2905d6a5b67ecd3b3692ddbd7f2d778b8c9803aee328091b58fab324e4fad675945585808b4831d7bc3ff4def08e4b7a9de576d26586cec64b6116"
	(cr-hex (slice ae_sealed 0 -17)))
(assert-eq "RFC 8439, the tag" "1ae10b594f09e26a7e902ecbd0600691" (cr-hex (slice ae_sealed -17 -1)))
(assert-eq "and opened" ae_plain (aead-open ae_key ae_nonce ae_aad ae_sealed))

;sizes about the edges of the blocks of both, with and without aad. That
;they open again is held to below, native and Lisp, at every size to 300
(defq ae_text (apply (const cat) (map! (# (char (logand (+ (* (!) 17) 1) 0xff))) '() 0 300)))
(defq ae_out (aead-seal ae_key ae_nonce (slice ae_text 0 0) (slice ae_text 0 0)))
(assert-eq "0 bytes, no aad" "4beb58a946c2fe18a4d07e10728ccc14d9773224407fc019b045e36cb236af8d" (cr-hex (sha256 ae_out)))
(defq ae_out (aead-seal ae_key ae_nonce (slice ae_text 0 33) (slice ae_text 0 0)))
(assert-eq "0 bytes, aad of 33" "88d9b089830291df2222e9a4bfecf687df111acb187e49e2c1db865e23e4668a" (cr-hex (sha256 ae_out)))
(defq ae_out (aead-seal ae_key ae_nonce (slice ae_text 0 12) (slice ae_text 0 17)))
(assert-eq "17 bytes, aad of 12" "a57e959e0ad5d53910b0744e8ba200836e588536f92f3fec53cb0b81dd426318" (cr-hex (sha256 ae_out)))
(defq ae_out (aead-seal ae_key ae_nonce (slice ae_text 0 16) (slice ae_text 0 64)))
(assert-eq "64 bytes, aad of 16" "70c81820666565e2e1a83f5335f139dd19a2ebb5cdba5ccaee3da73e225fda2e" (cr-hex (sha256 ae_out)))
(defq ae_out (aead-seal ae_key ae_nonce (slice ae_text 0 33) (slice ae_text 0 300)))
(assert-eq "300 bytes, aad of 33" "e75fe4c691aa63e50b6df6eedb0ff16343c5e98336f01bd7b923df25d4dc0ae5" (cr-hex (sha256 ae_out)))

;more than the native code is given at once
(defq ae_big (apply (const cat) (map! (# (char (logand (+ (* (!) 23) 11) 0xff))) '() 0 100001))
	ae_big_sealed (aead-seal ae_key ae_nonce ae_aad ae_big))
(assert-eq "100,001 bytes" "2c6b45d0f49ab61beb1d3eeee5813b0bca69bf2367f0281eed7725b44fe58cd5" (cr-hex (sha256 ae_big_sealed)))
(assert-eq "100,001 bytes, opened" (sha256 ae_big) (sha256 (aead-open ae_key ae_nonce ae_aad ae_big_sealed)))

;anything that is not as it was sealed, and it does not open
(defun ae-flip (text at)
	;a str with one bit of one byte changed
	(cat (slice text 0 at) (char (logxor (code (elem-get text at)) 1)) (slice text (inc at) -1)))
(each (# (assert-eq (cat "a bit of byte " (str %0) " of what was sealed changed") :nil
			(aead-open ae_key ae_nonce ae_aad (ae-flip ae_sealed %0))))
	(list 0 114 (- (length ae_sealed) 1)))
(assert-eq "a bit of the aad changed" :nil (aead-open ae_key ae_nonce (ae-flip ae_aad 3) ae_sealed))
(assert-eq "no aad where there was" :nil (aead-open ae_key ae_nonce "" ae_sealed))
(assert-eq "a bit of the key changed" :nil (aead-open (ae-flip ae_key 31) ae_nonce ae_aad ae_sealed))
(assert-eq "a bit of the nonce changed" :nil (aead-open ae_key (ae-flip ae_nonce 0) ae_aad ae_sealed))
(assert-eq "the last byte missing" :nil (aead-open ae_key ae_nonce ae_aad (slice ae_sealed 0 -2)))
(assert-eq "a byte too many" :nil (aead-open ae_key ae_nonce ae_aad (cat ae_sealed "!")))
(assert-eq "shorter than a tag" :nil (aead-open ae_key ae_nonce ae_aad "too short"))
(assert-eq "nothing at all" :nil (aead-open ae_key ae_nonce ae_aad ""))
(assert-list-eq "nothing sealed, opened, with no aad and with some" '("" "")
	(map (# (aead-open ae_key ae_nonce %0 (aead-seal ae_key ae_nonce %0 ""))) (list "" ae_aad)))

;the native code of the core, :sys_crypto, with no aad, as a link seals:
;the same as the Lisp of the RFC each size about the edges of the blocks
;of both, opened again, and not opened with a byte changed
(defq ae_k2 (apply (const cat) (map! (# (char (logand (* (!) 7) 0xff))) '() 0 32))
	ae_n2 (apply (const cat) (map! (# (char (+ (!) 1))) '() 0 12)))
(assert-true "native sealing is the RFC's, every size 0 to 299"
	(some! (lambda () (defq data (slice ae_text 0 (!)) cipher (chacha20 ae_k2 ae_n2 1 data))
			(eql (aead-seal-native ae_k2 ae_n2 data) (cat cipher (aead-tag ae_k2 ae_n2 "" cipher)))) '() :t 0 300))
(assert-true "and opened, every size"
	(some! (lambda () (defq data (slice ae_text 0 (!)))
			(eql data (aead-open-native ae_k2 ae_n2 (aead-seal-native ae_k2 ae_n2 data)))) '() :t 0 300))
(defq ae_s2 (aead-seal-native ae_k2 ae_n2 (slice ae_text 0 100)))
(assert-eq "not opened with a byte of it changed" :nil
	(aead-open-native ae_k2 ae_n2 (cat (char (logxor (code ae_s2) 1)) (slice ae_s2 1 -1))))
(assert-eq "nor with a byte of its tag changed" :nil
	(aead-open-native ae_k2 ae_n2 (cat (slice ae_s2 0 -2) (char (logxor (code ae_s2 1 -2) 1)))))
(assert-eq "nor too short to have a tag" :nil (aead-open-native ae_k2 ae_n2 "short"))
