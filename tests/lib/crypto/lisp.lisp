(report-header "Crypto natives: AES and GHASH by the vectors of NIST and the GCM paper, and what each refuses")

(import "lib/crypto/gcm.inc")
(import "lib/crypto/aead.inc")
(import "lib/crypto/sha512.inc")
(import "lib/crypto/ed25519.inc")

;NIST SP 800-38A, F.5.1, CTR-AES128, its first two blocks
(defq cn_keys (aes-key (hex-decode "2B7E151628AED2A6ABF7158809CF4F3C"))
	cn_ctr (hex-decode "F0F1F2F3F4F5F6F7F8F9FAFBFCFDFEFF")
	cn_plain (hex-decode "6BC1BEE22E409F96E93D7E117393172AAE2D8A571E03AC9C9EB76FAC45AF8E51"))
(assert-eq "AES counter mode, SP 800-38A" "874D6191B620E3261BEF6864990DB6CE9806F66B7970FDFF8617187BB9FFFDFF"
	(hex-encode (aes-ctr cn_keys cn_ctr cn_plain)))
(assert-eq "from its second block, 5 bytes of it" "9806F66B79"
	(hex-encode (aes-ctr cn_keys (aes-count cn_ctr 1) (slice cn_plain 16 21))))

;test case 2 of the GCM paper has the hash after each block
(defq cn_h (hex-decode "66E94BD4EF8A2C3B884CFA59CA342B2E") cn_state (pad "" 16 "\x00")
	cn_blocks (hex-decode "0388DACE60B6A392F328C2B971B2FE7800000000000000000000000000000080"))
(ghash-blocks cn_state cn_h cn_blocks 0 1)
(assert-eq "GHASH of a block" "5E2EC746917062882C85B0685353DEB7" (hex-encode cn_state))
(ghash-blocks cn_state cn_h cn_blocks 16 1)
(assert-eq "and of the lengths after it" "F38CBB1AD69223DCC3457AE5B6B0F885" (hex-encode cn_state))
(ghash-blocks cn_state cn_h cn_blocks 32 0)
(assert-eq "no blocks, from the very end, leave it" "F38CBB1AD69223DCC3457AE5B6B0F885" (hex-encode cn_state))

;what (aes-ctr-xor) refuses, a thing at a time. It looks at how big its
;tables are and not what is in them, and does nothing with them here
(defq cn_tables (str-alloc +aes_tables_size) cn_out (str-alloc 32))
(defmacro cn-ctr-no (name keys tables counter data out offset length)
	; (cn-ctr-no name keys tables counter data out offset length)
	`(assert-error ,name (aes-ctr-xor ,keys ,tables ,counter ,data ,out ,offset ,length)
		"(aes-ctr-xor keys tables counter data out offset length) wrong_types"))
(cn-ctr-no "keys of no size there is" "short" cn_tables cn_ctr cn_plain cn_out 0 16)
(cn-ctr-no "tables cut short" cn_keys (slice cn_tables 0 -2) cn_ctr cn_plain cn_out 0 16)
(cn-ctr-no "a counter of 12 bytes" cn_keys cn_tables (slice cn_ctr 0 12) cn_plain cn_out 0 16)
(cn-ctr-no "past the end of the data" cn_keys cn_tables cn_ctr cn_plain (str-alloc 64) 16 17)
(cn-ctr-no "past the end of where it goes" cn_keys cn_tables cn_ctr cn_plain (str-alloc 16) 0 17)
(cn-ctr-no "an offset below 0" cn_keys cn_tables cn_ctr cn_plain cn_out -16 16)
(cn-ctr-no "a length below 0" cn_keys cn_tables cn_ctr cn_plain cn_out 0 -1)
(cn-ctr-no "data that is a list" cn_keys cn_tables cn_ctr (list 1) cn_out 0 1)

(defmacro cn-hash-no (name state h data offset count)
	; (cn-hash-no name state h data offset count)
	`(assert-error ,name (ghash-blocks ,state ,h ,data ,offset ,count)
		"(ghash-blocks state h data offset count) wrong_types"))
(cn-hash-no "a state of 15 bytes" (str-alloc 15) cn_h cn_blocks 0 1)
(cn-hash-no "an h of 17" (str-alloc 16) (cat cn_h "x") cn_blocks 0 1)
(cn-hash-no "more blocks than there are" (str-alloc 16) cn_h cn_blocks 0 3)
(cn-hash-no "a block that is not all there" (str-alloc 16) cn_h cn_blocks 17 1)
(cn-hash-no "a count below 0" (str-alloc 16) cn_h cn_blocks 0 -1)
(cn-hash-no "an offset below 0" (str-alloc 16) cn_h cn_blocks -16 1)

;the two that seal and open a whole message
(defq cn_key (pad "" 32 "k") cn_nonce (pad "" 12 "n"))
(assert-error "sealed by a key of 31 bytes" (aead-seal-native (slice cn_key 0 31) cn_nonce "a")
	"(aead-seal-native key nonce data) wrong_types")
(assert-error "by a nonce of 11" (aead-seal-native cn_key (slice cn_nonce 0 11) "a")
	"(aead-seal-native key nonce data) wrong_types")
(assert-error "of a number" (aead-seal-native cn_key cn_nonce 1) "(aead-seal-native key nonce data) wrong_types")
(assert-error "opened by a key of 33 bytes" (aead-open-native (cat cn_key "k") cn_nonce (str-alloc 20))
	"(aead-open-native key nonce sealed) wrong_types")
(assert-error "by a nonce of 13" (aead-open-native cn_key (cat cn_nonce "n") (str-alloc 20))
	"(aead-open-native key nonce sealed) wrong_types")
(assert-error "of a list" (aead-open-native cn_key cn_nonce (list "a")) "(aead-open-native key nonce sealed) wrong_types")

;and what is left of the others
(assert-error "SHA-512, an offset below 0" (sha512-blocks (str-alloc 64) (str-alloc 128) -128 1)
	"(sha512-blocks state data offset count) wrong_types")
(assert-error "a product into 15 numbers" (ed-mul (slice (ed-copy *ed_one*) 0 15) *ed_one* *ed_one*)
	"(gf25519-mul o a b) wrong_types")
