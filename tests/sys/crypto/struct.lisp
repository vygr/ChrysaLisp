(report-header "The sizes of what seals and opens, as the standards have them")
(import "sys/crypto/struct.inc")

(assert-list-eq "RFC 8439, a key of 256 bits, a nonce of 96, a tag of 128" '(256 96 128)
	(map (# (* %0 8)) (list +aead_key_size +aead_nonce_size +aead_tag_size)))
(assert-list-eq "FIPS 197, 11 round keys of 16 bytes for AES-128, 15 for AES-256" '(11 15)
	(map (# (/ %0 16)) (list +aes_keys_128 +aes_keys_256)))
;the native code goes from a row of the tables to the next by adding, and
;lib/crypto's Lisp puts h, r and s in the state by their number
(assert-list-eq "a row of the tables is 256 numbers of 4 bytes, the box after the last" '(1024 2048 3072 4096)
	(list +aes_tables_row1 +aes_tables_row2 +aes_tables_row3 +aes_tables_box))
(assert-list-eq "the state is h, r and s, five, five and four longs, then the top" '(5 10 14 15)
	(map (# (/ %0 +long_size)) (list +poly1305_state_r0 +poly1305_state_s1 +poly1305_state_top +poly1305_state_size)))
