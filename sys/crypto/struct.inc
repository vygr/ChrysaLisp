;the sizes, in bytes, of what seals and opens, ChaCha20-Poly1305 of RFC
;8439: its key, its nonce, never used twice with a key, and the tag that
;goes after what it seals. For VP and for Lisp
(defq +aead_key_size 32 +aead_nonce_size 12 +aead_tag_size 16)

;the state of a Poly1305, a tag not yet ended: h, what it has come to, and
;r, the first half of the key, each five numbers of 26 bits; s, 5 times
;each of r but its first; and the native code's own, the bit above the top
;of a block
(structure +poly1305_state 0
	(long h0 h1 h2 h3 h4)
	(long r0 r1 r2 r3 r4)
	(long s1 s2 s3 s4)
	(long top))

;the tables of AES, (aes-tables), a str: what a byte of each row of a
;column makes in a round, 256 numbers of 4 bytes a row, then the box, a
;byte each
(structure +aes_tables 0
	(struct row0 (* 256 +int_size))
	(struct row1 (* 256 +int_size))
	(struct row2 (* 256 +int_size))
	(struct row3 (* 256 +int_size))
	(struct box 256))

;the round keys of AES-128 and of AES-256, (aes-key), a block of 16 bytes
;for each of the 10 rounds or the 14, and one before them
(defq +aes_keys_128 (* 11 16) +aes_keys_256 (* 15 16))
