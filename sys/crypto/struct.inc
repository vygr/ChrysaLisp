;the sizes, in bytes, of what seals and opens, ChaCha20-Poly1305 of RFC
;8439: its key, its nonce, never used twice with a key, and the tag that
;goes after what it seals. For VP and for Lisp
(defq +aead_key_size 32 +aead_nonce_size 12 +aead_tag_size 16)
