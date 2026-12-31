(report-header "Crypto: SHA-512")
(import "lib/crypto/sha512.inc")

(defun s5-hex (byte_data)
	(to-lower (apply (const cat) (map (# (byte-to-hex-str (code %0))) byte_data))))

;the answers of the standard, from Python's hashlib
(assert-eq "nothing" "cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e"
	(s5-hex (sha512 "")))
(assert-eq "abc" "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f"
	(s5-hex (sha512 "abc")))
(assert-eq "the long example" "8e959b75dae313da8cf4f72814fc143f8f7779c6eb9f7fa17299aeadb6889018501d289e4900f7e4331b99dec4b5433ac7d329eeb6dd26545e96e55b874be909"
	(s5-hex (sha512 "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu")))
(assert-eq "a million of the letter a" "e718483d0ce769644e2e42c7bc15b4638e1f98b13b2044285632a803afa973ebde0ff244877ea60a4cb0432ce577c31beb009c5c2c49aa2e4eadb217ad8cc09b"
	(s5-hex (sha512 (apply (const cat) (map! (lambda () (const (apply (const cat) (map! (lambda () "aaaaaaaaaa") '() 0 100)))) '() 0 1000)))))

;every length about the edges of a block, where the padding changes. Byte i is (i*7+3)&255
(defun s5-data (n) (apply (const cat) (cat (list "") (map! (# (char (logand (+ (* (!) 7) 3) 255))) '() 0 n))))
(each (lambda ((n want))
		(assert-eq (cat "a str of " (str n) " bytes") want (s5-hex (sha512 (s5-data n)))))
	'((111 "68cffa6d0d76f309c9ce0d35280939f8e25990c43b7b086ccdf709be35b07d4ddba599541ff2b1c19d34ea49aeafb9659adb7ac3c0b078bb30a22d57fc6687ef")
		(112 "d0865c524d1dddf7c23b799c413f5adcd7caefd3f66a9b49750ec81066012c25a8bcf94ddea6dc525691673097ca40e0101e897fc97218cfdb0704084e2bef4b")
		(127 "e0b6a20f1c0c88970a9340152cd5a1c1ecf3d3b8de55102741879438079473540133b812706e5dbec322c8c9523b6fc8c6d16ee626e87ad5fe3d2916afedc369")
		(128 "99b16f17aa0b969a5b8f08f367719d516e330ccd2660b6f0688ec031dbc783de50a1cd185a2568dba75070a2403d17d4741d163578515dfd2ff756ddfe4d47b1")
		(129 "a1556e29185778aa5991e34b8884c840d589f0fbb4b8ed590e51e9ac4eb03a008125000db2671f8fe7f485b59a77b518670078ecb41a54b4cd02a7f1d2ca4c6d")))

;added a part at a time, in parts of several sizes, is the hash of the whole
(defq s5_whole (s5-data 1000) s5_want (sha512 s5_whole))
(each (lambda (size)
		(defq ctx (sha512-start) at 0)
		(while (< at 1000)
			(sha512-add ctx (slice s5_whole at (min 1000 (+ at size))))
			(setq at (+ at size)))
		(assert-eq (cat "added " (str size) " bytes at a time") s5_want (sha512-end ctx)))
	'(1 127 129 1000))

;what the native code refuses
(defq s5_state (first (sha512-start)))
(assert-error "a state that is not 64 bytes" (sha512-blocks "short" (s5-data 128) 0 1) {(sha512-blocks state data offset count) wrong_types})
(assert-error "blocks that are not all in the data" (sha512-blocks (cat s5_state) (s5-data 128) 1 1) {(sha512-blocks state data offset count) wrong_types})
(assert-error "a count below 0" (sha512-blocks (cat s5_state) (s5-data 128) 0 -1) {(sha512-blocks state data offset count) wrong_types})
(assert-error "an offset that is not on 8, the native's loads of 8 bytes" (sha512-blocks (cat s5_state) (s5-data 256) 4 1) {(sha512-blocks state data offset count) wrong_types})
(assert-eq "no blocks is no change" s5_state (sha512-blocks (cat s5_state) (s5-data 128) 0 0))

(undef (env) 's5_whole 's5_want 's5_state)
