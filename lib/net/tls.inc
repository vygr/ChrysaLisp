;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; TLS 1.3, RFC 8446, and TLS 1.2, RFC 5246, a client: what https is over
;
; (tls-open host port) -> :nil | (in out raw), a stream to read what the
; server says and one to write to it, and the connection under them, which
; (tls-close) lets go of. What is written goes as records, sealed, what is
; read comes from records opened the same way.
;
; It offers TLS 1.3 with an X25519 key share and the suite
; TLS_CHACHA20_POLY1305_SHA256, and for a server that has only 1.2, an
; X25519 exchange, ECDHE, with ChaCha20-Poly1305 or AES-128-GCM, the
; server's key RSA or ECDSA. A server that takes none of those is not
; talked to. The keys are made as RFC 8446 7.1 has them, or for 1.2 by
; its PRF of SHA-256, of the whole handshake as RFC 7627 has it if the
; server will. The server's Finished is checked, which says the two sides
; have the same keys and saw the same handshake. A server of 1.2 that
; says it has 1.3, the last bytes of its random, is not talked to: what is
; between may have taken the 1.3 away.
;
; Who the server is is checked: the certificates it sends must go up to a
; root the host keeps, the first of them be for the host asked for, and the
; server sign the handshake with that certificate's key, which says it
; holds the secret half, lib/crypto/x509.inc. One that fails is not
; talked to, and (tls-why) says why. Not checked: whether a certificate
; has been revoked.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././crypto/x25519.inc")
(import "././crypto/x509.inc")
(import "././crypto/hkdf.inc")
(import "././crypto/aead.inc")
(import "././crypto/gcm.inc")
(import "././crypto/random.inc")
(import "service/net/app.inc")

;module
(env-push)

;a record's type, RFC 8446 5.1: a change of cipher spec, an alert, a
;handshake's message and the application's data
(enums +tls_record 20
	(enum change alert handshake data))

;the numbers of the RFCs: a handshake message's type, the hellos, the
;certificate, the server's share of 1.2, its asking for one of this side
;and its done, the server's signature of the handshake of 1.3, this
;side's share and Finished; an extension's, the server's name, the groups
;and points taken, the keys made of the whole handshake, no
;renegotiation, the signatures taken, the versions and the key share; a
;group's and a version's; a share of 1.2 of a named curve; an alert's
;level and a closing; the one byte of a change of cipher spec; a name
;that is a host's, points as they are, and no compression
(defq +tls_client_hello 1 +tls_server_hello 2 +tls_certificate 11 +tls_server_kx 12 +tls_asked 13
	+tls_server_done 14 +tls_verify 15 +tls_client_kx 16 +tls_finished 20
	+tls_ext_name 0 +tls_ext_groups 10 +tls_ext_points 11 +tls_ext_ems 23 +tls_ext_renego 0xff01
	+tls_ext_sigs 13 +tls_ext_versions 43 +tls_ext_share 51
	+tls_x25519 0x001d +tls_p256 0x0017 +tls_v12 0x0303 +tls_v13 0x0304 +tls_named_curve 3
	+tls_warning 1 +tls_close_notify 0 +tls_change_one 1
	+tls_name_host 0 +tls_points_plain 0 +tls_compress_none 0
	;not one of theirs: the type here of a record that did not open
	+tls_record_bad -1)

;the suites, TLS_CHACHA20_POLY1305_SHA256 of 1.3, then of 1.2 ECDHE with
;ChaCha20-Poly1305, ECDSA and RSA, and with AES-128-GCM
(defq +tls_chacha_13 0x1303 +tls_ecdsa_chacha 0xcca9 +tls_rsa_chacha 0xcca8
	+tls_ecdsa_gcm 0xc02b +tls_rsa_gcm 0xc02f)

;the signature schemes: the kind of key, and the hash
(defq +tls_sig_ecdsa_sha256 0x0403 +tls_sig_ecdsa_sha384 0x0503 +tls_sig_ecdsa_sha512 0x0603
	+tls_sig_pss_sha256 0x0804 +tls_sig_pss_sha384 0x0805 +tls_sig_pss_sha512 0x0806
	+tls_sig_ed25519 0x0807
	;of 1.2 only, a ServerKeyExchange
	+tls_sig_pkcs1_sha256 0x0401 +tls_sig_pkcs1_sha384 0x0501 +tls_sig_pkcs1_sha512 0x0601)

(defq +tls_record_most 16384
	;the suites offered, those of them a server of 1.2 may take, and those
	;of them that are of AES-GCM, and the signatures offered
	+tls_suites `'(,+tls_chacha_13 ,+tls_ecdsa_chacha ,+tls_rsa_chacha ,+tls_ecdsa_gcm ,+tls_rsa_gcm)
	+tls_suites_12 `'(,+tls_ecdsa_chacha ,+tls_rsa_chacha ,+tls_ecdsa_gcm ,+tls_rsa_gcm)
	+tls_suites_gcm `'(,+tls_ecdsa_gcm ,+tls_rsa_gcm)
	;their key, AES-128's, and what of a nonce the keys' block gives
	+tls_gcm_key_size 16 +tls_gcm_iv_size 4
	+tls_sigs `'(,+tls_sig_ecdsa_sha256 ,+tls_sig_ecdsa_sha384 ,+tls_sig_pss_sha256 ,+tls_sig_pss_sha384
		,+tls_sig_pss_sha512 ,+tls_sig_ed25519 ,+tls_sig_pkcs1_sha256 ,+tls_sig_pkcs1_sha384 ,+tls_sig_pkcs1_sha512)
	+tls_zero32 (apply (const cat) (map! (lambda () (char 0)) '() 0 32))
	+tls_empty_hash (sha256 ""))

(defun tls-vec (len_bytes data)
	; (tls-vec len_bytes data) -> str
	;data after its length, as a vector of TLS is
	(cat (char-be (length data) len_bytes) data))

(defun tls-label (secret label context len)
	; (tls-label secret label context len) -> str
	;HKDF-Expand-Label of RFC 8446 7.1
	(hkdf-expand secret (cat (char-be len 2) (tls-vec 1 (cat "tls13 " label)) (tls-vec 1 context)) len))

(defun tls-prf (secret label seed len)
	; (tls-prf secret label seed len) -> str
	;the PRF of TLS 1.2, RFC 5246 5, P_SHA256
	(defq seed (cat label seed) a seed out "")
	(while (< (length out) len)
		(setq a (hmac-sha256 secret a) out (cat out (hmac-sha256 secret (cat a seed)))))
	(slice out 0 len))

(defun tls-keys (secret)
	; (tls-keys secret) -> (key iv)
	(list (tls-label secret "key" "" +aead_key_size) (tls-label secret "iv" "" +aead_nonce_size)))

(defun tls-nonce (iv seq)
	; (tls-nonce iv seq) -> str
	;the iv with the number of the record in its last 8 bytes, xor
	(defq seq_bytes (cat (char 0 4) (char-be seq 8)))
	(apply (const cat) (map! (# (char (logxor (code iv 1 (!)) (code seq_bytes 1 (!))))) '() 0 +aead_nonce_size)))

(defun tls-record-read (state)
	; (tls-record-read state) -> :nil | (type body)
	(defq in (. state :find :rin))
	(and (defq head (read-blk in 5)) (= (length head) 5)
		(defq len (code-be head 2 3) body (if (> len 0) (read-blk in len) ""))
		(= (length body) len)
		(list (code head 1 0) body)))

(defun tls-record-write (state type body)
	(defq out (. state :find :rout))
	(write-blk out (cat (char type) (char-be +tls_v12 2) (char-be (length body) 2) body))
	(stream-flush out))

(defun tls-seal (state type data)
	; (tls-seal state type data)
	;data of a type, sealed with the keys of this side, as a record
	(bind '(key iv) (. state :find :wkeys))
	(defq seq (. state :find :wseq))
	(. state :insert :wseq (inc seq))
	(cond
		((. state :find :v12)
			;the record's number, type, version and length are what is
			;sealed with it, and of AES-GCM the 8 bytes of the nonce that
			;change go before it, the record's number
			(defq aad (cat (char-be seq 8) (char type) (char-be +tls_v12 2) (char-be (length data) 2)))
			(tls-record-write state type
				(if (eql (. state :find :aead) :gcm)
					(cat (char-be seq 8) (gcm-seal key (cat iv (char-be seq 8)) aad data))
					(aead-seal key (tls-nonce iv seq) aad data))))
		(:t (defq inner (cat data (char type))
				aad (cat (char +tls_record_data) (char-be +tls_v12 2) (char-be (+ (length inner) +aead_tag_size) 2)))
			(tls-record-write state +tls_record_data (aead-seal key (tls-nonce iv seq) aad inner)))))

(defun tls-open12 (state type body)
	; (tls-open12 state type body) -> :nil | data
	;a record of TLS 1.2 opened with the keys of the other side
	(bind '(key iv) (. state :find :rkeys))
	(defq seq (. state :find :rseq))
	(. state :insert :rseq (inc seq))
	(cond
		((eql (. state :find :aead) :gcm)
			(when (>= (length body) 24)
				(defq sealed (slice body 8 -1))
				(gcm-open key (cat iv (slice body 0 8))
					(cat (char-be seq 8) (char type) (char-be +tls_v12 2) (char-be (- (length sealed) 16) 2)) sealed)))
		((>= (length body) +aead_tag_size)
			(aead-open key (tls-nonce iv seq)
				(cat (char-be seq 8) (char type) (char-be +tls_v12 2) (char-be (- (length body) +aead_tag_size) 2)) body))))

(defun tls-open-record (state)
	; (tls-open-record state) -> :nil | (type data)
	;the next record that is not a change of cipher spec, opened with
	;the keys of the other side if it is sealed
	(defq got :nil)
	(while (and (not got) (defq rec (tls-record-read state)))
		(bind '(type body) rec)
		(cond
			((= type +tls_record_change)
				;of 1.2, what the other side sends from now is sealed
				(when (defq keys (. state :find :rnext))
					(. state :insert :rkeys keys)
					(. state :insert :rnext :nil)
					(. state :insert :rseq 0)))
			((and (. state :find :v12) (. state :find :rkeys))
				(setq got (if (defq data (tls-open12 state type body)) (list type data) (list +tls_record_bad ""))))
			((and (= type +tls_record_data) (. state :find :rkeys))
				(bind '(key iv) (. state :find :rkeys))
				(defq seq (. state :find :rseq)
					aad (cat (char +tls_record_data) (char-be +tls_v12 2) (char-be (length body) 2))
					inner (aead-open key (tls-nonce iv seq) aad body))
				(. state :insert :rseq (inc seq))
				(cond
					((not inner) (setq got (list +tls_record_bad "")))
					(:t ;the zeros after the type are padding
						(defq end (length inner))
						(while (and (> end 0) (= (code inner 1 (dec end)) 0)) (-- end))
						(setq got (if (> end 0) (list (code inner 1 (dec end)) (slice inner 0 (dec end))) (list +tls_record_bad ""))))))
			((setq got (list type body)))))
	got)

(defun tls-message (state)
	; (tls-message state) -> :nil | (type whole)
	;the next handshake message, from as many records as it takes, the
	;whole of it with its head, as the transcript has it
	(defq hbuf (. state :find :hbuf) ok :t)
	(while (and ok (or (< (length hbuf) 4) (< (length hbuf) (+ 4 (code-be hbuf 3 1)))))
		(defq rec (tls-open-record state))
		(if (and rec (= (first rec) +tls_record_handshake)) (setq hbuf (cat hbuf (second rec))) (setq ok :nil)))
	(cond
		(ok (defq whole (slice hbuf 0 (+ 4 (code-be hbuf 3 1))))
			(. state :insert :hbuf (slice hbuf (length whole) -1))
			(list (code whole 1 0) whole))
		(:t (. state :insert :hbuf hbuf) :nil)))

(defun tls-client-hello (host public random)
	; (tls-client-hello host public random) -> str
	(defq ext (cat
			;the server's name, so one of many on an address knows which
			(char-be +tls_ext_name 2) (tls-vec 2 (tls-vec 2 (cat (char +tls_name_host) (tls-vec 2 host))))
			;X25519, and for a server of 1.2 that has not got it P-256, its
			;points as they are
			(char-be +tls_ext_groups 2) (tls-vec 2 (tls-vec 2 (cat (char-be +tls_x25519 2) (char-be +tls_p256 2))))
			(char-be +tls_ext_points 2) (tls-vec 2 (tls-vec 1 (char +tls_points_plain)))
			;of 1.2, the keys made of the whole handshake, RFC 7627, and
			;no renegotiation, RFC 5746
			(char-be +tls_ext_ems 2) (tls-vec 2 "")
			(char-be +tls_ext_renego 2) (tls-vec 2 (tls-vec 1 ""))
			;the signatures it would take, when it checks them
			(char-be +tls_ext_sigs 2) (tls-vec 2 (tls-vec 2 (apply (const cat) (map (# (char-be %0 2)) +tls_sigs))))
			;TLS 1.3, then 1.2
			(char-be +tls_ext_versions 2) (tls-vec 2 (tls-vec 1 (cat (char-be +tls_v13 2) (char-be +tls_v12 2))))
			;its key share
			(char-be +tls_ext_share 2) (tls-vec 2 (tls-vec 2 (cat (char-be +tls_x25519 2) (tls-vec 2 public)))))
		body (cat (char-be +tls_v12 2) random (tls-vec 1 (random-bytes 32))
			(tls-vec 2 (apply (const cat) (map (# (char-be %0 2)) +tls_suites))) (tls-vec 1 (char +tls_compress_none)) (tls-vec 2 ext)))
	(cat (char +tls_client_hello) (tls-vec 3 body)))

(defun tls-server-hello (hello)
	; (tls-server-hello hello) -> :nil | (version suite random share ems)
	;what the server took of what was offered: TLS 1.3 and the one suite,
	;its X25519 share, or TLS 1.2 and a suite of it, and whether it makes
	;the keys of the whole handshake, ems. A HelloRetryRequest, a random of
	;a set value, is not taken: there is no other group to offer it. Nor a
	;server of 1.2 whose random says it has 1.3
	(when (and (>= (length hello) 42) (= (code hello 1 0) +tls_server_hello))
		;what the server sent, so no index past what is there. Of 1.2 the
		;extensions may not be there at all
		(defq at 4 random (slice hello (+ at 2) (+ at 34)) at (+ at 34) sid (code hello 1 at)
			at (+ at 1 sid) suite (code-be hello 2 at) at (+ at 3)
			ext_end (if (< (+ at 2) (length hello)) (min (length hello) (+ at 2 (code-be hello 2 at))) at) at (+ at 2)
			share :nil version +tls_v12 ems :nil)
		(while (<= (+ at 4) ext_end)
			(defq kind (code-be hello 2 at) len (code-be hello 2 (+ at 2)) data (slice hello (+ at 4) (min ext_end (+ at 4 len))))
			(case kind
				(+tls_ext_ems (setq ems :t))
				(+tls_ext_versions (if (>= (length data) 2) (setq version (code-be data 2 0))))
				(+tls_ext_share (and (>= (length data) 36) (= (code-be data 2 0) +tls_x25519) (= (code-be data 2 2) 32) (setq share (slice data 4 36)))))
			(setq at (+ at 4 len)))
		(cond
			((= version +tls_v13)
				(and (= suite +tls_chacha_13) share
					(nql random (hex-decode "CF21AD74E59A6111BE1D8C021E65B891C2A211167ABB8C5E079E09E2C8A8339C"))
					(list version suite random share ems)))
			((= version +tls_v12)
				(and (find suite +tls_suites_12)
					(not (find (slice random 24 32) (list (cat "DOWNGRD" (char 1)) (cat "DOWNGRD" (char 0)))))
					(list version suite random :nil ems))))))

(defun tls-scheme (scheme)
	; (tls-scheme scheme) -> :nil | (way hash_name)
	;a signature scheme of TLS 1.3 as lib/crypto/x509.inc has it
	(case scheme
		(+tls_sig_ecdsa_sha256 '(:ecdsa :sha256))
		(+tls_sig_ecdsa_sha384 '(:ecdsa :sha384))
		(+tls_sig_ecdsa_sha512 '(:ecdsa :sha512))
		(+tls_sig_pss_sha256 '(:pss :sha256))
		(+tls_sig_pss_sha384 '(:pss :sha384))
		(+tls_sig_pss_sha512 '(:pss :sha512))
		(+tls_sig_ed25519 '(:ed25519 :nil))
		;of 1.2 only, a ServerKeyExchange
		(+tls_sig_pkcs1_sha256 '(:pkcs1 :sha256))
		(+tls_sig_pkcs1_sha384 '(:pkcs1 :sha384))
		(+tls_sig_pkcs1_sha512 '(:pkcs1 :sha512))))

(defun tls-certificates (msg &optional v12)
	; (tls-certificates msg [v12]) -> (cert ...)
	;the certificates of a Certificate message, read, :nil for one that
	;does not read. Of 1.2 there is no context before them and nothing
	;after each
	;what the server sent, so no index past what is there
	(defq out (list) most (length msg) after (if v12 0 2))
	(when (> most 4)
		(defq at (if v12 4 (+ 5 (code msg 1 4))))
		(when (<= (+ at 3) most)
			(defq end (min most (+ at 3 (code-be msg 3 at))) at (+ at 3))
			(while (<= (+ at 3) end)
				(defq next (+ at 3 (code-be msg 3 at)))
				(cond
					((> (+ next after) end) (setq at end))
					(:t (push out (x509-parse (slice msg (+ at 3) next)))
						(setq at (if v12 next (+ next 2 (code-be msg 2 next)))))))))
	out)

(defun tls-verify (cert msg transcript)
	; (tls-verify cert msg transcript) -> :t | :nil
	;the server's CertificateVerify, a signature of the handshake so far by
	;the key of its certificate, RFC 8446 4.4.3
	(and cert (>= (length msg) 8)
		(defq way (tls-scheme (code-be msg 2 4)) len (code-be msg 2 6))
		;PKCS #1 v1.5 is of 1.2 only
		(nql (first way) :pkcs1)
		(= (length msg) (+ 8 len))
		(x509-sig-check (. cert :find :key_kind) (. cert :find :key) (first way) (second way)
			(cat (apply (const cat) (map! (lambda () " ") '() 0 64))
				"TLS 1.3, server CertificateVerify" (char 0) (sha256 transcript))
			(slice msg 8 -1))))

(defun tls-server-kx (msg cert crandom srandom)
	; (tls-server-kx msg cert crandom srandom) -> :nil | (group public)
	;the server's share of a ServerKeyExchange of 1.2, X25519 or P-256, if
	;it is signed, with both randoms, by the key of its certificate. cert
	;:nil, and it is not checked
	(when (and (>= (length msg) 8) (= (code msg 1 4) +tls_named_curve))
		(defq group (code-be msg 2 5) plen (code msg 1 7) at (+ 8 plen))
		(when (and (<= at (length msg))
				(or (and (= group +tls_x25519) (= plen 32)) (and (= group +tls_p256) (= plen 65))))
			(defq params (slice msg 4 at) share (list group (slice params 4 -1)))
			(cond
				((not cert) share)
				((and (>= (length msg) (+ at 4))
						(defq way (tls-scheme (code-be msg 2 at)) len (code-be msg 2 (+ at 2)))
						(= (length msg) (+ at 4 len))
						(x509-sig-check (. cert :find :key_kind) (. cert :find :key) (first way) (second way)
							(cat crandom srandom params) (slice msg (+ at 4) -1)))
					share)))))

(defun tls-handshake12 (state host transcript secret crandom sh)
	; (tls-handshake12 state host transcript secret crandom sh) -> :nil | :t
	;the rest of a handshake of TLS 1.2, RFC 5246 7.3, after the
	;ServerHello: the server's Certificate, its share signed, perhaps a
	;request for one of this side, which is sent none, and its done. Then
	;this side's share, the keys, a change of cipher spec and this side's
	;Finished, and the server's two, checked
	(bind '(version suite srandom share ems) sh)
	(defq certs :nil spub :nil asked :nil done :nil ok :t
		check (. state :find :check) gcm (find suite +tls_suites_gcm))
	(. state :insert :v12 :t)
	(. state :insert :aead (if gcm :gcm :chacha))
	(while (and ok (not done))
		(cond
			((not (defq got (tls-message state))) (setq ok :nil))
			(:t (setq transcript (cat transcript (second got)))
				(case (first got)
					(+tls_certificate (setq certs (tls-certificates (second got) :t))
						(when (defq why (if check (x509-chain-check certs host)))
							(. state :insert :why why)
							(setq ok :nil)))
					(+tls_server_kx (unless (setq spub (tls-server-kx (second got) (if check (first certs)) crandom srandom))
							(. state :insert :why "the server did not sign its share with its certificate's key")
							(setq ok :nil)))
					(+tls_asked (setq asked :t))
					(+tls_server_done (setq done :t))))))
	(when (and ok (not spub))
		(. state :insert :why "the server sent no share")
		(setq ok :nil))
	(when ok
		(bind '(group point) spub)
		(defq p256 (= group +tls_p256)
			kx (cat (char +tls_client_kx) (tls-vec 3 (tls-vec 1 (if p256 (ecdh-public *ecdsa_p256* secret) (x25519-public secret)))))
			pms (if p256 (ecdh-shared *ecdsa_p256* secret point) (x25519 secret point)))
		(unless pms
			(. state :insert :why "the server's share is not on its curve")
			(setq ok :nil)))
	(when ok
		(defq mine (if asked (cat (cat (char +tls_certificate) (tls-vec 3 (tls-vec 3 ""))) kx) kx)
			transcript (cat transcript mine)
			master (if ems (tls-prf pms "extended master secret" (sha256 transcript) 48)
				(tls-prf pms "master secret" (cat crandom srandom) 48))
			klen (if gcm +tls_gcm_key_size +aead_key_size) ilen (if gcm +tls_gcm_iv_size +aead_nonce_size)
			block (tls-prf master "key expansion" (cat srandom crandom) (* 2 (+ klen ilen)))
			ckey (slice block 0 klen) skey (slice block klen (* 2 klen))
			civ (slice block (* 2 klen) (+ (* 2 klen) ilen)) siv (slice block (+ (* 2 klen) ilen) -1)
			verify (tls-prf master "client finished" (sha256 transcript) 12)
			fin (cat (char +tls_finished) (tls-vec 3 verify)))
		(tls-record-write state +tls_record_handshake mine)
		(tls-record-write state +tls_record_change (char +tls_change_one))
		(. state :insert :wkeys (list (if gcm (gcm-key ckey) ckey) civ))
		(. state :insert :wseq 0)
		(tls-seal state +tls_record_handshake fin)
		(setq transcript (cat transcript fin))
		;the server's change of cipher spec, which the reading of records
		;acts on, then its Finished
		(. state :insert :rnext (list (if gcm (gcm-key skey) skey) siv))
		(cond
			((nand (defq got (tls-message state)) (= (first got) +tls_finished) (. state :find :rkeys))
				(. state :insert :why "the handshake did not finish")
				(setq ok :nil))
			((nql (slice (second got) 4 -1) (tls-prf master "server finished" (sha256 transcript) 12))
				(. state :insert :why "the server's Finished is not of this handshake")
				(setq ok :nil))))
	ok)

(defun tls-handshake13 (state host transcript secret share)
	; (tls-handshake13 state host transcript secret share) -> :nil | :t
	;the rest of a handshake of TLS 1.3, after the ServerHello
	(defq early (hkdf-extract "" +tls_zero32)
		hs (hkdf-extract (tls-label early "derived" +tls_empty_hash 32) (x25519 secret share))
		c_hs (tls-label hs "c hs traffic" (sha256 transcript) 32)
		s_hs (tls-label hs "s hs traffic" (sha256 transcript) 32)
		finished :nil ok :t)
	(. state :insert :rkeys (tls-keys s_hs))
	(. state :insert :rseq 0)
	;EncryptedExtensions, Certificate, CertificateVerify, into the
	;transcript, the certificates checked, and the handshake so far
	;signed by the first one's key. Then the server's Finished
	(defq certs :nil checked :nil)
	(while (and ok (not finished))
		(cond
			((not (defq got (tls-message state))) (setq ok :nil))
			((= (first got) +tls_certificate)
				(setq certs (tls-certificates (second got)) transcript (cat transcript (second got)))
				(when (defq why (if (. state :find :check) (x509-chain-check certs host)))
					(. state :insert :why why)
					(setq ok :nil)))
			((= (first got) +tls_verify)
				(cond
					((or (not (. state :find :check)) (tls-verify (first certs) (second got) transcript))
						(setq checked :t transcript (cat transcript (second got))))
					(:t (. state :insert :why "the server did not sign the handshake with its certificate's key")
						(setq ok :nil))))
			((= (first got) +tls_finished)
				(defq want (hmac-sha256 (tls-label s_hs "finished" "" 32) (sha256 transcript)))
				(cond
					((nql (slice (second got) 4 -1) want)
						(. state :insert :why "the server's Finished is not of this handshake")
						(setq ok :nil))
					((not checked)
						(. state :insert :why "the server sent no certificate it signed with")
						(setq ok :nil))
					(:t (setq finished :t transcript (cat transcript (second got))))))
			(:t (setq transcript (cat transcript (second got))))))
	(when ok
		(defq master (hkdf-extract (tls-label hs "derived" +tls_empty_hash 32) +tls_zero32)
			th (sha256 transcript)
			c_ap (tls-label master "c ap traffic" th 32) s_ap (tls-label master "s ap traffic" th 32)
			verify (hmac-sha256 (tls-label c_hs "finished" "" 32) th))
		;a change of cipher spec, as a client of 1.2 would, for boxes in the
		;way that look, and this side's Finished
		(tls-record-write state +tls_record_change (char +tls_change_one))
		(. state :insert :wkeys (tls-keys c_hs))
		(. state :insert :wseq 0)
		(tls-seal state +tls_record_handshake (cat (char +tls_finished) (tls-vec 3 verify)))
		(. state :insert :wkeys (tls-keys c_ap))
		(. state :insert :wseq 0)
		(. state :insert :rkeys (tls-keys s_ap))
		(. state :insert :rseq 0)
		:t))

(defun tls-handshake (state host)
	; (tls-handshake state host) -> :nil | :t
	(defq secret (random-bytes 32) crandom (random-bytes 32)
		hello (tls-client-hello host (x25519-public secret) crandom))
	(tls-record-write state +tls_record_handshake hello)
	(cond
		((nand (defq got (tls-message state)) (defq sh (tls-server-hello (second got)))) :nil)
		((= (first sh) +tls_v12)
			(tls-handshake12 state host (cat hello (second got)) secret crandom sh))
		((tls-handshake13 state host (cat hello (second got)) secret (elem-get sh 3)))))

(defun tls-fill (state)
	; (tls-fill state) -> :nil | str
	;what the server says next, a record of it. What it says about
	;itself after the handshake, a ticket, is read past
	(defq out :nil)
	(until (or out (. state :find :closed))
		(defq rec (tls-open-record state))
		(cond
			((not rec) (. state :insert :closed :t))
			((= (first rec) +tls_record_data) (setq out (second rec)))
			((= (first rec) +tls_record_alert) (. state :insert :closed :t))
			((= (first rec) +tls_record_bad) (. state :insert :closed :t))))
	out)

(defun tls-write (state data flush)
	; (tls-write state data flush)
	(defq at 0)
	(while (< at (length data))
		(defq part (slice data at (min (length data) (+ at +tls_record_most))))
		(tls-seal state +tls_record_data part)
		(setq at (+ at (length part)))))

;module
(export-symbols '(tls-handshake tls-fill tls-write tls-seal tls-label tls-keys tls-nonce tls-vec
		tls-scheme tls-certificates tls-verify tls-prf tls-client-hello tls-server-hello tls-server-kx tls-open12))
(env-pop)

;made after the module. In a function of a module a name put into a
;backquote, ,tls-fill, even ,(const tls-fill), is looked for as the
;function runs, and by then the module's own names are gone: the error
;that gives is put in the form, and a stream that calls it says nothing

;why the last (tls-open) gave :nil, and whether to ask who answers, :nil
;to ask, as the default
(defq *tls_why* :nil *tls_unchecked* :nil)

(defun tls-open (host port &optional unchecked)
	; (tls-open host port [unchecked]) -> :nil | (in out state)
	;a connection that is private between here and the host, which has
	;shown it is the host. unchecked :t, and who answers is not asked to
	;show it. :nil if not, (tls-why) says why
	(setd unchecked *tls_unchecked*)
	(setq *tls_why* "no connection")
	(when (defq raw (net-open-rpc host port))
		(defq state (Emap))
		(scatter state :raw raw :rin (first raw) :rout (second raw) :hbuf "" :rkeys :nil :wkeys :nil :closed :nil
			:check (not unchecked) :why "the handshake did not finish")
		(cond
			((tls-handshake state host)
				(setq *tls_why* :nil)
				(list (lisp-stream `(lambda () (,tls-fill ',state)))
					(lisp-stream '(lambda () :nil) :nil `(lambda (data flush) (,tls-write ',state data flush)))
					state))
			(:t (setq *tls_why* (. state :find :why))
				(net-close-rpc raw) :nil))))

(defun tls-why ()
	; (tls-why) -> :nil | str
	;why the last (tls-open) of this task gave :nil
	*tls_why*)

(defun tls-close (conn)
	; (tls-close conn)
	;a close told to the server, and the connection let go of
	(defq state (third conn))
	(unless (. state :find :closed)
		(catch (tls-seal state +tls_record_alert (cat (char +tls_warning) (char +tls_close_notify))) :t)
		(. state :insert :closed :t))
	(net-close-rpc (. state :find :raw)))
