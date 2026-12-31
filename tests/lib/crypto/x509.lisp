(report-header "Crypto: X.509, certificates read and a chain of them checked, made by OpenSSL")

(import "lib/crypto/x509.inc")

;a root of P-384 that signs with SHA-384 an issuer of RSA 2048, that signs
;with SHA-256 a certificate of P-256 for test.example and *.wild.example,
;and one for the same that was in date only in 2020
(defun tx-cert (name) (x509-parse (first (x509-pem (file-stream (cat "tests/crypto/data/x509_" name ".pem"))))))
(defq tx_root (tx-cert "root") tx_issuer (tx-cert "issuer") tx_leaf (tx-cert "leaf") tx_old (tx-cert "old")
	tx_2030 1893456000)

(assert-eq "the kinds of key" "(:p384 :rsa :p256)" (str (map (# (. %0 :find :key_kind)) (list tx_root tx_issuer tx_leaf))))
(assert-eq "which may issue" "(:t :t :nil)" (str (map (# (if (. %0 :find :ca) :t :nil)) (list tx_root tx_issuer tx_leaf))))
(assert-eq "the names it is for" "(\qtest.example\q \q*.wild.example\q)" (str (. tx_leaf :find :names)))
(assert-list-eq "from and until, GeneralizedTime past 2049, and a UTCTime" '(1792011960 4816011960 1577836800)
	(list (. tx_leaf :find :from) (. tx_leaf :find :until) (. tx_old :find :from)))
;the year of a UTCTime is two digits, 50 on is of the century before; one too
;short is long ago. The certificate is the old one, its 32 bytes of the two
;times written over, a time cut short with a null after it to fill the place
(defun tx-timed (validity)
	(defq der (. tx_old :find :der) at (first (first (first (substr der "\x30\x1e\x17\x0d"))))
		cert (x509-parse (cat (slice der 0 at) validity (slice der (+ at 32) -1))))
	(list (. cert :find :from) (. cert :find :until)))
(assert-list-eq "years 49 and 50 of a UTCTime" '(2493072000 -631152000)
	(tx-timed "\x30\x1e\x17\x0d490101000000Z\x17\x0d500101000000Z"))
(assert-list-eq "a time cut short is long ago" '(1577836800 0)
	(tx-timed "\x30\x1c\x17\x0d200101000000Z\x17\x0b20010100000\x05\x00"))
(assert-eq "how it is signed" "1.2.840.113549.1.1.11" (. tx_leaf :find :sig_alg))
(assert-true "the root signed itself" (x509-signed? tx_root tx_root))
(assert-true "RSA by P-384 and SHA-384" (x509-signed? tx_issuer tx_root))
(assert-true "P-256 by RSA and SHA-256" (x509-signed? tx_leaf tx_issuer))
(assert-true "not by the root" (not (x509-signed? tx_leaf tx_root)))

(defq tx_roots (list tx_root)
	;the pairs found signed, this file's own, not those the tree keeps
	tx_checked (Fset 11))
(assert-eq "a chain up to the root" :nil (x509-chain-check (list tx_leaf tx_issuer) "test.example" tx_roots tx_2030 tx_checked))
(assert-eq "and with the root sent too" :nil (x509-chain-check (list tx_leaf tx_issuer tx_root) "test.example" tx_roots tx_2030 tx_checked))
(assert-eq "a name of the wildcard" :nil (x509-chain-check (list tx_leaf tx_issuer) "Any.Wild.Example" tx_roots tx_2030 tx_checked))
(assert-true "but one name, not two" (x509-chain-check (list tx_leaf tx_issuer) "a.b.wild.example" tx_roots tx_2030 tx_checked))
(assert-true "nor none" (x509-chain-check (list tx_leaf tx_issuer) "wild.example" tx_roots tx_2030 tx_checked))
(assert-true "nor another host" (x509-chain-check (list tx_leaf tx_issuer) "example.com" tx_roots tx_2030 tx_checked))
(assert-true "not without the one between" (x509-chain-check (list tx_leaf) "test.example" tx_roots tx_2030 tx_checked))
(assert-true "nor with no root" (x509-chain-check (list tx_leaf tx_issuer) "test.example" (list tx_old) tx_2030 tx_checked))
(assert-true "nor before it was made" (x509-chain-check (list tx_leaf tx_issuer) "test.example" tx_roots 1700000000 tx_checked))
(assert-true "nor out of date" (x509-chain-check (list tx_old tx_issuer) "test.example" tx_roots tx_2030 tx_checked))
(assert-true "nor in 2020 when it was, its issuer was not yet" (x509-chain-check (list tx_old tx_issuer) "test.example" tx_roots 1590000000 tx_checked))
(defq tx_noca (tx-cert "issuer"))
(. tx_noca :insert :ca :nil)
(assert-eq "nor one whose issuer may not issue" "issued by one that may not issue"
	(x509-chain-check (list tx_leaf tx_noca) "test.example" tx_roots tx_2030 tx_checked))

;a byte of what was signed changed, and it is no longer signed
(defq tx_der (. tx_leaf :find :der) tx_at (- (length tx_der) 300)
	tx_bad (x509-parse (cat (slice tx_der 0 tx_at) (char (logxor (code tx_der 1 tx_at) 1)) (slice tx_der (inc tx_at) -1))))
(assert-true "a byte changed, it still reads" tx_bad)
(assert-true "and is not signed" (not (x509-signed? tx_bad tx_issuer)))
(assert-true "nor does what is not DER read" (not (x509-parse "not a certificate")))

;a pair found signed is remembered, and not checked again: a certificate
;whose signature is spoilt, but whose bytes are the same, is taken as
;signed by a set that has its pair, and not by one that has not
(defq tx_two (Fset 11))
(x509-chain-check (list tx_leaf tx_issuer) "test.example" tx_roots tx_2030 tx_two)
(assert-eq "its two pairs remembered" 2 (. tx_two :size))
(defq tx_spoilt (x509-parse (. tx_leaf :find :der)))
(. tx_spoilt :insert :sig (cat "x" (slice (. tx_leaf :find :sig) 1 -1)))
(assert-eq "a pair remembered is not checked again" :nil
	(x509-chain-check (list tx_spoilt tx_issuer) "test.example" tx_roots tx_2030 tx_two))
(assert-true "one not remembered is" (x509-chain-check (list tx_spoilt tx_issuer) "test.example" tx_roots tx_2030 (Fset 11)))
(assert-true "nor a pair not signed remembered" (not (x509-issued? tx_bad tx_issuer (defq tx_none (Fset 11)))))
(assert-eq "so none put there" 0 (. tx_none :size))
(assert-true "nor one named for another issuer" (not (x509-issued? tx_leaf tx_root tx_two)))

;the host's own roots, where it keeps them
(when (x509-root-file)
	(assert-true "and nearly all of a kind of key known here" (> (length (filter (# (. %0 :find :key_kind)) (x509-roots))) 50)))
