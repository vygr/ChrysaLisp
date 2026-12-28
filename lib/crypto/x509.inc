;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; X.509 certificates, RFC 5280, read and checked
;
; A certificate says that a key is the key of a name, and is signed by the
; one that says so, its issuer, whose own certificate is signed by its
; issuer, up to a root, a certificate kept by the machine as one to trust.
; A server sends its own and those between it and a root.
;
; (x509-parse der) -> :nil | cert, an Emap of what is wanted of it
; (x509-chain-check certs host [roots now]) -> :nil | why not
; (x509-sig-check kind key scheme hash_name data signature) -> :t | :nil
; (x509-roots) -> the roots the host keeps, read once a task
; (x509-root-file) -> :nil | path, the file they are read from
; (x509-issued? cert issuer [checked]) -> :t | :nil
; (x509-checked) -> the pairs whose signatures were found good, kept
;
; A certificate is DER: each thing a tag, a length, and what is in it,
; which may be more such things. Only what is needed is read: the names,
; the dates, the key, the names it is for, whether it may issue others,
; and the signature, which is checked with lib/crypto/ecdsa.inc,
; lib/crypto/rsa.inc or lib/crypto/ed25519.inc. What a server sends is
; not to be trusted till it is checked, so no index is taken past what is
; there.
;
; Whether an issuer signed a certificate does not change, so a pair of
; them found signed is remembered, by the hash of the two, here and in a
; file kept, lib/crypto/x509_checked: a server met again is checked by its
; names and dates, and its handshake's signature, not again by those of
; its chain. That file is as much to be trusted as the tree's code.
;
; NOT DONE: whether a certificate has been revoked, the constraints on the
; names an issuer may issue for, the uses a key is limited to, and the
; length of path an issuer allows below it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./ecdsa.inc")
(import "./rsa.inc")
(import "./ed25519.inc")
(import "././text/base64.inc")
(import "././date/date.inc")

;module
(env-push)

;the tags of DER that are asked for, a BOOLEAN, a BIT STRING, an OBJECT
;IDENTIFIER, a GeneralizedTime and a SEQUENCE; the [0] and [3] of a
;certificate, its version and its extensions; and the [2] of a name it is
;for, a name of DNS
(defq +der_boolean 0x01 +der_bits 0x03 +der_oid 0x06 +der_time 0x18 +der_sequence 0x30
	+x509_version 0xa0 +x509_extensions 0xa3 +x509_name_dns 0x82)

;the identifiers asked for: the kinds of key, RSA, one of a curve, which,
;and Ed25519, which is its signature too; the extensions of the names it
;is for and of whether it may issue; and the ways to sign
(defq +oid_rsa "1.2.840.113549.1.1.1" +oid_ec "1.2.840.10045.2.1"
	+oid_p256 "1.2.840.10045.3.1.7" +oid_p384 "1.3.132.0.34" +oid_ed25519 "1.3.101.112"
	+oid_names "2.5.29.17" +oid_issues "2.5.29.19"
	+oid_pkcs1_sha256 "1.2.840.113549.1.1.11" +oid_pkcs1_sha384 "1.2.840.113549.1.1.12"
	+oid_pkcs1_sha512 "1.2.840.113549.1.1.13" +oid_ecdsa_sha256 "1.2.840.10045.4.3.2"
	+oid_ecdsa_sha384 "1.2.840.10045.4.3.3" +oid_ecdsa_sha512 "1.2.840.10045.4.3.4")

;where the hosts keep their roots, the first found is read. Windows keeps
;none in a file: there it is the one Git for Windows has, in one of three
;places by how old it is, and those first, as only an administrator may
;write there, where anyone may make a C:\etc
(defq +x509_root_files ''("/etc/ssl/cert.pem" "/etc/ssl/certs/ca-certificates.crt"
		"/etc/pki/tls/certs/ca-bundle.crt")
	+x509_windows_files ''("C:/Program Files/Git/usr/ssl/cert.pem"
		"C:/Program Files/Git/mingw64/etc/ssl/certs/ca-bundle.crt"
		"C:/Program Files/Git/mingw64/ssl/certs/ca-bundle.crt")
	*x509_roots* :nil
	;the pairs found signed, kept, and how many before the file starts again
	+x509_checked_file "lib/crypto/x509_checked" +x509_checked_max 4096 *x509_checked* :nil)

(defun der-at (data at)
	; (der-at data at) -> :nil | (tag start end head)
	;the thing of DER at a place: its tag, where what is in it starts and
	;ends, and where its head starts, at
	(when (< (inc at) (length data))
		(defq tag (code data 1 at) len (code data 1 (inc at)) start (+ at 2))
		(when (>= len 0x80)
			(defq n (logand len 0x7f))
			(setq len (if (and (<= 1 n 4) (<= (+ start n) (length data)))
					(reduce! (# (+ (<< %0 8) (code data 1 (+ start (!))))) '() 0 0 n)
					-1) start (+ start n)))
		(and (>= len 0) (<= (+ start len) (length data)) (list tag start (+ start len) at))))

(defun der-kids (data from to)
	; (der-kids data from to) -> ((tag start end head) ...)
	;the things one after the other from one place to another
	(defq out (list) at from)
	(while (and (< at to) (defq item (der-at data at)) (<= (third item) to))
		(push out item)
		(setq at (third item)))
	out)

(defun der-in (data item)
	; (der-in data item) -> ((tag start end head) ...)
	;the things inside a thing
	(der-kids data (second item) (third item)))

(defun der-bytes (data item)
	; (der-bytes data item) -> str
	;what is in a thing, without its head
	(slice data (second item) (third item)))

(defun der-whole (data item)
	; (der-whole data item) -> str
	;a thing with its head, as it was signed
	(slice data (elem-get item 3) (third item)))

(defun der-oid (byte_data)
	; (der-oid byte_data) -> str
	;an object identifier as it is written, 1.2.840.10045.2.1
	(cond
		((empty? byte_data) "")
		(:t (defq top (code byte_data 1 0) parts (list (str (/ top 40)) (str (% top 40))) v 0)
			(each! (lambda (c)
					(setq v (logior (<< v 7) (logand (code c) 0x7f)))
					(when (< (code c) 0x80)
						(push parts (str v))
						(setq v 0))) (list byte_data) 1 -1)
			(join parts "."))))

(defun x509-digits (text from to)
	; (x509-digits text from to) -> num
	(reduce! (# (+ (* %0 10) (- (code %1) 48))) (list text) 0 from to))

(defun x509-time (data item)
	; (x509-time data item) -> seconds
	;a time of UTCTime, YYMMDDHHMMSSZ, the years 1950 to 2049, or of
	;GeneralizedTime, YYYYMMDDHHMMSSZ, as seconds from 1970
	;0, long ago, if it is too short to be a time
	(defq text (der-bytes data item) at (if (= (first item) +der_time) 4 2))
	(cond
		((< (length text) (+ at 10)) 0)
		(:t (defq year (x509-digits text 0 at))
			(if (= at 2) (setq year (+ year (if (< year 50) 2000 1900))))
			(+ (* (days-from-civil year (dec (x509-digits text at (+ at 2))) (x509-digits text (+ at 2) (+ at 4))) 86400)
				(* (x509-digits text (+ at 4) (+ at 6)) 3600) (* (x509-digits text (+ at 6) (+ at 8)) 60)
				(x509-digits text (+ at 8) (+ at 10))))))

(defun x509-bits (data item)
	; (x509-bits data item) -> str
	;what a BIT STRING has, after the byte of how many bits are not used
	(if (< (second item) (third item)) (slice data (inc (second item)) (third item)) ""))

(defun x509-key (cert data spki)
	; (x509-key cert data spki) -> cert
	;the kind of key, :rsa :p256 :p384 :ed25519, and the key. Of RSA, its
	;n and e
	(defq parts (der-in data spki))
	(when (and (= (length parts) 2) (= (first (second parts)) +der_bits) (nempty? (der-in data (first parts))))
		(defq alg (der-in data (first parts)) bits (x509-bits data (second parts))
			oid (der-oid (der-bytes data (first alg)))
			param (and (> (length alg) 1) (= (first (second alg)) +der_oid) (der-oid (der-bytes data (second alg)))))
		(cond
			((eql oid +oid_rsa)
				(when (and (defq seq (der-at bits 0)) (= (length (defq der_ints (der-in bits seq))) 2))
					(. cert :insert :key_kind :rsa)
					(. cert :insert :key (list (der-bytes bits (first der_ints)) (der-bytes bits (second der_ints))))))
			((eql oid +oid_ec)
				(. cert :insert :key_kind (cond ((eql param +oid_p256) :p256) ((eql param +oid_p384) :p384)))
				(. cert :insert :key bits))
			((eql oid +oid_ed25519)
				(. cert :insert :key_kind :ed25519)
				(. cert :insert :key bits))))
	cert)

(defun x509-extensions (cert data item)
	; (x509-extensions cert data item) -> cert
	;the names it is for, and whether it may issue others
	(when (defq seq (first (der-in data item)))
		(each (lambda (ext)
				;its name, critical or not, and the value, an OCTET STRING of
				;the DER of what it says
				(defq kids (der-in data ext) oid (der-oid (der-bytes data (first kids)))
					value (der-bytes data (elem-get kids (dec (length kids)))) inner (der-at value 0))
				(cond
					((or (< (length kids) 2) (not inner)))
					((eql oid +oid_names)
						(. cert :insert :names (map (# (der-bytes value %0))
								(filter (# (= (first %0) +x509_name_dns)) (der-in value inner)))))
					((eql oid +oid_issues)
						(defq flags (der-in value inner))
						(. cert :insert :ca (and (nempty? flags) (= (first (first flags)) +der_boolean)
								(< (second (first flags)) (third (first flags)))
								(/= (code value 1 (second (first flags))) 0))))))
			(der-in data seq)))
	cert)

(defun x509-parse (der)
	; (x509-parse der) -> :nil | cert
	;:der :tbs, what was signed, :sig_alg :sig :issuer :subject, as
	;their DER, :from :until in seconds, :key_kind :key :names :ca
	(when (and (defq top (der-at der 0)) (= (first top) +der_sequence)
			(= (length (defq parts (der-in der top))) 3)
			(= (first (first parts)) +der_sequence) (= (first (third parts)) +der_bits))
		(defq fields (der-in der (first parts)) alg (der-in der (second parts)))
		;the version, [0], is there in a version 3
		(and (nempty? fields) (= (first (first fields)) +x509_version) (setq fields (slice fields 1 -1)))
		(when (and (>= (length fields) 6) (nempty? alg))
			(bind '(& & issuer validity subject spki) (slice fields 0 6))
			(defq cert (Emap) times (der-in der validity))
			(when (= (length times) 2)
				(scatter cert :der der :tbs (der-whole der (first parts))
					:sig_alg (der-oid (der-bytes der (first alg))) :sig (x509-bits der (third parts))
					:issuer (der-whole der issuer) :subject (der-whole der subject)
					:from (x509-time der (first times)) :until (x509-time der (second times))
					:key_kind :nil :key :nil :names (list) :ca :nil)
				(x509-key cert der spki)
				(each! (# (if (= (first %0) +x509_extensions) (x509-extensions cert der %0))) (list fields) 6 -1)
				cert))))

(defun x509-pem (stream)
	; (x509-pem stream) -> (der ...)
	;the certificates of a PEM file, each between its BEGIN and END lines
	(defq out (list) lines :nil)
	(lines! (lambda (line)
			(cond
				((starts-with "-----BEGIN CERTIFICATE" line) (setq lines (list)))
				((starts-with "-----END CERTIFICATE" line)
					(task-slice)
					(and lines (defq der (base64-decode (apply (const cat) lines))) (push out der))
					(setq lines :nil))
				(lines (push lines line)))
			:nil)
		stream)
	out)

(defun x509-root-file ()
	; (x509-root-file) -> :nil | path
	;the file the host's roots are read from, the first there is
	(some (# (and (/= (age %0) 0) %0))
		(if (eql (os) 'Windows) (cat +x509_windows_files +x509_root_files) +x509_root_files)))

(defun x509-roots ()
	; (x509-roots) -> (cert ...)
	;the roots the host keeps, read the first time they are wanted
	(unless *x509_roots*
		(setq *x509_roots* (list))
		(when (defq file (x509-root-file))
			(each (# (task-slice) (if (defq cert (x509-parse %0)) (push *x509_roots* cert)))
				(x509-pem (file-stream file)))))
	*x509_roots*)

(defun x509-alg (oid)
	; (x509-alg oid) -> :nil | (scheme hash_name)
	;how a certificate is signed, from the identifier of the way
	(cond
		((eql oid +oid_pkcs1_sha256) '(:pkcs1 :sha256))
		((eql oid +oid_pkcs1_sha384) '(:pkcs1 :sha384))
		((eql oid +oid_pkcs1_sha512) '(:pkcs1 :sha512))
		((eql oid +oid_ecdsa_sha256) '(:ecdsa :sha256))
		((eql oid +oid_ecdsa_sha384) '(:ecdsa :sha384))
		((eql oid +oid_ecdsa_sha512) '(:ecdsa :sha512))
		((eql oid +oid_ed25519) '(:ed25519 :nil))))

(defun x509-sig-check (kind key scheme hash_name data signature)
	; (x509-sig-check kind key scheme hash_name data signature) -> :t | :nil
	;a signature of data by a key, signed one of the ways, scheme :pkcs1,
	;:pss, :ecdsa, :ed25519, with a hash, as a certificate or TLS has it
	(cond
		((eql scheme :ed25519) (and (eql kind :ed25519) (ed25519-verify key data signature)))
		((not (defq digest (rsa-hash hash_name data))) :nil)
		((eql scheme :pkcs1) (and (eql kind :rsa) (rsa-verify-pkcs1 (first key) (second key) hash_name digest signature)))
		((eql scheme :pss) (and (eql kind :rsa) (rsa-verify-pss (first key) (second key) hash_name digest signature)))
		((eql scheme :ecdsa)
			;two INTEGERs, r and s, in a SEQUENCE
			(and (defq curve (cond ((eql kind :p256) *ecdsa_p256*) ((eql kind :p384) *ecdsa_p384*)))
				(defq seq (der-at signature 0)) (= (first seq) +der_sequence)
				(= (length (defq der_ints (der-in signature seq))) 2)
				(ecdsa-verify curve key digest (der-bytes signature (first der_ints)) (der-bytes signature (second der_ints)))))))

(defun x509-signed? (cert issuer)
	; (x509-signed? cert issuer) -> :t | :nil
	;is cert issued by issuer: named so, and its signature that of the
	;issuer's key
	(and (eql (. cert :find :issuer) (. issuer :find :subject))
		(defq alg (x509-alg (. cert :find :sig_alg)))
		(x509-sig-check (. issuer :find :key_kind) (. issuer :find :key) (first alg) (second alg)
			(. cert :find :tbs) (. cert :find :sig))))

(defun x509-checked ()
	; (x509-checked) -> Fset
	;the pairs of a certificate and its issuer found signed, read from the
	;file kept the first time they are wanted in a task. One of too many
	;starts again
	(unless *x509_checked*
		(setq *x509_checked* (Fset 101))
		(when (defq in (file-stream +x509_checked_file))
			(defq n 0)
			(lines! (lambda (line)
					(when (= (length line) 44) (. *x509_checked* :insert line) (++ n))
					:nil)
				in)
			(when (> n +x509_checked_max)
				(setq *x509_checked* (Fset 101))
				(file-stream +x509_checked_file +file_open_write))))
	*x509_checked*)

(defun x509-issued? (cert issuer &optional checked)
	; (x509-issued? cert issuer [checked]) -> :t | :nil
	;(x509-signed?) of a pair checked once: found signed it is put in
	;checked, an Fset, or if none is given the ones kept, (x509-checked),
	;and their file
	(and (eql (. cert :find :issuer) (. issuer :find :subject))
		(defq key (base64-encode (sha256 (cat (. cert :find :der) (. issuer :find :der))))
			seen (ifn checked (x509-checked)))
		(or (. seen :find key)
			(when (x509-signed? cert issuer)
				(. seen :insert key)
				(and (not checked) (defq out (file-stream +x509_checked_file +file_open_append))
					(write-line out key) (stream-flush out))
				:t))))

(defun x509-host? (cert host)
	; (x509-host? cert host) -> :t | :nil
	;is the certificate for the host, by one of its names, a name that
	;starts *. for any one name more in front of the rest
	(setq host (to-lower host))
	(some (lambda (name)
			(setq name (to-lower name))
			(or (eql name host)
				(and (starts-with "*." name) (defq dot (find "." host))
					(eql (slice host dot -1) (slice name 1 -1)))))
		(. cert :find :names)))

(defun x509-chain-check (certs host &optional roots now checked)
	; (x509-chain-check certs host [roots now checked]) -> :nil | why not
	;:nil if the first of certs is for the host, each is issued by the
	;next, up to one issued by a root, or a root, and each is in date.
	;The signatures of pairs found signed before, in checked or those kept,
	;are not checked again
	(setd roots (x509-roots) now (/ (pii-time) +second))
	(defq why :nil done :nil at 0)
	(cond
		((or (empty? certs) (some (# (not %0)) certs)) (setq why "a certificate that does not read"))
		((empty? roots) (setq why (cat "no roots, the host keeps none where they are looked for"
				(if (eql (os) 'Windows) ", install Git for Windows, which has them" ""))))
		((not (x509-host? (first certs) host)) (setq why (cat "the certificate is not for " host))))
	(while (and (not why) (not done))
		(defq cert (elem-get certs at))
		(cond
			((> at 8) (setq why "too many between it and a root"))
			((not (<= (. cert :find :from) now (. cert :find :until)))
				(setq why (cat "out of date, " (str at) " up from the server's")))
			((and (> at 0) (not (. cert :find :ca)))
				(setq why "issued by one that may not issue"))
			((some (# (eql (. %0 :find :der) (. cert :find :der))) roots)
				(setq done :t))
			((some (# (and (<= (. %0 :find :from) now (. %0 :find :until)) (x509-issued? cert %0 checked))) roots)
				(setq done :t))
			((and (< (inc at) (length certs)) (x509-issued? cert (elem-get certs (inc at)) checked))
				(++ at))
			(:t (setq why "not issued by a root, nor by the next sent"))))
	why)

;module
(export-symbols '(x509-parse x509-pem x509-root-file x509-roots x509-sig-check x509-signed? x509-issued? x509-checked x509-host?
		x509-chain-check der-at der-in der-bytes der-oid *x509_roots* *x509_checked*))
(env-pop)
