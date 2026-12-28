(report-header "Streams: bits, a str read a run of bits at a time, high bit first")
(import "lib/media/bits.inc")

;reads past either end, and the codes of a book, are in tests/lib/media/huff

(defq bt_word 0xa50fc37e81 bt_bits 40 bt_most 25
	bt_str (apply (const cat) (map (const char) '(0xa5 0x0f 0xc3 0x7e 0x81)))
	bt_in (bits-of bt_str))

(defun bt-want (at n)
	; (bt-want at n) -> num
	;the n bits from at of the word
	(logand (>> bt_word (- bt_bits at n)) (dec (<< 1 n))))

(assert-eq "a new reader is at the first bit" 0 (bits-at bt_in))
(assert-eq "its str is what it was given, and more" bt_str (slice (bits-str bt_in) 0 (length bt_str)))
(assert-list-eq "runs one after another" (list 0xa 0x50 0xfc37e 0x81)
	(list (bits-get bt_in 4) (bits-get bt_in 8) (bits-get bt_in 20) (bits-get bt_in 8)))
(assert-eq "and it is at their end" bt_bits (bits-at bt_in))
(assert-list-eq "none are 0, and it is where it was" (list 0 bt_bits) (list (bits-get bt_in 0) (bits-at bt_in)))
(assert-eq "every run of 0 to 25 from every bit of a byte" 0 (progn
	(defq bt_bad 0)
	(each! (lambda ()
			(defq at (!))
			(each! (# (if (/= (bits-get (bits-seek bt_in at) (!)) (bt-want at (!))) (++ bt_bad)))
				'() 0 (inc bt_most)))
		'() 0 8)
	bt_bad))
(assert-list-eq "a bit at a time" '(1 0 1 0 0 1 0 1) (progn
	(bits-seek bt_in 0)
	(map! (# (bits-1 bt_in)) '() 0 8)))
(assert-eq "some skipped" (bt-want 20 9) (bits-get (bits-skip (bits-seek bt_in 7) 13) 9))
(assert-eq "and back" 0xa5 (bits-get (bits-skip (bits-seek bt_in 8) -8) 8))
(assert-error "a str is no reader" (bits-get bt_str 1) "(media-bits-get reader n) wrong_types")
(assert-error "nor for a bit" (bits-1 bt_str) "(media-bits-1 reader) wrong_types")
