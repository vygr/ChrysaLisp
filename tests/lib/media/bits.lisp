(report-header "Streams: bits, a str read a run of bits at a time, high bit first")
(import "lib/media/bits.inc")
(import "lib/media/huff.inc")
(import "lib/media/aac_tables.inc")

;the codes of a book, each at every place, are in tests/lib/media/huff

(defq bt_word 0xa50fc37e81 bt_bits 40 bt_most 25
	bt_str (apply (const cat) (map (const char) '(0xa5 0x0f 0xc3 0x7e 0x81)))
	bt_in (bits-of bt_str))

(defun bt-want (at n)
	; (bt-want at n) -> num
	;the n bits from at of the word
	(logand (>> bt_word (- bt_bits at n)) (dec (<< 1 n))))

(assert-list-eq "a new reader is at the first bit, runs one after another, it is at their end, and none are 0, and it is where it was, its str what it was given"
	(list bt_str 0 0xa 0x50 0xfc37e 0x81 bt_bits 0 bt_bits)
	(list (slice (bits-str bt_in) 0 (length bt_str)) (bits-at bt_in) (bits-get bt_in 4) (bits-get bt_in 8) (bits-get bt_in 20) (bits-get bt_in 8) (bits-at bt_in) (bits-get bt_in 0) (bits-at bt_in)))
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
(assert-list-eq "some skipped, and back" (list (bt-want 20 9) 0xa5) (list (bits-get (bits-skip (bits-seek bt_in 7) 13) 9) (bits-get (bits-skip (bits-seek bt_in 8) -8) 8)))
(assert-error "a str is no reader" (bits-get bt_str 1) "(media-bits-get reader n) wrong_types")
(assert-error "nor for a bit" (bits-1 bt_str) "(media-bits-1 reader) wrong_types")

;a reader read past the end of its str, or before its start, as a corrupt
;stream may make it, reads 0s, and not what is past the str
(defq bt_ones (bits-of (char -1 2)) bt_table (huff-table *aac_sf_book*) bt_zeros (bits-of (char 0 8)) bt_zero (bits-huff bt_zeros bt_table))
(assert-list-eq "the bits of a str, then 0s after it, far past it and before it, a code there is one of 0s, and the place is moved past them"
	(list 0xffff 0 0 1000025 0 bt_zero (+ 1000000 (bits-at bt_zeros)))
	(list (bits-get bt_ones 16) (bits-get bt_ones 16) (bits-get (bits-seek bt_ones 1000000) 25) (bits-at bt_ones) (bits-get (bits-seek bt_ones -1000) 8)
		(bits-huff (bits-seek bt_ones 1000000) bt_table) (bits-at bt_ones)))
