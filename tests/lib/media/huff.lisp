(report-header "Streams: huff, a Huffman book as a table, each code read back by native code")

(import "lib/media/huff.inc")
(import "lib/media/aac_tables.inc")

(defq hf_read (ffi "lib/media/media_huff"))

(defun hf-code (n v shift)
	;a code of n bits, v, shift bits in, the rest of the bytes 1s, and 32
	;bytes more as lib/media/bits.inc puts after a str, of 1s here
	(defq bits (+ shift n) byte_count (/ (+ bits 7) 8)
		;the code high in the bits, 1s before and after it
		word (logior (<< (dec (<< 1 shift)) (- (* byte_count 8) shift))
			(<< v (- (* byte_count 8) bits))
			(dec (<< 1 (- (* byte_count 8) bits)))))
	(cat (apply (const cat) (map! (# (char (logand (>> word (* 8 (- byte_count 1 (!)))) 0xff))) '() 0 byte_count))
		(const (cat (char -1 8) (char -1 8) (char -1 8) (char -1 8)))))

;every code of each of the books of AAC, at each of 8 places in a byte, reads
;back as what it stands for, its bits taken
(assert-list-eq "the codes of each book, the scale factors' first, that at some place in a byte do not" (fill (list) (inc (length *aac_books*)) 0) (map (lambda (book)
		(defq table (huff-table book) bad 0)
		(each (lambda ((n v))
				(defq sym (!))
				(each! (lambda () (defq got (hf_read (hf-code n v (!)) (!) table))
						(if (or (/= (>> got 32) sym) (/= (logand got 0xffffffff) (+ (!) n))) (++ bad))) '() 0 8))
			(partition book 2))
		bad) (cat (list *aac_sf_book*) *aac_books*)))
