(report-header "huff: a file by a Huffman code of its own, or by that of a book")
(import "lib/task/pipe.inc")

(defun hu-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq hu_base (cat "tests/scratch/test_huff_" (str (pii-pid)) "_") hu_none (cat hu_base "none")
	hu_file (cat hu_base "text") hu_book (cat hu_base "book")
	hu_text (apply (const cat) (map! (const (# "the quick brown fox jumps over the lazy dog\n")) '() 0 20)))
(save hu_text hu_file)
(hu-out (cat "hbook -c " hu_book " " hu_file))

(assert-eq "the first byte is how many bits a token is" 8 (code (first (hu-out (cat "huff " hu_file)))))
(assert-eq "-t: as asked for" 4 (code (first (hu-out (cat "huff -t 4 " hu_file)))))
(assert-eq "tokens of 4 bits, there and back" hu_text (hu-out (cat "huff -t 4 " hu_file " | unhuff")))
;28 characters, so 5 bits each would do, of 8, and the code of the file with
;it is shorter than those would be
(assert-true "a text is smaller" (< (length (hu-out (cat "huff " hu_file))) (/ (* (length hu_text) 3) 4)))
(assert-eq "by a book, there and back" hu_text
	(hu-out (cat "huff -c " hu_book " " hu_file " | unhuff -c " hu_book)))
(assert-true "by a book no code is written, so it is shorter"
	(< (length (hu-out (cat "huff -c " hu_book " " hu_file))) (length (hu-out (cat "huff " hu_file)))))
(assert-eq "a book that is not there is said" (cat "huff: no codebook " hu_none "\n")
	(hu-out (cat "huff -c " hu_none " " hu_file)))

(each (const pii-remove) (list hu_file hu_book))
