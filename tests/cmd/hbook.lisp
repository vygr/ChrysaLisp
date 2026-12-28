(report-header "hbook: how often each token is in the files, and a codebook of it")
(import "lib/task/pipe.inc")
(import "lib/streams/huffman.inc")

(defun hb-freqs (cmdline)
	; (hb-freqs cmdline) -> ((token count) ...), the tokens in order
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(defq pairs (list))
	(. (tree-load (string-stream (join out ""))) :each (# (push pairs (list %0 %1))))
	(sort pairs (# (- (first %0) (first %1)))))

;files of this run's own, by its pid
(defq hb_base (cat "tests/scratch/test_hbook_" (str (pii-pid)) "_") hb_a (cat hb_base "a")
	hb_b (cat hb_base "b") hb_book (cat hb_base "book"))
(save "aab" hb_a)
(save "bc" hb_b)

;(huffman-freqs) of a file is what is told of it, of two the sum
(defun hb-of (&rest texts)
	(defq freqs :nil)
	(each (# (setq freqs (huffman-freqs (string-stream %0) 8 (ifn freqs (fill (nums) 256 0))))) texts)
	(filter (# (> (second %0) 0)) (map (# (list (!) %0)) freqs)))
(assert-list-eq "one file" (hb-of "aab") (hb-freqs (cat "hbook " hb_a)))
(assert-list-eq "two, each a job, the counts added" '((97 2) (98 2) (99 1))
	(filter (# (<= 97 (first %0) 99)) (hb-freqs (cat "hbook -j 1 -c " hb_book " " hb_a " " hb_b))))
(defq hb_read (huffman-read-book (file-stream hb_book)))
(assert-eq "the codebook is of tokens of 8 bits" 8 (first hb_read))
(assert-true "what is there oftener has no longer a code"
	(<= (elem-get (second hb_read) 97) (elem-get (second hb_read) 99)))
(assert-true "and each has one" (every (# (> (elem-get (second hb_read) %0) 0)) '(97 98 99)))

(each (const pii-remove) (list hb_a hb_b hb_book))
