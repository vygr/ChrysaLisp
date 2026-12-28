;a Huffman book held to what every one of a standard is, for the modules of
;the tables of a sound, tests/lib/media/

(defun huff-whole? (codes)
	; (huff-whole? (length code ...)) -> :t | :nil
	;each code, high in as many bits as the longest has, is where a run of
	;them begins, those that begin with it. In order each run begins where
	;the last ended, from 0 to all there are: no code begins another, and
	;no bits are of none
	(defq pairs (partition codes 2) most (reduce (# (max %0 (first %1))) pairs 0) at 0)
	(and (every (lambda ((from size)) (when (= from at) (setq at (+ at size)) :t))
			(sort (map (lambda ((n v)) (list (<< v (- most n)) (<< 1 (- most n)))) pairs)
				(# (- (first %0) (first %1)))))
		(= at (<< 1 most))))
