(report-header "Copying of memory: every length and place about the sizes it moves at once")

(defq mm_text (apply (const cat) (map! (# (char (+ 33 (% (* (!) 7) 90)))) '() 0 200)))
(defun mm-same? (from len)
	;a part of a str copied out and put together of its characters is the same
	(defq part (slice mm_text from (+ from len)) same (= (length part) len))
	(and same (every (# (eql %0 (elem-get mm_text (+ from (!))))) part)))
(assert-list-eq "from every place in 8 bytes, of 0 to 40 bytes" '()
	(filter (lambda ((from len)) (not (mm-same? from len)))
		(reduce (lambda (out from) (each (# (push out (list from %0))) (map! (const !) '() 0 41)) out) '(0 1 2 3 4 5 6 7) (list))))
(assert-list-eq "and of the lengths about 64 and 128" '() (filter (# (not (mm-same? 3 %0))) '(63 64 65 127 128 129 191)))
;copied to every place, and what is about it is as it was: against lists of
;the characters, which no copy of bytes makes
(defun mm-codes (text) (map (const code) text))
(assert-list-eq "to every place in 8 bytes, between two others" '()
	(filter (lambda (at)
			(defq parts (list (slice mm_text 0 at) (slice mm_text 50 83) "|"))
			(notevery (const =) (mm-codes (apply (const cat) parts)) (apply (const cat) (map mm-codes parts))))
		(map! (const !) '() 0 9)))
