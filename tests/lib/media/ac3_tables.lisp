(report-header "Streams: the tables of E-AC-3's hybrid transform, a row of 6 for each code")
(import "lib/media/ac3_tables.inc")

;a bin's 6 values by a code of 2, 3, 4, 5, 7, 8 or 9 bits, its high
;efficiency bap 1 to 7
(assert-list-eq "none for a bap of 0, and a row for each code of each of the rest" (cat '(0) (map (# (* 6 (<< 1 %0))) '(2 3 4 5 7 8 9)))
	(map (# (if %0 (length %0) 0)) *ac3_aht_vq*))
(assert-true "each of 16 bits, of 1/32768, and no row twice" (some! (lambda (rows)
	(defq texts (sort (map (const str) (partition rows 6))))
	(and (every (# (<= -32768 %0 32767)) rows) (= (length texts) (length (unique texts))))) (list *ac3_aht_vq*) :t 1 -1))
