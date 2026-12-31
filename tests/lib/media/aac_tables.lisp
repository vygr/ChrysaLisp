(report-header "Streams: the tables of AAC, held to what a book and a band are")
(import "lib/media/aac_tables.inc")

(import "./huff.inc")

;every code of each book read back is in tests/lib/media/huff
(assert-true "the scale factors' is a whole book, and each of the spectrum's" (every (const huff-whole?) (cat (list *aac_sf_book*) *aac_books*)))
;a scale factor's change is of -60 to 60, then 4 values of 3, then 2 of 9, 8,
;13 and 17
(assert-list-eq "how many codes the scale factors' has, and each of the 11" '(121 81 81 81 81 81 81 64 64 169 169 289)
	(map (# (/ (length %0) 2)) (cat (list *aac_sf_book*) *aac_books*)))

(defun at-bands? (bands size)
	; (at-bands? bands size) -> :t | :nil
	;the borders of a window's bands: from its first line to its end, each
	;after the last, by fours, as the books of 4 values take them
	(and (= (first bands) 0) (= (last bands) size) (notany (# (/= 0 (% %0 4))) bands)
		(every (const <) (slice bands 0 -2) (slice bands 1 -1))))
(assert-true "the bands of a long window, of 1024 lines, and of a short, of 128" (and (every (# (at-bands? %0 1024)) *aac_bands_long*) (every (# (at-bands? %0 128)) *aac_bands_short*)))
(assert-list-eq "how many of a long, by the rate, as ISO/IEC 14496-3 says, and of a short" '((41 41 47 49 49 51 47 47 43 43 43 40 40) (12 12 12 14 14 14 15 15 15 15 15 15 15))
	(map (lambda (all) (map (# (dec (length %0))) all)) (list *aac_bands_long* *aac_bands_short*)))
