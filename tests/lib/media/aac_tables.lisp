(report-header "Streams: the tables of AAC, held to what a book and a band are")
(import "lib/media/aac_tables.inc")

(import "./huff.inc")

;every code of each book read back is in tests/lib/media/huff
(assert-true "the scale factors' is a whole book" (huff-whole? *aac_sf_book*))
(assert-true "and each of the spectrum's" (every (const huff-whole?) *aac_books*))
(assert-eq "a scale factor's change is of -60 to 60" 121 (/ (length *aac_sf_book*) 2))
;4 values of 3, then 2 of 9, 8, 13 and 17
(assert-list-eq "how many codes each of the 11 has" '(81 81 81 81 81 81 64 64 169 169 289)
	(map (# (/ (length %0) 2)) *aac_books*))

(defun at-bands? (bands size)
	; (at-bands? bands size) -> :t | :nil
	;the borders of a window's bands: from its first line to its end, each
	;after the last, by fours, as the books of 4 values take them
	(and (= (first bands) 0) (= (last bands) size) (notany (# (/= 0 (% %0 4))) bands)
		(every (const <) (slice bands 0 -2) (slice bands 1 -1))))
(assert-true "the bands of a long window, of 1024 lines" (every (# (at-bands? %0 1024)) *aac_bands_long*))
(assert-true "and of a short, of 128" (every (# (at-bands? %0 128)) *aac_bands_short*))
(assert-list-eq "how many of a long, by the rate, as ISO/IEC 14496-3 says" '(41 41 47 49 49 51 47 47 43 43 43 40 40)
	(map (# (dec (length %0))) *aac_bands_long*))
(assert-list-eq "and of a short" '(12 12 12 14 14 14 15 15 15 15 15 15 15) (map (# (dec (length %0))) *aac_bands_short*))
