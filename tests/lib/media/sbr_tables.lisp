(report-header "Streams: the tables of SBR, held to what a book and a filter bank are")
(import "lib/media/sbr_tables.inc")

(import "lib/consts/numbers.inc")
(import "./huff.inc")

(defq st_scale (const (recip (n2d (<< 1 31)))))

(assert-true "each a whole book" (every (lambda ((& codes)) (huff-whole? codes)) *sbr_books*))
(assert-list-eq "as many values above 0 as below" (map (# (- 1 (* 2 (first %0)))) *sbr_books*)
	(map (lambda ((& codes)) (/ (length codes) 2)) *sbr_books*))

;where the high band may start, 16 by each of 6 rates, each past the last
(assert-list-eq "16 starts for each of the 6 rates" '(16 16 16 16 16 16) (map (const length) *sbr_offsets*))
(assert-true "in order" (every (# (every (const <) (slice %0 0 -2) (slice %0 1 -1))) *sbr_offsets*))

;the window of the banks of 64: as long one way as the other, and between
;them the bands pass all there is of any frequency
(assert-eq "ten of 64" 640 (length *sbr_window*))
(assert-true "the same backwards but for the signs" (some! (# (= (abs %0) (abs (elem-get *sbr_window* (- 640 (!)))))) (list *sbr_window*) :t 1 320))
(assert-true "the squares of each 64th come to 1" (some! (lambda ()
		(defq at (!) sum +double_0)
		(each! (# (defq w (* (n2d (elem-get *sbr_window* (+ at (* 64 (!))))) st_scale)) (setq sum (+ sum (* w w)))) '() 0 10)
		(< (abs (- sum +double_1)) (const (recip (n2d 50000))))) '() :t 0 64))

(assert-eq "512 of noise, each two numbers" 1024 (length *sbr_noise*))
(assert-true "its power 1, to a hundredth" (< (abs (- (reduce (lambda (sum v) (defq x (* (n2d v) st_scale)) (+ sum (* x x)))
	*sbr_noise* +double_0) (const (n2d 512)))) +double_5))
