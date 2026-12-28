(report-header "Streams: the tables of MP3, held to what a book and a window are")
(import "lib/media/mp3_tables.inc")

(import "lib/consts/numbers.inc")
(import "./huff.inc")

;a book of w by w values for each of the tables 1 2 3 5 6 7 8 9 10 11 12 13
;15 16 24, and the quads'
(assert-list-eq "how many values each book is of" '(2 3 3 4 4 6 6 6 8 8 8 16 16 16 16) (map (const first) *mp3_books*))
(assert-true "a code for each pair of them" (every (lambda ((w codes)) (= (length codes) (* 2 w w))) *mp3_books*))
(assert-true "each a whole book" (every (lambda ((& codes)) (huff-whole? codes)) *mp3_books*))
(assert-list-eq "the two of the quads, 16 each" '(32 32) (map (const length) *mp3_quads*))
(assert-true "whole too" (every (const huff-whole?) *mp3_quads*))

;the window, D of ISO/IEC 11172-3 by 65536, at each quarter of its half
(assert-eq "half the window and its middle" 257 (length *mp3_window*))
(assert-list-eq "D 0, 64, 128, 192 and 256 of the standard" (map (# (n2i (+ (* (str-to-double %0) (const (n2d 65536))) +double_1/2)))
	'("0.0" "0.003250122" "0.031082153" "0.100311279" "1.144989014"))
	(map (# (elem-get *mp3_window* %0)) '(0 64 128 192 256)))
;the filters of the bank pass between them all there is of any frequency:
;the squares of each 32nd of the window from any of the first 32 come to 2
(assert-true "the squares of each 32nd come to 2" (some! (lambda ()
		(defq at (!) sum 0)
		(each (# (defq d (elem-get *mp3_window* (if (> %0 256) (- 512 %0) %0))) (setq sum (+ sum (* d d))))
			(map! (# (+ at (* 32 (!)))) '() 0 16))
		(< (abs (- (/ (n2d sum) (const (n2d (<< 1 32)))) +double_2)) (const (recip (n2d 20000)))))
	'() :t 0 32))
