(report-header "Media: mdct, the transform back to samples by its sum, and its windows")
(import "lib/media/mdct.inc")

;the DCT-IV under it is in tests/lib/media/fft

(ffi "lib/media/media_dct4" md-dct4)
(defq md_near (const (recip (n2d 1000000))))

(defun md-same? (a b)
	; (md-same? doubles doubles) -> :t | :nil
	(and (= (length a) (length b)) (every (# (< (abs (- %0 %1)) md_near)) a b)))
(defun md-sum (lines)
	; (md-sum doubles) -> doubles
	;the IMDCT as ISO/IEC 14496-3 defines it: of a window of N, twice the
	;lines, 2/N by the sum of each by cos 2pi/N (i + 1/2 + N/4)(k + 1/2)
	(defq n (* 2 (length lines)) by (/ +double_2pi (n2d n)) shift (+ +double_1/2 (n2d (/ n 4))))
	(reduce! (lambda (out)
			(defq sum +double_0 at (* by (+ (n2d (!)) shift)))
			(each (# (setq sum (+ sum (* %0 (cos (* at (+ (n2d (!)) +double_1/2))))))) lines)
			(push out (/ (* +double_2 sum) (n2d n))))
		'() (cap n (doubles)) 0 n))
(defun md-power (window)
	; (md-power doubles) -> doubles
	;the square of each and of the one as far from the other end, summed: 1
	;of a window two halves of which are what was there
	(nums-add (nums-mul window window) (nums-mul (reverse window) (reverse window))))

(bind '(md_tw md_rev) (mdct-tables 16))
(assert-list-eq "pi, the tables of 16, 5 to each of its 8, and the bits of 0 to 7 the other way about" '(:t 40 (0 4 2 6 1 5 3 7))
	(list (< (abs (- (mdct-pi) +double_pi)) (const (recip (n2d 1000000000000000)))) (length md_tw) md_rev))

(defq md_lines (reduce! (# (push %0 (n2d (- (% (* (+ (!) 5) (+ (!) 11)) 41) 20)))) '() (doubles) 0 16))
(assert-true "the samples of 16 lines, twice as many, by the sum"
	(md-same? (md-sum md_lines) (mdct-imdct md-dct4 (list md_tw md_rev) md_lines 16)))

(assert-list-eq "the sine window and the Kaiser-Bessel derived: the halves' powers are 1, it rises, from over 0 to under 1" '((:t :t :t) (:t :t :t))
	(map (# (list (md-same? (fill (doubles) 128 +double_1) (md-power %0)) (every (const <) (slice %0 0 -2) (slice %0 1 -1))
		(< +double_0 (first %0) (last %0) +double_1))) (list (mdct-sine 128) (mdct-kbd 128 4))))
(assert-true "the sine's first is sin pi/4n" (< (abs (- (first (mdct-sine 2)) (sin (/ +double_pi +double_8)))) md_near))
;AC-3's window, alpha 5, by table 7.33 of ATSC A/52, to its 5 places
(assert-list-eq "AC-3's window is the table of its standard" '(14 24 37 51 67 86 107 130)
	(map! (# (n2i (+ (* %0 (const (n2d 100000))) +double_1/2))) (list (mdct-kbd 256 5)) 0 8))
