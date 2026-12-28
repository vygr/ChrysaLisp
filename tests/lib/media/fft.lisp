(report-header "Media: the FFT of its natives, by the sums it stands for")
;the FFT is VP, put in media_dct4 and media_spectrum as they are assembled,
;so it is run by them, "lib/media/lisp.vp" and "lib/media/lisp_tracker.vp"
(import "lib/media/fft.inc")

(import "lib/consts/numbers.inc")
(import "lib/media/mdct.inc")

(ffi "lib/media/media_dct4" ff-dct4)
(ffi "lib/media/media_spectrum" ff-spectrum)
(defq ff_near (const (recip (n2d 1000000))))

(defun ff-same? (a b)
	; (ff-same? doubles doubles) -> :t | :nil
	(every (# (< (abs (- %0 %1)) ff_near)) a b))
(defun ff-wave (n)
	; (ff-wave n) -> doubles
	;n numbers of no pattern
	(reduce! (# (push %0 (n2d (- (% (* (+ (!) 3) (+ (!) 7) 13) 101) 50)))) '() (cap n (doubles)) 0 n))
(defun ff-sum (xs)
	; (ff-sum doubles) -> doubles
	;the DCT-IV as it is defined, each the sum of x by cos pi/n (i + 1/2)(k + 1/2)
	(defq n (length xs))
	(reduce! (lambda (out)
			(defq by (/ (* +double_pi (+ (n2d (!)) +double_1/2)) (n2d n)) sum +double_0)
			(each (# (setq sum (+ sum (* %0 (cos (* by (+ (n2d (!)) +double_1/2))))))) xs)
			(push out sum))
		'() (cap n (doubles)) 0 n))
(defun ff-native (xs)
	; (ff-native doubles) -> doubles
	(bind '(tw rev) (mdct-tables (length xs)))
	(ff-dct4 xs tw rev (cat xs)))

(each (lambda (n)
		(assert-true (cat "a DCT-IV of " (str n) " is its sum") (ff-same? (ff-sum (ff-wave n)) (ff-native (ff-wave n)))))
	'(4 8 32))
(assert-true "of 1024, done again it is what it was by half of 1024"
	(ff-same? (nums-scale (ff-wave 1024) (const (n2d 512))) (ff-native (ff-native (ff-wave 1024)))))

;the spectrum of 8 frames, each the left and the right, no window: of one
;frame alone every frequency has the same power
(defun ff-power (frames)
	; (ff-power (num ...)) -> (num ...)
	;the power of the first half of the frequencies, each number a frame's left
	(defq n (length frames) one (fill (doubles) n +double_1) pi2 (/ +double_2pi (n2d n))
		tw (reduce! (# (push %0 (cos (* pi2 (n2d (!)))) (neg (sin (* pi2 (n2d (!))))))) '() (doubles) 0 (/ n 2)))
	(map (# (n2i (+ %0 +double_1/2)))
		(ff-spectrum (apply (const cat) (map (# (cat (char %0 +short_size) (char 0 +short_size))) frames)) 0
			(fill (doubles) (* 2 n) +double_0) tw (nums 0 4 2 6 1 5 3 7) one (fill (doubles) (/ n 2) +double_0))))
(assert-list-eq "a click, the same power at every frequency" '(2500 2500 2500 2500) (ff-power '(0 0 50 0 0 0 0 0)))
(assert-list-eq "a level, only at none" '(6400 0 0 0) (ff-power '(10 10 10 10 10 10 10 10)))
(assert-list-eq "a wave of 2 in the 8, only at 2" '(0 0 1600 0) (ff-power '(10 0 -10 0 10 0 -10 0)))
(assert-error "numbers that are not doubles" (ff-dct4 (nums 1 2) (nums) (nums) (nums 1 2)) "(media-dct4 x tw rev out) wrong_types")
