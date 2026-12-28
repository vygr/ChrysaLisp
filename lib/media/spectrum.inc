;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the spectrum of frames of 16 bit stereo, as bars: an FFT of n of them by
; media_spectrum, lib/media/lisp_tracker.vp, its frequencies gathered into
; bands, each the same part of an octave, and each band's power in decibels
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")

(ffi "lib/media/media_spectrum" media-spectrum)

;the floor of a band, decibels below full
(defq +spectrum_floor (n2d 60))

(defun spectrum-make (n rate bands &optional low)
	; (spectrum-make n rate bands [low]) -> spectrum
	;what the FFT of n frames needs, made once: the twiddles, the bit
	;reversal and a Hann window, and the bins of each of so many bands from
	;low Hz, 40 if not said, to half the rate
	(defq bits 0 two_pi (const (str-to-double "6.283185307179586"))
		hz (/ (n2d rate) (n2d n)) lo (n2d (ifn low 40)) hi (/ (n2d rate) +double_2)
		ratio (/ (log (/ hi lo)) (n2d bands)) edges (list))
	(while (< (<< 1 bits) n) (setq bits (inc bits)))
	;each band's first bin, the last the end
	(each! (# (push edges (max 1 (min (/ n 2) (n2i (/ (* lo (exp (* ratio (n2d (!))))) hz))))))
		'() 0 bands)
	(push edges (/ n 2))
	(scatter (Emap) :n n :bands bands
		:x (fill (doubles) (* 2 n) +double_0)
		:pow (fill (doubles) (/ n 2) +double_0)
		:tw (apply (const doubles) (apply (const cat) (map! (lambda ()
				(defq a (/ (* two_pi (n2d (!))) (n2d n)))
				(list (cos a) (neg (sin a)))) '() 0 (/ n 2))))
		:rev (apply (const nums) (map! (lambda ()
				(defq k (!) r 0)
				(times bits (setq r (logior (<< r 1) (logand k 1)) k (>> k 1)))
				r) '() 0 n))
		:win (apply (const doubles) (map! (# (* +double_1/2
				(- +double_1 (cos (/ (* two_pi (n2d (!))) (n2d (dec n))))))) '() 0 n))
		:edges edges))

(defun spectrum-bands (spectrum pcm from)
	; (spectrum-bands spectrum pcm from) -> (decibels ...)
	;the power of each band of n frames of pcm from frame from, in decibels,
	;the loudest a full scale sine wave about 90, nothing 0
	(defq pow (media-spectrum pcm from (. spectrum :find :x) (. spectrum :find :tw)
			(. spectrum :find :rev) (. spectrum :find :win) (. spectrum :find :pow))
		edges (. spectrum :find :edges) ten +double_10 tenth (/ +double_1 (log +double_10)))
	(map! (lambda (lo)
			(defq hi (max (inc lo) (elem-get edges (inc (!)))) sum +double_1)
			(each! (# (setq sum (+ sum %0))) (list pow) lo hi)
			(max +double_0 (- (* ten (log sum) tenth) +spectrum_floor)))
		(list edges) 0 (. spectrum :find :bands)))
