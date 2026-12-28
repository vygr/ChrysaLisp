(report-header "SBR: with no data the banks alone, the core's band at twice the rate")

(import "lib/media/sbr.inc")

(defun sq-tone (from period)
	; (sq-tone from period) -> doubles, 1024 samples of a sine on from from
	(defq w (/ (* +double_2 (mdct-pi)) (n2d period)))
	(reduce! (# (push %0 (sin (* w (n2d (+ from (!))))))) '() (cap 1024 (doubles)) 0 1024))
(defun sq-most (samples from)
	; (sq-most samples from) -> double, the loudest of them
	(reduce! (# (max %0 (abs %1))) (list samples) +double_0 from (length samples)))

(defq sq_none (fill (doubles) 1024 +double_0) sq_sbr (sbr-new 22050))
(assert-eq "it is of twice the core's rate" 44100 (. sq_sbr :find :rate))
(defq sq_out (sbr-apply sq_sbr 0 (list sq_none)))
(assert-list-eq "a channel, 2048 of its 1024" '(1 2048) (list (length sq_out) (length (first sq_out))))
(assert-true "silence is silence" (= (sq-most (first sq_out) 0) +double_0))

;a tone of 32 samples a turn is one of 64, as loud, once the banks are full
(defq sq_sbr (sbr-new 22050) sq_a (first (sbr-apply sq_sbr 0 (list (sq-tone 0 32)))) sq_b (first (sbr-apply sq_sbr 0 (list (sq-tone 1024 32)))))
(defun sq-off (samples from step sum?)
	; (sq-off samples from step sum?) -> double
	;the furthest a sample is from the one step on, or from less than it
	(reduce! (# (max %0 (abs (if sum? (+ %1 (elem-get samples (+ (!) step))) (- %1 (elem-get samples (+ (!) step)))))))
		(list samples) +double_0 from (- (length samples) step)))
(defq sq_near (const (str-to-double "0.001")))
(assert-true "a turn on it is the same" (< (sq-off sq_b 0 64 :nil) sq_near))
(assert-true "half a turn on it is the other way up" (< (sq-off sq_b 0 32 :t) sq_near))
(assert-true "as loud as it was" (< (abs (- (sq-most sq_b 0) +double_1)) (const (str-to-double "0.01"))))
(assert-true "one frame goes on from the other" (< (sq-off (cat (slice sq_a -128 -1) sq_b) 0 64 :nil) sq_near))

;a pair, each its own, as each would be alone
(defq sq_pair (sbr-new 22050) sq_two (sbr-apply sq_pair 1 (list (sq-tone 0 32) sq_none)))
(assert-list-eq "a pair is two" '(2048 2048) (map (const length) sq_two))
(assert-true "the first as it is alone, the second still silent" (and (eql (first sq_two) sq_a) (= (sq-most (second sq_two) 0) +double_0)))

;one with parametric stereo to come is the same on both sides till it does
(defq sq_out (sbr-apply (sbr-new 22050 :t) 0 (list (sq-tone 0 32)) :t))
(assert-true "the one on both sides" (and (= (length sq_out) 2) (eql (first sq_out) (second sq_out)) (eql (first sq_out) sq_a)))
