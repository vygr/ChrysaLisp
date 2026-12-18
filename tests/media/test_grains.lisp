(import "lib/audio/grains.inc")

(report-header "Media: Grains, sections of a recording played through a stream")

;the recording of a building coming down, cut to loop, read: 4.64 seconds
(defq tg_g (Grains "media/sounds/impacts/collapse.wav" 22050 (const (n2d 12000))))
(assert-true "a recording read, as long as it is" (< (const (n2d 4.63)) (. tg_g :seconds) (const (n2d 4.65))))

;one not there, or not 16 bit mono at the rate said, is silent
(defq tg_none (Grains "media/sounds/impacts/collapse.wav" 44100 (const (n2d 12000))))
(assert-eq "one of another rate is none" +double_0 (. tg_none :seconds))
(. tg_none :play +double_0 +double_1 +double_0 +double_0 +double_1 +double_0)
(assert-eq "and plays none" 0 (length (get :grains tg_none)))

;a recording of all ones at 100 a second, so each sample of the mix is the
;envelope times the gain of its side
(set tg_g :pcm (fill (floats) 1000 +float_1) :rate 100)
(defun tg-env (i b e attack release)
	(* (if (< (- i b) attack) (/ (n2d (- i b)) (n2d attack)) +double_1)
		(if (< (- e i) release) (/ (n2d (- e i)) (n2d release)) +double_1)))
(defun tg-near (got want)
	(< (abs (- (n2d got) want)) (const (/ +double_1 (n2d 1000000)))))

;a grain of 1 s from 2 s in, risen over 0.2 s and dying away over 0.3 s,
;in the middle, so each side as loud as the cos of 45 degrees, mixed in two
;pieces, the second running past its end
(. tg_g :play +double_2 +double_1 +double_1/5 (const (n2d 0.3)) +double_1 +double_0)
(defq tg_a (. tg_g :mix 40) tg_b (. tg_g :mix 70) tg_all (cat tg_a tg_b) tg_side (cos (const (/ +double_pi +double_4))))
(assert-true "a piece of each frame asked for, left and right" (and (= (length tg_a) 80) (= (length tg_b) 140)))
(defq tg_idx (list))
(times 100 (push tg_idx (!)))
(assert-true "each sample the envelope, risen from 0, held, dying away, either side"
	(every (lambda (i)
			(defq want (* tg_side (tg-env i 0 100 20 30)))
			(and (tg-near (elem-get tg_all (* i 2)) want) (tg-near (elem-get tg_all (inc (* i 2))) want)))
		tg_idx))
(assert-true "nothing after it has ended" (some! (# (= %0 +float_0)) (list tg_all) :t 200 -1))
(assert-eq "and it let go of" 0 (length (get :grains tg_g)))

;two at once summed: one on the left, one quieter on the right ending sooner
(. tg_g :play +double_0 +double_1/2 +double_0 +double_0 +double_1 +double_-1)
(. tg_g :play +double_0 +double_1/5 +double_0 +double_0 +double_1/2 +double_1)
(defq tg_m (. tg_g :mix 60))
(assert-true "the first on the left only, the second on the right only"
	(and (tg-near (first tg_m) +double_1) (tg-near (second tg_m) +double_1/2)))
(assert-true "the second ended, the first sounding on"
	(and (tg-near (elem-get tg_m 60) +double_1) (tg-near (elem-get tg_m 61) +double_0)))
(assert-true "the first ended too" (and (= (elem-get tg_m 110) +float_0) (= (elem-get tg_m 111) +float_0)))

;one asked to run past the end of the recording runs round to its start,
;a recording each sample its number, so what is mixed says where it read,
;and still dies away to nothing by its last sample, near as a float holds
;numbers so large
(defun tg-close (got want)
	(< (abs (- (n2d got) want)) (const (/ +double_1 (n2d 100)))))
(defq tg_p (floats))
(times 1000 (push tg_p (n2f (!))))
(set tg_g :pcm tg_p)
(. tg_g :play (const (n2d 9.5)) +double_1 +double_0 +double_1/10 +double_1 +double_0)
(defq tg_end (. tg_g :mix 120))
(assert-true "the last of the recording, then its start"
	(and (tg-close (first tg_end) (* tg_side (const (n2d 950)))) (tg-close (elem-get tg_end 98) (* tg_side (const (n2d 999))))
		(tg-close (elem-get tg_end 100) +double_0) (tg-close (elem-get tg_end 120) (* tg_side +double_10))))
(assert-true "dying away to its last" (tg-close (elem-get tg_end 190) (* tg_side (const (n2d 45)) (tg-env 95 0 100 0 10))))
(assert-true "nothing after its length" (= (elem-get tg_end 200) +float_0))
(set tg_g :pcm (fill (floats) 1000 +float_1))

;many at once loud held to what a 16 bit sample holds
(set tg_g :pcm (fill (floats) 1000 (const (n2f 30000))))
(times 3 (. tg_g :play +double_0 +double_1 +double_0 +double_0 +double_1 +double_0))
(assert-true "the sum held, not wrapped round" (every (# (= %0 (const (n2f 32767)))) (. tg_g :mix 10)))
