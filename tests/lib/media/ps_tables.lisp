(report-header "Streams: the tables of parametric stereo, held to the laws they are made by")
(import "lib/media/ps_tables.inc")

(import "lib/consts/numbers.inc")
(import "./huff.inc")

(defq pt_one (<< 1 30) pt_near 8)

(defun pt-squares? (values n total)
	; (pt-squares? values n total) -> :t | :nil
	;the squares of each n of numbers by 2^30 come to a total, as near as so
	;many places hold it
	(every (# (<= (abs (- (>> (+ (reduce (lambda (sum v) (+ sum (* v v))) %0 0) (<< 1 29)) 30) (* total pt_one))) pt_near))
		(partition values n)))

(assert-true "each a whole book" (every (lambda ((& codes)) (huff-whole? codes)) *ps_books*))
;intensity fine and default, each in frequency and in time, coherence,
;then the phases, which go round and so begin at 0
(assert-list-eq "how many values each is of" '(61 61 29 29 15 15 8 8 8 8) (map (lambda ((& codes)) (/ (length codes) 2)) *ps_books*))
(assert-list-eq "the least of each, as far below 0 as the most is above" '(-30 -30 -14 -14 -7 -7 0 0 0 0) (map (const first) *ps_books*))

(assert-list-eq "a parameter band for each of the 71 and the 91 bands" '(71 91) (map (const length) *ps_k_to_i*))
(assert-list-eq "each of the 20 and of the 34 of some" (map (# (map! (const !) '() 0 %0)) '(20 34))
	(map (# (unique (sort (cat %0) (const -)))) *ps_k_to_i*))

;the mixing matrices keep the power there was: each side's of the one and
;the unlike, the two sides twice the one's
(assert-list-eq "a matrix for each of 46 intensities and 8 coherences" (list (* 46 8 4) (* 46 8 4)) (list (length *ps_ha*) (length *ps_hb*)))
(assert-true "of A, the power of the two is twice the one's" (pt-squares? *ps_ha* 4 2))
(assert-true "and of B" (pt-squares? *ps_hb* 4 2))

;what only turns a phase is of length 1
(assert-eq "the smoothed phases, 8 by 8 by 8" (* 8 8 8) (length *ps_pd_re*))
(assert-true "each of length 1" (pt-squares? (apply (const cat) (map (const list) *ps_pd_re* *ps_pd_im*)) 2 1))
(assert-list-eq "a delay for each of 3 links of 30 bands and of 50, and a phase"
	(list (* 30 3 2) (* 30 2) (* 50 3 2) (* 50 2)) (map (const length) (list *ps_q20* *ps_phi20* *ps_q34* *ps_phi34*)))
(assert-true "each of length 1 too" (every (# (pt-squares? %0 2 1)) (list *ps_q20* *ps_phi20* *ps_q34* *ps_phi34*)))

;the filters that split a band give it back when they are summed: every tap
;0 but the one in the middle, 1
(each (lambda (taps n)
		(defq most 0)
		(each! (lambda ()
				(defq tap (!) want (if (= tap 12) pt_one 0))
				(setq most (max most (abs (- (reduce (# (+ %0 (elem-get %1 tap))) (partition taps 14) 0) want)))))
			'() 0 14)
		(assert-eq (cat "a filter for each of " (str n) " parts of a band") (* n 14) (length taps))
		(assert-true "summed, it is the band as it was" (<= most pt_near)))
	(list *ps_f20_8* *ps_f34_12* *ps_f34_8* *ps_f34_4*) '(8 12 8 4))
(assert-list-eq "the filter of 2 is half in the middle, and nothing at every other" (list 0 0 0 (/ pt_one 2))
	(map (# (elem-get *ps_g1_q2* %0)) '(0 2 4 6)))
