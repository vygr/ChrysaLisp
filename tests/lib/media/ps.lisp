(report-header "Parametric stereo: the header of its data, and two channels made of one by what it says")

(import "lib/media/ps.inc")

(defun pt-reader (said)
	; (pt-reader said) -> reader, of a str of 0s and 1s, spaces passed over
	(defq ones (apply (const cat) (split said " ")))
	(bits-of (apply (const cat) (map (# (char (reduce (lambda (v b) (+ (* v 2) (if (eql b "1") 1 0))) %0 0)))
		(partition (cat ones (pad "" (% (- 8 (% (length ones) 8)) 8) "0")) 8)))))
(defun pt-read (said)
	; (pt-read said) -> (ps bits_taken bits_moved), of 64 there
	(defq ps (ps-new) in (pt-reader said) used (ps-read ps in 64))
	(list ps used (bits-at in)))

;a header, no intensities, coherences or extension, a frame of no envelopes:
;one is made, to the frame's last slot
(bind '(pt_plain pt_used pt_at) (pt-read "1 0 0 0  0 00"))
(assert-list-eq "a header of nothing is 7 bits" '(7 7 :t 1 31) (list pt_used pt_at (. pt_plain :find :start)
	(. pt_plain :find :num_env) (second (. pt_plain :find :border))))
(assert-eq "no header yet, it does not begin" :nil (. (first (pt-read "0 0 00")) :find :start))

;10 bands of each, one envelope, every one 0, which is a code of one bit
(defq pt_zeros "0 0000000000" pt_tens (cat "1 1000 1000 0  0 01 " pt_zeros pt_zeros))
(bind '(pt_same pt_used &ignore) (pt-read pt_tens))
(assert-list-eq "one envelope of 10 bands of each" '(35 1 10 10 0) (cat (list pt_used)
	(map (# (. pt_same :find %0)) '(:num_env :nr_iid_par :nr_icc_par :is34))))
;the finest, 34 bands, the coarse steps of intensity
(defq pt_all (cat "0 " (pad "" 34 "0")))
(bind '(pt_fine pt_used &ignore) (pt-read (cat "1 1010 0 0  0 01 " pt_all)))
(assert-list-eq "one of 34 bands" '(45 34 1) (list pt_used (. pt_fine :find :nr_iid_par) (. pt_fine :find :is34)))
;the borders sent, 7 and 20, the last not at the end so there is one more
(bind '(pt_cut pt_used &ignore) (pt-read "1 0 0 0  1 01 00111 10100"))
(assert-list-eq "borders of its own" '(17 3 (-1 7 20 31)) (list pt_used (. pt_cut :find :num_env) (slice (. pt_cut :find :border) 0 4)))

;what is wrong takes all the bits there were, and turns it off
(each (lambda ((name said))
		(bind '(ps used moved) (pt-read said))
		(assert-list-eq name '(64 64 :nil) (list used moved (. ps :find :start))))
	'(("a kind of intensity there is not" "1 1110 0 0 0 00") ("a kind of coherence there is not" "1 0 1111 0 0 00")
		("borders that go back" "1 0 0 0  1 01 10100 00111")))
(defq pt_ps (ps-new) pt_in (pt-reader pt_tens))
(assert-list-eq "more bits than there are is wrong too" '(20 20 :nil) (list (ps-read pt_ps pt_in 20) (bits-at pt_in) (. pt_ps :find :start)))

;38 slots of 64 bands, no two alike, of two frames that go on
(defun pt-slots (from)
	(map! (# (defq slot (+ from (!)))
			(list (reduce! (# (push %0 (sin (n2d (+ (* 7 slot) (* 3 (!))))))) '() (cap 64 (doubles)) 0 64)
				(reduce! (# (push %0 (cos (n2d (+ (* 5 slot) (* 11 (!))))))) '() (cap 64 (doubles)) 0 64)))
		'() 0 38))
(defun pt-far (slots out ramp?)
	; (pt-far slots out ramp?) -> double
	;the furthest any band is from what went in, or from so much of it as
	;the slot is of the 32
	(defq far +double_0)
	(each (lambda ((r i) (out_r out_i))
			(defq part (if ramp? (/ (n2d (inc (!))) (const (n2d 32))) +double_1))
			(each (# (setq far (max far (abs (- (* part %0) %1)) (abs (- (* part %2) %3))))) r out_r i out_i))
		slots out)
	far)
(defq pt_first (pt-slots 0) pt_next (pt-slots 32) pt_near (const (str-to-double "0.000001")))
;split by the hybrid filters and summed, a band is itself. Nothing said of
;them, or as loud and alike, the two are the one: come to over the first
;frame, each slot 1/32 more, from the nothing there was, and then all of it
(each (lambda ((name ps said))
		(defq pt_a (ps-apply ps pt_first 64))
		(ps-read ps (pt-reader said) 64)
		(defq pt_b (ps-apply ps pt_next 64))
		(assert-list-eq (cat name ", 32 slots of each side") '(32 32) (map (const length) pt_a))
		(assert-true (cat name ", both come up to the one") (< (max (pt-far pt_first (first pt_a) :t) (pt-far pt_first (second pt_a) :t)) pt_near))
		(assert-true (cat name ", and then are it") (< (max (pt-far pt_next (first pt_b) :nil) (pt-far pt_next (second pt_b) :nil)) pt_near)))
	(list (list "nothing sent" pt_plain "0 0 00") (list "10 bands of 0" pt_same (cat "0 0 01 " pt_zeros pt_zeros))
		(list "34 bands of 0" pt_fine (cat "0 0 01 " pt_all))))
