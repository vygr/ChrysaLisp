(report-header "Buckets: let go of a part at a time, by the count, in lists of one and of two")

(import "lib/collections/buckets.inc")

(defun cb-made (&rest lens)
	; (cb-made len ...) -> env, a bucket of each length
	(def (defq held (env 1)) :buckets (map (# (map! (const !) '() 0 %0)) lens))
	held)
(defun cb-lens (held)
	(map (const length) (get :buckets held)))

(defq cb_a (cb-made 3 3 3))
(assert-eq "one item asked for, there is more" :t (buckets-empty cb_a 1 1 1))
(assert-list-eq "a bucket goes whole" '(0 3 3) (cb-lens cb_a))
(assert-eq "the next call goes on from it" :t (buckets-empty cb_a 4 1 1))
(assert-list-eq "and takes two for four" '(0 0 0) (cb-lens cb_a))
(assert-eq "nothing left is known once each was come to bare" :nil (buckets-empty cb_a 3 1 1))

(defq cb_b (cb-made 3 3))
(assert-eq "none asked for, none taken" :t (buckets-empty cb_b 0 1 1))
(assert-list-eq "they are as they were" '(3 3) (cb-lens cb_b))
(assert-eq "more than there is, all in one call" :nil (buckets-empty cb_b 100 1 1))
(assert-list-eq "all of them empty" '(0 0) (cb-lens cb_b))

;bare ones are a step each, so many of them do not make a call long
(defq cb_c (cb-made 0 0 0 0 2))
(assert-eq "two steps over bare ones" :t (buckets-empty cb_c 2 1 1))
(assert-list-eq "have not got to the full one" '(0 0 0 0 2) (cb-lens cb_c))
(assert-eq "three more do" :t (buckets-empty cb_c 3 1 1))
(assert-list-eq "and it is let go of" '(0 0 0 0 0) (cb-lens cb_c))

;a map's, a list of keys and one of values to a bucket
(defq cb_d (cb-made 2 2 2 2))
(assert-eq "two lists to a bucket, there is more" :t (buckets-empty cb_d 1 2 1))
(assert-list-eq "the keys go with their values" '(0 0 2 2) (cb-lens cb_d))
;a key and its value in the one list
(defq cb_e (cb-made 4 4 4))
(assert-eq "two elements to an item" :t (buckets-empty cb_e 4 1 2))
(assert-list-eq "so four items are two buckets of four" '(0 0 4) (cb-lens cb_e))
(assert-eq "no buckets, nothing to do" :nil (buckets-empty (cb-made) 5 1 1))
