(report-header "Buckets: let go of a part at a time, by the count, in lists of one and of two")

(import "lib/collections/buckets.inc")

(defun cb-made (&rest lens)
	; (cb-made len ...) -> env, a bucket of each length
	(def (defq held (env 1)) :buckets (map (# (map! (const !) '() 0 %0)) lens))
	held)
(defun cb-empty (held cnt lists width)
	; what a call gives, :t while there is more, and what is then in each bucket
	(list (buckets-empty held cnt lists width) (map (const length) (get :buckets held))))

(defq cb_a (cb-made 3 3 3))
(assert-list-eq "one item asked for, a bucket goes whole" '(:t (0 3 3)) (cb-empty cb_a 1 1 1))
(assert-list-eq "the next goes on from it, and takes two for four" '(:t (0 0 0)) (cb-empty cb_a 4 1 1))
(assert-eq "nothing left is known once each was come to bare" :nil (buckets-empty cb_a 3 1 1))

(defq cb_b (cb-made 3 3))
(assert-list-eq "none asked for, none taken" '(:t (3 3)) (cb-empty cb_b 0 1 1))
(assert-list-eq "more than there is, all in one call" '(:nil (0 0)) (cb-empty cb_b 100 1 1))

;bare ones are a step each, so many of them do not make a call long
(defq cb_c (cb-made 0 0 0 0 2))
(assert-list-eq "two steps over bare ones have not got to the full one" '(:t (0 0 0 0 2)) (cb-empty cb_c 2 1 1))
(assert-list-eq "three more do" '(:t (0 0 0 0 0)) (cb-empty cb_c 3 1 1))

;a map's, a list of keys and one of values to a bucket
(assert-list-eq "two lists to a bucket, the keys go with their values" '(:t (0 0 2 2)) (cb-empty (cb-made 2 2 2 2) 1 2 1))
;a key and its value in the one list
(assert-list-eq "two elements to an item, four items are two buckets of four" '(:t (0 0 4)) (cb-empty (cb-made 4 4 4) 4 1 2))
(assert-eq "no buckets, nothing to do" :nil (buckets-empty (cb-made) 5 1 1))
