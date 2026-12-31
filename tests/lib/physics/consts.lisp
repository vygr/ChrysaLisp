(report-header "Physics constants: a body's rank holds all that is put in it, and a route is of the one kind")
(import "lib/physics/consts.inc")

;a rank, (collide-rank), lib/physics/collide.inc: two bits, :every, a bit
;and the id, the first the most of it
(assert-eq "the most of an :every is what its bits hold" (dec (<< 1 +collide_every_bits)) +collide_every_most)
(defun kc-rank (still every id) (+ (<< (+ (<< (+ (<< still +collide_every_bits) every) 1) 1) +collide_id_bits) id))
(defq kc_most (kc-rank 3 +collide_every_most (dec (<< 1 +collide_id_bits))))
(assert-true "all of it at its most is less than none, a rank is never under 0" (< 0 kc_most (<< 1 62)))
(assert-list-eq "a later body does not go over one tested less, nor one tested least over a still one" '(:t :t) (list
	(< (kc-rank 0 1 (dec (<< 1 +collide_id_bits))) (kc-rank 0 2 0))
	(< (kc-rank 1 +collide_every_most 0) (kc-rank 2 1 0))))
(assert-true "every type is in the mask of them all" (every (# (/= (logand +collide_all (<< 1 %0)) 0)) '(0 1 31 63)))

;where the pairs of three rules and three gathers go, either way round:
;boxes down from its own, gathers up, and none of them another's
(defq kc_boxes (map! (# (- +route_boxes (!))) '() 0 (* 3 +route_way_size)) kc_gather (map! (# (+ +route_gather (!))) '() 0 (* 3 +route_way_size)))
(assert-true "boxes are under none, and a gather over told" (and (every (# (< %0 +route_none)) kc_boxes) (every (# (> %0 +route_told)) kc_gather)))
(assert-list-eq "a gather's number and its way are got back" '((0 0) (0 1) (1 0) (1 1) (2 0) (2 1))
	(map (# (list (/ (- %0 +route_gather) +route_way_size) (% (- %0 +route_gather) +route_way_size))) kc_gather))
(assert-list-eq "the same way is as it is, the other one more" '(0 1) (list +route_way_same +route_way_other))
