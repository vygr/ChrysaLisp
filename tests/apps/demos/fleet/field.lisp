;what is nearest a place, of a drum, and of them all
(import "apps/demos/fleet/field.inc")

(defq +tff_wide (n2d 20) tff_at (lambda (x y z) (doubles (n2d x) (n2d y) (n2d z))) tff_ints (lambda (v) (map (const n2i) v)))
(assert-list-eq "a drum, beside it" '(0 20 5) (tff_ints (near-drum (tff_at 0 90 5) +tff_wide +double_-10 +double_10)))
(assert-list-eq "a drum, over it" '(3 0 10) (tff_ints (near-drum (tff_at 3 0 70) +tff_wide +double_-10 +double_10)))
(bind '(tff_far tff_out) (field-nearest (tff_at 0 30 0) (list (tff_at 0 0 0) (tff_at 0 20 0) (tff_at 90 0 0))))
(assert-list-eq "the nearest of them, and the way out from it" '(10 (0 1 0)) (list (n2i tff_far) (tff_ints tff_out)))
(assert-list-eq "on one of them, no way off, and of nothing at all, from the middle" '(0 5) (map (# (n2i (first (field-nearest %0 %1)))) (list (tff_at 5 5 5) (tff_at 0 0 5)) (list (list (tff_at 5 5 5)) (list))))
