;what is nearest a place, of a box, a line and a drum, and of them all
(import "apps/demos/fleet/field.inc")

(defq +tff_wide (n2d 20) tff_at (lambda (x y z) (doubles (n2d x) (n2d y) (n2d z))) tff_ints (lambda (v) (map (const n2i) v)))
(assert-list-eq "a box, from outside" '(10 0 -10) (tff_ints (near-box (tff_at 50 0 -30) (tff_at -10 -10 -10) (tff_at 10 10 10))))
(assert-list-eq "a box, in it" '(1 2 3) (tff_ints (near-box (tff_at 1 2 3) (tff_at -10 -10 -10) (tff_at 10 10 10))))
(assert-list-eq "a line, beside it" '(40 0 0) (tff_ints (near-line (tff_at 40 9 0) (tff_at 0 0 0) (tff_at 100 0 0))))
(assert-list-eq "a line, past its end" '(100 0 0) (tff_ints (near-line (tff_at 400 9 0) (tff_at 0 0 0) (tff_at 100 0 0))))
(assert-list-eq "a drum, beside it" '(0 20 5) (tff_ints (near-drum (tff_at 0 90 5) +tff_wide +double_-10 +double_10)))
(assert-list-eq "a drum, over it" '(3 0 10) (tff_ints (near-drum (tff_at 3 0 70) +tff_wide +double_-10 +double_10)))
(bind '(tff_far tff_out) (field-nearest (tff_at 0 30 0) (list (tff_at 0 0 0) (tff_at 0 20 0) (tff_at 90 0 0))))
(assert-eq "the nearest of them" 10 (n2i tff_far))
(assert-list-eq "and the way out from it" '(0 1 0) (tff_ints tff_out))
(assert-eq "on one of them, no way off" 0 (n2i (first (field-nearest (tff_at 5 5 5) (list (tff_at 5 5 5))))))
