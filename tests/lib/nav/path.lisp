(report-header "Paths: the ends of one, and those of one place or of two the same; the rest is in lib/nav/nav")
(import "lib/nav/path.inc")
(import "lib/consts/numbers.inc")

(defun np-at (x z) (doubles (n2d x) +double_0 (n2d z)))
(defun np-xz (p) (list (n2q (first p)) (n2q (third p))))
(defq np_one (list (np-at 2 3)) np_ell (list (np-at 0 0) (np-at 3 0) (np-at 3 4)))

(assert-list-eq "one place is its own path, of no length, and its way is up, its smoothed itself" (list '((2.0 3.0)) +double_0 :t '((2.0 3.0))) (list
	(map np-xz (nav-path-resample np_one +double_1))
	(nav-path-length np_one)
	(eql +nav_up (nav-path-way-at np_one 0))
	(map np-xz (nav-path-smooth np_one 2))))
(assert-eq "3 along and 4 across" +double_7 (nav-path-length np_ell))
;3 by steps of 2 at most is two of 1.5, 4 is two of 2
(assert-list-eq "no step over what is asked, each place of it kept" '((0.0 0.0) (1.5 0.0) (3.0 0.0) (3.0 2.0) (3.0 4.0))
	(map np-xz (nav-path-resample np_ell +double_2)))
(assert-list-eq "two the same are not lost" '((1.0 0.0) (1.0 0.0)) (map np-xz (nav-path-resample (list (np-at 1 0) (np-at 1 0)) +double_1)))
(assert-list-eq "the way at each end is along its one step" '((1.0 0.0) (0.0 1.0)) (map (# (np-xz (nav-path-way-at np_ell %0))) '(0 2)))

(assert-list-eq "so far past a place, none behind it, and no more than to the next" '(1.0 0.0 3.0)
	(map (# (n2q (nav-path-past np_ell 0 (np-at %0 9)))) '(1 -5 8)))
(assert-list-eq "nothing is past the last, nor between two the same" (list +double_0 +double_0) (list
	(nav-path-past np_ell 2 (np-at 3 9))
	(nav-path-past (list (np-at 1 0) (np-at 1 0)) 0 (np-at 5 0))))
(assert-list-eq "5 on is round the corner" '(3.0 2.0) (np-xz (nav-path-ahead np_ell 0 +double_5)))
(assert-list-eq "0 on is where it is, and from the last the last" '((3.0 0.0) (3.0 4.0))
	(list (np-xz (nav-path-ahead np_ell 1 +double_0)) (np-xz (nav-path-ahead np_ell 2 +double_1))))
(assert-true "the last is a copy, to be changed" (progn (elem-set (nav-path-ahead np_ell 2 +double_1) 0 +double_9) (= (first (last np_ell)) +double_3)))
(assert-list-eq "at the last place, it is the last" '(2 2) (list (nav-path-on np_ell (np-at 3 5) 0 8) (nav-path-on np_ell (np-at 3 5) 2 8)))

(assert-list-eq "a straight line smoothed is as it was, a corner is rounded and its ends kept" '(((0.0 0.0) (2.0 0.0) (4.0 0.0)) ((0.0 0.0) (2.25 1.0) (3.0 4.0)))
	(list (map np-xz (nav-path-smooth (list (np-at 0 0) (np-at 2 0) (np-at 4 0)) 3)) (map np-xz (nav-path-smooth np_ell))))
;eleven places a unit apart
(defq np_line (nav-path-resample (list (np-at 0 0) (np-at 10 0)) +double_1))
(assert-list-eq "on it: the place passed, though nearer the next, never one back, and no further on than it looks" '(3 3 5 2)
	(list (nav-path-on np_line (np-at 3.4 1) 0 8) (nav-path-on np_line (np-at 3.6 0) 0 8)
		(nav-path-on np_line (np-at 1 0) 5 8) (nav-path-on np_line (np-at 9 0) 0 2)))
