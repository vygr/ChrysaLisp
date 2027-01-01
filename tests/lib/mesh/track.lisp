(report-header "Tracks: the way of one round its wheels, and its links along it")

(import "lib/mesh/track.inc")
(import "lib/consts/numbers.inc")

(defq tk_unit (lambda (z y) (list (n2d z) (n2d y))) tk_near (lambda (a b) (every (# (< (abs (- %0 (n2d %1))) 0.0001d)) a b))
	tk_two (track-path (list (tk_unit 1 0) (tk_unit -1 0)) 0.5d))
(assert-true "round two wheels, whichever is first: twice between them and once round" (< (abs (- (first tk_two) (+ 4d +double_pi))) 0.0001d))
(assert-list-eq "along the top it goes toward more z, along the bottom back" '(:t :t)
	(list (tk_near (track-at tk_two 1d) '(0 0.5 1 0)) (tk_near (track-at tk_two (+ 3d +double_hpi)) '(0 -0.5 -1 0))))
(assert-true "round the front one it goes down" (tk_near (track-at tk_two (+ 2d (/ +double_hpi 2d))) '(1.5 0 0 -1)))
(assert-list-eq "a wheel in the middle that is no lower is not touched, one that is lower is" (list (str (first tk_two)) :t) (list
	(str (first (track-path (list (tk_unit -1 0) (tk_unit 0 0) (tk_unit 1 0)) 0.5d)))
	(< (first tk_two) (first (track-path (list (tk_unit -1 0) (tk_unit 0 -0.3) (tk_unit 1 0)) 0.5d)))))
(defq tk_links (track-links tk_two 10 0d) tk_one (/ (first tk_two) 10d))
(assert-list-eq "so many links, and gone on by one of them each is where the next was, and gone back, as well" '((10 :t) :t) (list
	(list (length tk_links)
	(every (# (tk_near %0 %1)) (track-links tk_two 10 tk_one) tk_links))
	(if (every (# (tk_near %0 %1)) (track-links tk_two 10 (* tk_one -3d)) tk_links) :t)))

(undef (env) 'tk_unit 'tk_near 'tk_two 'tk_links 'tk_one)
