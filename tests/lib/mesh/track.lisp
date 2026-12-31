(report-header "Tracks: the way of one round its wheels, and its links along it")

(import "lib/mesh/track.inc")
(import "lib/consts/numbers.inc")

(defq tk_unit (lambda (z y) (list (n2d z) (n2d y))) tk_near (lambda (a b) (every (# (< (abs (- %0 (n2d %1))) (const (n2d 0.0001)))) a b))
	tk_two (track-path (list (tk_unit 1 0) (tk_unit -1 0)) +double_1/2))
(assert-true "round two wheels, whichever is first: twice between them and once round" (< (abs (- (first tk_two) (+ +double_4 +double_pi))) (const (n2d 0.0001))))
(assert-list-eq "along the top it goes toward more z, along the bottom back" '(:t :t)
	(list (tk_near (track-at tk_two +double_1) '(0 0.5 1 0)) (tk_near (track-at tk_two (+ +double_3 +double_hpi)) '(0 -0.5 -1 0))))
(assert-true "round the front one it goes down" (tk_near (track-at tk_two (+ +double_2 (/ +double_hpi +double_2))) '(1.5 0 0 -1)))
(assert-list-eq "a wheel in the middle that is no lower is not touched, one that is lower is" (list (str (first tk_two)) :t) (list
	(str (first (track-path (list (tk_unit -1 0) (tk_unit 0 0) (tk_unit 1 0)) +double_1/2)))
	(< (first tk_two) (first (track-path (list (tk_unit -1 0) (tk_unit 0 -0.3) (tk_unit 1 0)) +double_1/2)))))
(defq tk_links (track-links tk_two 10 +double_0) tk_one (/ (first tk_two) +double_10))
(assert-list-eq "so many links, and gone on by one of them each is where the next was, and gone back, as well" '((10 :t) :t) (list
	(list (length tk_links)
	(every (# (tk_near %0 %1)) (track-links tk_two 10 tk_one) tk_links))
	(if (every (# (tk_near %0 %1)) (track-links tk_two 10 (* tk_one +double_-3)) tk_links) :t)))

(undef (env) 'tk_unit 'tk_near 'tk_two 'tk_links 'tk_one)
