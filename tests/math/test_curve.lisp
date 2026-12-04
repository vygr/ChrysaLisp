(report-header "Curves: closed curves, their samples, bends and crossings, and their heights")

(import "lib/math/curve.inc")
(import "lib/math/profile.inc")

;a side of the square in points; the knots' radius, how far their
;control points wander, how wide a knot is, how much a ring swells; how
;far apart along a curve parts are that may cross, and the grid's cell
(defq +tc_side 200 +tc_side_d (n2d 200) +tc_knot_r (n2d 300) +tc_wander (n2d 0.35) +tc_wide (n2d 2.4)
	+tc_swell (n2d 0.3) +tc_far (n2d 150) +tc_cell (n2d 50))

(defun tc-near (a b tol)
	(<= (abs (- a b)) tol))

;a circle of n points of radius r, and a square, a corner a quarter of the
;way round each side
(defun tc-circle (n r)
	(defq xs (doubles) zs (doubles))
	(times n
		(defq a (/ (* +double_2pi (n2d (!))) (n2d n)))
		(push xs (* r (cos a)))
		(push zs (* r (sin a))))
	(list xs zs))

(defq tc_r (n2d 100)
	;tolerances, as doubles: a fixed literal such as 0.0001 is 16.16
	tc_tiny (/ +double_1 (n2d 1000000)) tc_small (/ +double_1 (n2d 10000)) tc_cm (/ +double_1 (n2d 100)))

;round the loop
(assert-eq "samples apart round the loop, the short way" 3 (curve-apart 1 98 100))
(assert-eq "samples apart, along it" 40 (curve-apart 10 50 100))

;sampled a step apart, and how it turns
(bind '(xs zs) (tc-circle 2000 tc_r))
(bind '(cxs czs step) (curve-resample xs zs (n2d 2)))
(defq tc_n (length cxs))
(assert-true "resampled a whole number round, each a step apart, a little over the most asked"
	(and (>= step (n2d 2)) (< step (n2d 2.1)) (tc-near (* step (n2d tc_n)) (* +double_2pi tc_r) (/ +double_1 (n2d 10)))))
(assert-true "each sample a step from the next"
	(every (lambda (i)
			(defq j (% (inc i) tc_n) dx (- (elem-get cxs j) (elem-get cxs i)) dz (- (elem-get czs j) (elem-get czs i)))
			(tc-near (sqrt (+ (* dx dx) (* dz dz))) step tc_cm))
		'(0 7 100 200)))
(assert-true "a circle turns 1 over its radius, to the left as it goes round counter clockwise"
	(every (# (tc-near (curve-turn cxs czs %0) (/ +double_1 tc_r) tc_small)) '(0 50 150 -1)))
(bind '(txs tzs ks) (curve-ways cxs czs step 4))
(assert-true "its ways are of length 1 and its sharpness 1 over its radius"
	(and (tc-near (+ (* (elem-get txs 9) (elem-get txs 9)) (* (elem-get tzs 9) (elem-get tzs 9))) +double_1 tc_tiny)
		(tc-near (elem-get ks 9) (/ +double_1 tc_r) tc_small)))
(assert-true "a circle has no kink" (curve-smooth? cxs czs (n2d 0.7)))

;rounding: a circle no tighter than asked is as it was, a square's corners
;are eased to the radius asked
(bind '(rxs rzs rstep) (curve-round cxs czs step (n2d 2) (n2d 15) 60 8 4000))
(assert-true "a curve no tighter than asked is left as it was"
	(and (eql rxs cxs) (eql rzs czs) (= rstep step)))
(defq sq (list (doubles) (doubles)))
(each (lambda ((x0 z0 x1 z1))
		(times +tc_side
			(defq f (/ (n2d (!)) +tc_side_d))
			(push (first sq) (+ x0 (* f (- x1 x0))))
			(push (second sq) (+ z0 (* f (- z1 z0))))))
	(map (# (map (const n2d) %0)) '((0 0 400 0) (400 0 400 400) (400 400 0 400) (0 400 0 0))))
(bind '(sxs szs sstep) (curve-resample (first sq) (second sq) (n2d 2)))
(defq tc_sharp +double_0)
(times (length sxs) (setq tc_sharp (max tc_sharp (abs (curve-turn sxs szs (!))))))
(assert-true "a square's corners turn sharper than 15 m" (> tc_sharp (/ +double_1 (n2d 15))))
(bind '(qxs qzs qstep) (curve-round sxs szs sstep (n2d 2) (n2d 15) 60 8 4000))
(defq tc_sharp +double_0)
(times (length qxs) (setq tc_sharp (max tc_sharp (abs (curve-turn qxs qzs (!))))))
(assert-true "rounded, none turns sharper than 15 m, to a part in a hundred"
	(<= tc_sharp (* (/ +double_1 (n2d 15)) (n2d 1.01))))

;crossings: a figure of eight crosses itself once, a loop not at all
(defun tc-crossings (shape lobes)
	(bind '(xs zs) (curve-dense (curve-controls shape lobes 12 +tc_knot_r +double_0 +double_0
		(fill (doubles) 24 +double_1/2) +tc_wander +tc_wide +tc_swell) 40 +double_1/4))
	(bind '(xs zs step) (curve-resample xs zs +double_2))
	(defq far (n2i (/ +tc_far step)))
	(length (curve-crosses xs zs (curve-grid xs zs +tc_cell) +tc_cell far)))
(assert-eq "a loop never crosses itself" 0 (tc-crossings :loop 0))
(assert-eq "a figure of eight crosses itself once" 1 (tc-crossings :knot 2))
(assert-eq "a ring of three crosses itself three times" 3 (tc-crossings :ring 3))

;the elimination, and a profile
(defq tc_x (profile-solve (list (list (n2d 2) +double_1) (list +double_1 (n2d 3))) (list (n2d 3) (n2d 5))))
(assert-true "the elimination solves 2x + y = 3, x + 3y = 5"
	(and (tc-near (elem-get tc_x 0) (/ (n2d 4) (n2d 5)) tc_tiny) (tc-near (elem-get tc_x 1) (/ (n2d 7) (n2d 5)) tc_tiny)))
(defq tc_n 2000 tc_step (n2d 2) tc_grade (n2d 0.06)
	tc_hs (profile-make tc_n tc_step (n2d 40) tc_grade (list (list 300 1300)) (list (n2d 7.5))
		(fill (doubles) 24 +double_1/2) (list 12 (n2d 500) (n2d 600) (n2d 500) (n2d 0.8) 12 (n2d 1.001) (n2d 0.3) (n2d 0.86))))
(assert-eq "a profile has a height for each sample" tc_n (length tc_hs))
(assert-true "it keeps to its grade"
	(<= (profile-steepest tc_hs tc_step) (* tc_grade (n2d 1.001))))
(assert-true "its crossing clears by just what is asked, whichever way round"
	(tc-near (abs (- (elem-get tc_hs 300) (elem-get tc_hs 1300))) (n2d 7.5) tc_small))
(assert-true "its running mean of a level line is the line"
	(every (# (tc-near %0 +double_3 tc_tiny)) (profile-box (fill (doubles) 50 +double_3) 5)))

