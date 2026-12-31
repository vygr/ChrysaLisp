;assures lib/math/profile
(report-header "Curves: closed curves, their samples, bends and crossings, and their heights")

(import "lib/math/curve.inc")
(import "lib/math/profile.inc")
(import "lib/consts/numbers.inc")
(defq +tc_1_5 (n2d 1.5) +tc_15 (n2d 15))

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

(defq tc_r (const (n2d 100))
	;tolerances, as doubles: a fixed literal such as 0.0001 is 16.16
	tc_tiny (/ +double_1 (const (n2d 1000000))) tc_small (/ +double_1 (const (n2d 10000))) tc_cm (/ +double_1 (const (n2d 100))))

;a value between the samples, the closed curve 0 4 8 4: at a sample its
;sample, between them the Catmull-Rom curve, round the loop either way
(defq tc_mix (doubles +double_0 +double_4 +double_8 +double_4))
(assert-eq "curve-mix at the first sample, nought" +double_0 (curve-mix tc_mix +double_0))
(assert-list-eq "curve-mix half a sample before the first, the last's half way, curve-mix past the end, round again, curve-mix of one sample, that sample" (list +tc_1_5 (const (n2d 6.5)) +double_7) (list
	(curve-mix tc_mix +double_-1/2)
	(curve-mix tc_mix (const (n2d 5.5)))
	(curve-mix (doubles +double_7) (const (n2d 2.25)))))

;several curves at the one place, in one call: each as (curve-mix) gives
;it, to the bit, at places before the first, between and past the end
(defq tc_mix2 (doubles +double_3 +double_-2 +double_5 +double_1) tc_mix3 (doubles +double_9 +double_9 +double_0 +double_-4)
	tc_curves (list tc_mix tc_mix2 tc_mix3) tc_mixes_sig {(curve-mixes curves at out) wrong_types})
(assert-true "each as curve-mix has it, every place"
	(every (lambda (at)
			(eql (curve-mixes tc_curves at (doubles +double_0 +double_0 +double_0))
				(apply (const doubles) (map (# (curve-mix %0 at)) tc_curves))))
		(list +double_0 +double_1 +double_1/2 +tc_1_5 +double_-1/2 (const (n2d 5.5)) (const (n2d -7.3)) (const (n2d 2.999)))))
(assert-true "into an out longer than the curves, the rest as it was"
	(= (last (curve-mixes tc_curves +double_1 (doubles +double_0 +double_0 +double_0 +double_7))) +double_7))
(assert-error "no curves" (curve-mixes (list) +double_1 (doubles +double_0)) tc_mixes_sig)
(assert-error "an out too short" (curve-mixes tc_curves +double_1 (doubles +double_0 +double_0)) tc_mixes_sig)
(assert-error "curves not as long as each other" (curve-mixes (list tc_mix (doubles +double_1)) +double_1 (doubles +double_0 +double_0)) tc_mixes_sig)
(assert-error "a curve that is a nums" (curve-mixes (list (nums 1 2 3 4)) +double_1 (doubles +double_0)) tc_mixes_sig)
(assert-error "a curve of no samples" (curve-mixes (list (doubles)) +double_1 (doubles +double_0)) tc_mixes_sig)
(assert-error "curve-mix of no samples" (curve-mix (doubles) +double_1) {(curve-mix vs at) wrong_types})
(assert-error "curve-mix at a fixed" (curve-mix tc_mix 1.0) {(curve-mix vs at) wrong_types})
(assert-error "curve-mix of floats" (curve-mix (floats +float_1) +double_1) {(curve-mix vs at) wrong_types})

;the angle of two closed curves' point: at a sample its samples', half way
;along a curve of ones and the curve 0 4 8 4, of the point 1 1.5
(defq tc_ones (doubles +double_1 +double_1 +double_1 +double_1))
(assert-eq "curve-angle at a sample, its samples' angle" (atan2 +double_8 +double_1) (curve-angle tc_ones tc_mix +double_2))
(assert-eq "curve-angle round the loop again" (atan2 +tc_1_5 +double_1) (curve-angle tc_ones tc_mix (const (n2d 4.5))))
(assert-error "curve-angle of curves of other lengths" (curve-angle tc_ones (doubles +double_1) +double_1) {(curve-angle xs zs at) wrong_types})
(assert-error "curve-angle of no samples" (curve-angle (doubles) (doubles) +double_1) {(curve-angle xs zs at) wrong_types})

;a cubic Hermite curve: at its start its start and its way, at its end its
;end and its way, half way from 0 to 4, flat at both ends, 2 along, at 2
;going 3
(defq tc_h0 (curve-hermite +double_1 +double_3 +double_4 +double_-2 +double_2 +double_0)
	tc_h1 (curve-hermite +double_1 +double_3 +double_4 +double_-2 +double_2 +double_2)
	tc_hm (curve-hermite +double_0 +double_0 +double_4 +double_0 +double_2 +double_1))
(assert-list-eq "curve-hermite where it starts and its way, where it ends and its way, half way between and its way" (list +double_1 +double_3 +double_4 +double_-2 +double_2 +double_3) (list
	(first tc_h0)
	(second tc_h0)
	(first tc_h1)
	(second tc_h1)
	(first tc_hm)
	(second tc_hm)))
(assert-error "curve-hermite of a fixed" (curve-hermite 1.0 +double_0 +double_0 +double_0 +double_1 +double_0) {(curve-hermite a0 m0 a1 m1 len d) wrong_types})

;round the loop
(assert-list-eq "samples apart round the loop, the short way, samples apart, along it" '(3 40) (list
	(curve-apart 1 98 100)
	(curve-apart 10 50 100)))

;sampled a step apart, and how it turns
(bind '(xs zs) (tc-circle 2000 tc_r))
(bind '(cxs czs step) (curve-resample xs zs +double_2))
(defq tc_n (length cxs))
(assert-true "resampled a whole number round, each a step apart, a little over the most asked"
	(and (>= step +double_2) (< step (const (n2d 2.1))) (tc-near (* step (n2d tc_n)) (* +double_2pi tc_r) (/ +double_1 +double_10))))
(assert-list-eq "each sample a step from the next, those that are not" '() (filter (lambda (i)
		(defq j (% (inc i) tc_n) dx (- (elem-get cxs j) (elem-get cxs i)) dz (- (elem-get czs j) (elem-get czs i)))
		(not (tc-near (sqrt (+ (* dx dx) (* dz dz))) step tc_cm)))
	'(0 7 100 200)))
(assert-true "a circle turns 1 over its radius, to the left as it goes round counter clockwise"
	(every (# (tc-near (curve-turn cxs czs %0) (/ +double_1 tc_r) tc_small)) '(0 50 150 -1)))
(bind '(txs tzs ks) (curve-ways cxs czs step 4))
(assert-true "its ways are of length 1 and its sharpness 1 over its radius"
	(and (tc-near (+ (* (elem-get txs 9) (elem-get txs 9)) (* (elem-get tzs 9) (elem-get tzs 9))) +double_1 tc_tiny)
		(tc-near (elem-get ks 9) (/ +double_1 tc_r) tc_small)))
(assert-true "a circle has no kink" (curve-smooth? cxs czs (const (n2d 0.7))))

;rounding: a circle no tighter than asked is as it was, a square's corners
;are eased to the radius asked
(bind '(rxs rzs rstep) (curve-round cxs czs step +double_2 +tc_15 60 8 4000))
(assert-true "a curve no tighter than asked is left as it was"
	(and (eql rxs cxs) (eql rzs czs) (= rstep step)))
(defq sq (list (doubles) (doubles)))
(each (lambda ((x0 z0 x1 z1))
		(times +tc_side
			(defq f (/ (n2d (!)) +tc_side_d))
			(push (first sq) (+ x0 (* f (- x1 x0))))
			(push (second sq) (+ z0 (* f (- z1 z0))))))
	(map (# (map (const n2d) %0)) '((0 0 400 0) (400 0 400 400) (400 400 0 400) (0 400 0 0))))
(bind '(sxs szs sstep) (curve-resample (first sq) (second sq) +double_2))
(defq tc_sharp +double_0)
(times (length sxs) (setq tc_sharp (max tc_sharp (abs (curve-turn sxs szs (!))))))
(assert-true "a square's corners turn sharper than 15 m" (> tc_sharp (/ +double_1 +tc_15)))
(bind '(qxs qzs qstep) (curve-round sxs szs sstep +double_2 +tc_15 60 8 4000))
(defq tc_sharp +double_0)
(times (length qxs) (setq tc_sharp (max tc_sharp (abs (curve-turn qxs qzs (!))))))
(assert-true "rounded, none turns sharper than 15 m, to a part in a hundred"
	(<= tc_sharp (* (/ +double_1 +tc_15) (const (n2d 1.01)))))

;crossings: a figure of eight crosses itself once, a loop not at all
(defun tc-crossings (shape lobes)
	(bind '(xs zs) (curve-dense (curve-controls shape lobes 12 +tc_knot_r +double_0 +double_0
		(fill (doubles) 24 +double_1/2) +tc_wander +tc_wide +tc_swell) 40 +double_1/4))
	(bind '(xs zs step) (curve-resample xs zs +double_2))
	(defq far (n2i (/ +tc_far step)))
	(length (curve-crosses xs zs (curve-grid xs zs +tc_cell) +tc_cell far)))
(assert-list-eq "a loop never crosses itself, a figure of eight the once, a ring of three three times" '(0 1 3)
	(list (tc-crossings :loop 0) (tc-crossings :knot 2) (tc-crossings :ring 3)))

;the elimination, and a profile
(defq tc_x (profile-solve (list (list +double_2 +double_1) (list +double_1 +double_3)) (list +double_3 +double_5)))
(assert-true "the elimination solves 2x + y = 3, x + 3y = 5"
	(and (tc-near (first tc_x) (/ +double_4 +double_5) tc_tiny) (tc-near (second tc_x) (/ +double_7 +double_5) tc_tiny)))
(defq tc_n 2000 tc_step +double_2 tc_grade (const (n2d 0.06))
	tc_hs (profile-make tc_n tc_step (const (n2d 40)) tc_grade (list (list 300 1300)) (list (const (n2d 7.5)))
		(fill (doubles) 24 +double_1/2) (list 12 (const (n2d 500)) (const (n2d 600)) (const (n2d 500)) (const (n2d 0.8)) 12 (const (n2d 1.001)) (const (n2d 0.3)) (const (n2d 0.86)))))
(assert-eq "a profile has a height for each sample" tc_n (length tc_hs))
(assert-true "it keeps to its grade"
	(<= (profile-steepest tc_hs tc_step) (* tc_grade (const (n2d 1.001)))))
(assert-true "its crossing clears by just what is asked, whichever way round"
	(tc-near (abs (- (elem-get tc_hs 300) (elem-get tc_hs 1300))) (const (n2d 7.5)) tc_small))
(assert-true "its running mean of a level line is the line"
	(every (# (tc-near %0 +double_3 tc_tiny)) (profile-box (fill (doubles) 50 +double_3) 5)))

;an open curve through keys of any many numbers: at each key it is the key,
;and of keys on a line, evenly apart, it is that line
(defq tc_keys '((0 5 1) (1 2 1) (4 0 3) (4 -3 9)) tc_way (curve-through tc_keys 4))
(assert-true "is at each of them" (every (lambda (key) (every (const =) (map (const n2d) key) (elem-get tc_way (* 4 (!))))) tc_keys))
(assert-true "along a line it is that line, inside its ends"
	(some! (# (< (abs (- (first %0) (* (n2d (!)) +double_1/2))) (const (n2d 0.0001)))) (list (curve-through '((0) (2) (4) (6)) 4)) :t 4 9))
(assert-eq "one key is itself" 1 (length (curve-through '((1 2)) 4)))

;eight samples there and back, a unit apart: two ways across, and the line too near itself but where it crosses
(assert-list-eq "the sine of a square crossing, and of two along each other" (list +double_1 +double_0)
	(map (# (curve-sine (doubles +double_1 +double_0) (doubles +double_0 +double_1) 0 %0)) '(1 0)))
(defq tc_bx (apply (const doubles) (map (const n2d) '(0 10 20 30 30 20 10 0))) tc_bz (apply (const doubles) (map (const n2d) '(0 0 0 0 1 1 1 1)))
	tc_bg (curve-grid tc_bx tc_bz +tc_cell))
(assert-list-eq "a line there and back is not clear by two, is by a half, and is where it crosses" '(:nil :t :t)
	(list (curve-clear? tc_bx tc_bz tc_bg +tc_cell +double_2 2 '() 3) (curve-clear? tc_bx tc_bz tc_bg +tc_cell +double_1/2 2 '() 3)
		(curve-clear? tc_bx tc_bz tc_bg +tc_cell +double_2 2 '((1 6)) 3)))
