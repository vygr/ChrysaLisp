(report-header "GPU: a gun's charge, and the gauges of a pair")

(import "lib/gpu/charge.inc")

;a shot a quarter of it, one a second, back after two at a half a second
(defq +ch_after (n2d 1.5) +ch_pixel (n2d 0.001) +ch_near (n2d 0.0001) ch_gun (Charge +double_1/4 +double_1 +double_2 +double_1/2))
(assert-eq "full" +double_1 (get :level ch_gun))
(assert-true "ready" (. ch_gun :ready? +double_0))
(. ch_gun :spend +double_0)
(assert-eq "a shot of it gone" (const (n2d 0.75)) (get :level ch_gun))
(assert-true "not so soon after" (not (. ch_gun :ready? +double_1/2)))
(assert-true "ready again" (. ch_gun :ready? +ch_after))
(assert-true "enough for three" (. ch_gun :ready? +ch_after +double_3))
(assert-true "not for four" (not (. ch_gun :ready? +ch_after +double_4)))
(assert-eq "none back at once" (const (n2d 0.75)) (get :level (. ch_gun :step +double_1 +double_1/4)))
(assert-eq "back once still" (const (n2d 0.875)) (get :level (. ch_gun :step +double_3 +double_1/4)))
(assert-eq "and no more than full" +double_1 (get :level (. ch_gun :step +double_4 +double_10)))
(each (# (. ch_gun :spend %0)) (list +double_5 +double_6 +double_7 +double_8))
(assert-eq "spent" +double_0 (get :level ch_gun))
(assert-true "nothing to fire" (not (. ch_gun :ready? +double_10)))

;the gauges: full, a red, an amber and a green; empty, all dark
(defq ch_bars (lambda (a b) (charge-bars (list a b) 1 +bar_files :nil (const (doubles +double_0 +double_0 +double_0))
	(const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_1 +double_0)) (const (doubles +double_0 +double_0 +double_-1))
	+ch_pixel +double_1 +double_1/2 +double_2)))
(assert-eq "full" 6 (length (ch_bars +double_1 +double_1)))
(assert-eq "empty" 2 (length (ch_bars +double_0 +double_0)))
(defq ch_more (lambda (c) (length (charge-bars (list +double_1 +double_1 c) 1 +bar_files :nil (const (doubles +double_0 +double_0 +double_0))
	(const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_1 +double_0)) (const (doubles +double_0 +double_0 +double_-1))
	+ch_pixel +double_1 +double_1/2 +double_2))))
(assert-list-eq "a third in the middle, none of it, some and all" '(7 8 7) (map ch_more (list +double_0 +double_1/2 +double_1)))
(assert-eq "a third, and full" 6 (length (ch_bars +double_1/3 +double_1)))

;the sight: four arms round where a way goes, none over it, as far ahead
;at the view's edge as in its middle
(defq ch_places (lambda (way)
	(map (# (defq m (second (first (second %0)))) (doubles (elem-get m 3) (elem-get m 7) (elem-get m 11)))
		(gun-sight way 1 +bar_files :nil (const (doubles +double_0 +double_0 +double_0)) (const (doubles +double_1 +double_0 +double_0))
			(const (doubles +double_0 +double_1 +double_0)) (const (doubles +double_0 +double_0 +double_-1)) +ch_pixel +double_2)))
	ch_mid (ch_places (const (doubles +double_0 +double_0 +double_-1)))
	ch_edge (ch_places (const (doubles +double_1 +double_1/2 +double_-1))))
(assert-eq "four arms" 4 (length ch_mid))
(assert-true "round the middle, not over it" (every (# (> (+ (abs (first %0)) (abs (second %0))) (const (n2d 0.02)))) ch_mid))
(assert-true "each as far ahead at the edge" (every (# (= (third %0) +double_-2)) (cat ch_mid ch_edge)))
(assert-true "where the way goes" (< (abs (- (* (+ (first (first ch_edge)) (first (second ch_edge))) +double_1/2) +double_2)) +ch_near))

;a shot fired on the move: at its own speed from the gun that fired it, and
;through what it was aimed at
(defq chg_speed (const (n2d 100)) chg_from (doubles (const (n2d 5.5)) (const (n2d 3.5)) +double_0) chg_to (doubles +double_2 +double_0 (const (n2d -90))))
(each (lambda (own)
		(defq shot (shot-vel chg_from chg_to own chg_speed) way (nums-sub chg_to chg_from))
		(assert-true "as fast as it is, from its gun" (< (abs (- (vec-length (nums-sub shot own)) chg_speed)) +ch_near))
		(assert-true "through what it is aimed at" (< (vec-dist (vec-norm shot) (vec-norm way)) +ch_near)))
	(list (const (doubles +double_0 +double_0 +double_0)) (const (doubles (n2d 60) (n2d -20) (n2d -80))) (const (doubles (n2d -30) +double_0 (n2d 40)))))
