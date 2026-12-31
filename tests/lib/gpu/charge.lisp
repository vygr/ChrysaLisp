(report-header "GPU: a gun's charge, and the gauges of a pair")

(import "lib/gpu/charge.inc")

;a shot a quarter of it, one a second, back after two at a half a second
(defq +ch_after (n2d 1.5) +ch_pixel (n2d 0.001) +ch_near (n2d 0.0001) ch_gun (Charge +double_1/4 +double_1 +double_2 +double_1/2))
(assert-list-eq "full, ready" (list +double_1 :t) (list
	(get :level ch_gun)
	(if (. ch_gun :ready? +double_0) :t)))
(. ch_gun :spend +double_0)
(assert-eq "a shot of it gone" (const (n2d 0.75)) (get :level ch_gun))
(assert-list-eq "not so soon after, then enough for three, not for four" '(:t :t :t) (list
	(not (. ch_gun :ready? +double_1/2))
	(if (. ch_gun :ready? +ch_after +double_3) :t)
	(not (. ch_gun :ready? +ch_after +double_4))))
(assert-list-eq "none back at once, back once still, and no more than full" (list (const (n2d 0.75)) (const (n2d 0.875)) +double_1) (list
	(get :level (. ch_gun :step +double_1 +double_1/4))
	(get :level (. ch_gun :step +double_3 +double_1/4))
	(get :level (. ch_gun :step +double_4 +double_10))))
(each (# (. ch_gun :spend %0)) (list +double_5 +double_6 +double_7 +double_8))
(assert-list-eq "spent, nothing to fire" (list +double_0 :t) (list
	(get :level ch_gun)
	(not (. ch_gun :ready? +double_10))))

;the gauges: full, a red, an amber and a green; empty, all dark
(defq ch_bars (lambda (a b) (charge-bars (list a b) 1 +bar_files :nil (const (doubles +double_0 +double_0 +double_0))
	(const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_1 +double_0)) (const (doubles +double_0 +double_0 +double_-1))
	+ch_pixel +double_1 +double_1/2 +double_2)))
(assert-list-eq "full, empty" '(6 2) (list
	(length (ch_bars +double_1 +double_1))
	(length (ch_bars +double_0 +double_0))))
(defq ch_more (lambda (c) (length (charge-bars (list +double_1 +double_1 c) 1 +bar_files :nil (const (doubles +double_0 +double_0 +double_0))
	(const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_1 +double_0)) (const (doubles +double_0 +double_0 +double_-1))
	+ch_pixel +double_1 +double_1/2 +double_2))))
(assert-list-eq "a third in the middle, none of it, some and all" '(7 8 7) (map ch_more (list +double_0 +double_1/2 +double_1)))
(assert-eq "a third, and full" 6 (length (ch_bars +double_1/3 +double_1)))

;counts going down: how long each part is, thousandths of the view's half
;width, and how far down its bar is
(defq ch_count (lambda (counts)
	(count-bars counts '(:left :past :lit) 1 +bar_files :nil (const (doubles +double_0 +double_0 +double_0))
		(const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_1 +double_0)) (const (doubles +double_0 +double_0 +double_-1))
		+ch_pixel +double_1 +double_1/2 +double_2)))
(defq ch_counts (lambda (counts)
	(map (# (defq m (second (first (second %0)))) (list (n2i (+ (* (abs (third m)) (const (n2d 500))) +double_1/2)) (elem-get m 7)))
		(ch_count counts)))
	ch_long (first (first (ch_counts '((5 5))))))
(assert-list-eq "all of it left, all its bar, a quarter left, and none, all one, each under the last" (list :t (list (/ ch_long 4) (- ch_long (/ ch_long 4)) ch_long) :t) (list
	(> ch_long 0)
	(map (const first) (ch_counts '((25 100) (0 100))))
	(if (apply (const >) (map (const second) (ch_counts '((0 1) (0 1) (0 1))))) :t)))
(assert-list-eq "what is left, past it, and lit at none, none, no bars" '((:left :past :lit) 0) (list
	(map (# (second (first (third %0)))) (ch_count '((25 100) (0 100))))
	(length (ch_counts '()))))

;the sight: four arms round where a way goes, none over it, as far ahead
;at the view's edge as in its middle
(defq ch_places (lambda (way)
	(map (# (defq m (second (first (second %0)))) (doubles (elem-get m 3) (elem-get m 7) (elem-get m 11)))
		(gun-sight way 1 +bar_files :nil (const (doubles +double_0 +double_0 +double_0)) (const (doubles +double_1 +double_0 +double_0))
			(const (doubles +double_0 +double_1 +double_0)) (const (doubles +double_0 +double_0 +double_-1)) +ch_pixel +double_2)))
	ch_mid (ch_places (const (doubles +double_0 +double_0 +double_-1)))
	ch_edge (ch_places (const (doubles +double_1 +double_1/2 +double_-1))))
(assert-list-eq "four arms, round the middle, not over it, each as far ahead at the edge" '(4 :t :t) (list
	(length ch_mid)
	(if (every (# (> (+ (abs (first %0)) (abs (second %0))) (const (n2d 0.02)))) ch_mid) :t)
	(if (every (# (= (third %0) +double_-2)) (cat ch_mid ch_edge)) :t)))
(assert-true "where the way goes" (< (abs (- (* (+ (first (first ch_edge)) (first (second ch_edge))) +double_1/2) +double_2)) +ch_near))

;a shot fired on the move: at its own speed from the gun that fired it, and
;through what it was aimed at
(defq chg_speed (const (n2d 100)) chg_from (doubles (const (n2d 5.5)) (const (n2d 3.5)) +double_0) chg_to (doubles +double_2 +double_0 (const (n2d -90))))
(assert-list-eq "as fast as it is from its gun, and through what it is aimed at, that still or on the move: the guns whose shot is not" '() (filter (lambda (own)
		(defq shot (shot-vel chg_from chg_to own chg_speed) way (nums-sub chg_to chg_from))
		(nand (< (abs (- (vec-length (nums-sub shot own)) chg_speed)) +ch_near) (< (vec-dist (vec-norm shot) (vec-norm way)) +ch_near)))
	(list (const (doubles +double_0 +double_0 +double_0)) (const (doubles (n2d 60) (n2d -20) (n2d -80))))))

;given twice full: kept, not trimmed, till fired back, then as any other
(defq ch_over (Charge +double_1/2 +double_0 +double_0 +double_1))
(def ch_over :level +double_2)
(. ch_over :step +double_1 +double_1)
(assert-list-eq "over full it is kept, its bar stands for that" (list +double_2 +double_2) (list
	(get :level ch_over)
	(get :scale ch_over)))
;how long each part of the left bar is, of the whole
(defq ch_parts (lambda (level scale)
	(defq all (map (# (abs (third (second (first (second %0))))))
			(charge-bars (list level) 1 +bar_files :nil (const (doubles +double_0 +double_0 +double_0))
				(const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_1 +double_0)) (const (doubles +double_0 +double_0 +double_-1))
				+ch_pixel +double_1 +double_1/2 +double_2 (list scale))) sum (reduce (const +) all))
	(map (# (n2i (+ (/ (* %0 (const (n2d 1000))) sum) +double_1/2))) all)))
(assert-list-eq "of one, red, amber, green, of two, red and amber half as long, half of that fired, half dark" '((250 250 500) (125 125 750) (125 125 250 500)) (list
	(ch_parts +double_1 +double_1)
	(ch_parts +double_2 +double_2)
	(ch_parts +double_1 +double_2)))
(. ch_over :spend +double_1)
(times 40 (. ch_over :step +double_1 +double_1/20))
(assert-true "and for what is left as it is fired" (< (abs (- (get :scale ch_over) (get :level ch_over))) +ch_near))
(times 2 (. ch_over :spend +double_1))
(assert-eq "fired back to its own" +double_1/2 (get :level ch_over))
(. ch_over :step +double_2 +double_10)
(assert-list-eq "it comes back to full, no more, and its bar to its own scale" (list +double_1 +double_1) (list
	(get :level ch_over)
	(get :scale ch_over)))
