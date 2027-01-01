(report-header "GPU: a gun's charge, and the gauges of a pair")

(import "lib/consts/numbers.inc")
(import "lib/gpu/charge.inc")

;a shot a quarter of it, one a second, back after two at a half a second
(defq +ch_after 1.5d +ch_pixel 0.001d +ch_near 0.0001d ch_gun (Charge 0.25d 1d 2d 0.5d))
(assert-list-eq "full, ready" (list 1d :t) (list
	(get :level ch_gun)
	(if (. ch_gun :ready? 0d) :t)))
(. ch_gun :spend 0d)
(assert-eq "a shot of it gone" 0.75d (get :level ch_gun))
(assert-list-eq "not so soon after, then enough for three, not for four" '(:t :t :t) (list
	(not (. ch_gun :ready? 0.5d))
	(if (. ch_gun :ready? +ch_after 3d) :t)
	(not (. ch_gun :ready? +ch_after 4d))))
(assert-list-eq "none back at once, back once still, and no more than full" (list 0.75d 0.875d 1d) (list
	(get :level (. ch_gun :step 1d 0.25d))
	(get :level (. ch_gun :step 3d 0.25d))
	(get :level (. ch_gun :step 4d 10d))))
(each (# (. ch_gun :spend %0)) (list 5d 6d 7d 8d))
(assert-list-eq "spent, nothing to fire" (list 0d :t) (list
	(get :level ch_gun)
	(not (. ch_gun :ready? 10d))))

;the gauges: full, a red, an amber and a green; empty, all dark
(defq ch_bars (lambda (a b) (charge-bars (list a b) 1 +bar_files :nil (const (doubles 0d 0d 0d))
	(const (doubles 1d 0d 0d)) (const (doubles 0d 1d 0d)) (const (doubles 0d 0d -1d))
	+ch_pixel 1d 0.5d 2d)))
(assert-list-eq "full, empty" '(6 2) (list
	(length (ch_bars 1d 1d))
	(length (ch_bars 0d 0d))))
(defq ch_more (lambda (c) (length (charge-bars (list 1d 1d c) 1 +bar_files :nil (const (doubles 0d 0d 0d))
	(const (doubles 1d 0d 0d)) (const (doubles 0d 1d 0d)) (const (doubles 0d 0d -1d))
	+ch_pixel 1d 0.5d 2d))))
(assert-list-eq "a third in the middle, none of it, some and all" '(7 8 7) (map ch_more (list 0d 0.5d 1d)))
(assert-eq "a third, and full" 6 (length (ch_bars +double_1/3 1d)))

;counts going down: how long each part is, thousandths of the view's half
;width, and how far down its bar is
(defq ch_count (lambda (counts)
	(count-bars counts '(:left :past :lit) 1 +bar_files :nil (const (doubles 0d 0d 0d))
		(const (doubles 1d 0d 0d)) (const (doubles 0d 1d 0d)) (const (doubles 0d 0d -1d))
		+ch_pixel 1d 0.5d 2d)))
(defq ch_counts (lambda (counts)
	(map (# (defq m (second (first (second %0)))) (list (n2i (+ (* (abs (third m)) 500d) 0.5d)) (elem-get m 7)))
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
		(gun-sight way 1 +bar_files :nil (const (doubles 0d 0d 0d)) (const (doubles 1d 0d 0d))
			(const (doubles 0d 1d 0d)) (const (doubles 0d 0d -1d)) +ch_pixel 2d)))
	ch_mid (ch_places (const (doubles 0d 0d -1d)))
	ch_edge (ch_places (const (doubles 1d 0.5d -1d))))
(assert-list-eq "four arms, round the middle, not over it, each as far ahead at the edge" '(4 :t :t) (list
	(length ch_mid)
	(if (every (# (> (+ (abs (first %0)) (abs (second %0))) 0.02d)) ch_mid) :t)
	(if (every (# (= (third %0) -2d)) (cat ch_mid ch_edge)) :t)))
(assert-true "where the way goes" (< (abs (- (* (+ (first (first ch_edge)) (first (second ch_edge))) 0.5d) 2d)) +ch_near))

;a shot fired on the move: at its own speed from the gun that fired it, and
;through what it was aimed at
(defq chg_speed 100d chg_from (doubles 5.5d 3.5d 0d) chg_to (doubles 2d 0d -90d))
(assert-list-eq "as fast as it is from its gun, and through what it is aimed at, that still or on the move: the guns whose shot is not" '() (filter (lambda (own)
		(defq shot (shot-vel chg_from chg_to own chg_speed) way (nums-sub chg_to chg_from))
		(nand (< (abs (- (vec-length (nums-sub shot own)) chg_speed)) +ch_near) (< (vec-dist (vec-norm shot) (vec-norm way)) +ch_near)))
	(list (const (doubles 0d 0d 0d)) (const (doubles 60d -20d -80d)))))

;given twice full: kept, not trimmed, till fired back, then as any other
(defq ch_over (Charge 0.5d 0d 0d 1d))
(def ch_over :level 2d)
(. ch_over :step 1d 1d)
(assert-list-eq "over full it is kept, its bar stands for that" (list 2d 2d) (list
	(get :level ch_over)
	(get :scale ch_over)))
;how long each part of the left bar is, of the whole
(defq ch_parts (lambda (level scale)
	(defq all (map (# (abs (third (second (first (second %0))))))
			(charge-bars (list level) 1 +bar_files :nil (const (doubles 0d 0d 0d))
				(const (doubles 1d 0d 0d)) (const (doubles 0d 1d 0d)) (const (doubles 0d 0d -1d))
				+ch_pixel 1d 0.5d 2d (list scale))) sum (reduce (const +) all))
	(map (# (n2i (+ (/ (* %0 1000d) sum) 0.5d))) all)))
(assert-list-eq "of one, red, amber, green, of two, red and amber half as long, half of that fired, half dark" '((250 250 500) (125 125 750) (125 125 250 500)) (list
	(ch_parts 1d 1d)
	(ch_parts 2d 2d)
	(ch_parts 1d 2d)))
(. ch_over :spend 1d)
(times 40 (. ch_over :step 1d 0.05d))
(assert-true "and for what is left as it is fired" (< (abs (- (get :scale ch_over) (get :level ch_over))) +ch_near))
(times 2 (. ch_over :spend 1d))
(assert-eq "fired back to its own" 0.5d (get :level ch_over))
(. ch_over :step 2d 10d)
(assert-list-eq "it comes back to full, no more, and its bar to its own scale" (list 1d 1d) (list
	(get :level ch_over)
	(get :scale ch_over)))
