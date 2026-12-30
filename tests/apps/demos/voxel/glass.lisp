;assures apps/demos/voxel/glass
(report-header "Voxel's glass: panes that stay in their frames, break when they are struck hard, and are made whole")
(import "apps/demos/voxel/glass.inc")
(import "apps/demos/voxel/stander.inc")
(import "./set_kit.inc")

;a pane cut unevenly, what is let go of a ball and nothing else
(defq vg_across (map (const n2d) '(-30 -8 30)) vg_up (map (const n2d) '(-40 -10 12 40)) +vg_thick +double_1 vg_kit (glass-kit '(1) +vg_thick vg_across vg_up)
	vg_shapes (cat (list (list (nest-shape (nest-part +nest_kind_ball 1 '(5))) :ball)) (map (# (list %0 :thing)) (second vg_kit))) +vg_ball 0 +vg_pane 1
	+vg_shards 6 +vg_area (n2d (* 60 80)) +vg_near (n2d 0.001))

(defun vg-near? (a b)
	; (vg-near? a b) -> :t | :nil
	(< (abs (- a b)) +vg_near))
(defun vg-area (from n)
	; (vg-area from n) -> double
	;how much of the pane the boxes of so many pieces cover, by what they are to what meets them
	(reduce! (lambda (sum (a b)) (+ sum (* (- (first b) (first a)) (- (second b) (second a))))) (list vg_boxes) +double_0 from (+ from n)))
(defun vg-all? (area)
	; (vg-all? area) -> :t | :nil
	(< (abs (- area +vg_area)) (const (* +vg_area (n2d 0.02)))))

;what it breaks into
(assert-eq "a pane, its shards, and four bits to each" (+ 1 +vg_shards (* 4 +vg_shards)) (length (second vg_kit)))
(bind '(& & & ((& & & & lohi boxes &ignore)) &ignore) (first vg_kit))
(defq vg_boxes (map (# (partition %0 3)) (partition (cat lohi (nums-convert boxes (doubles))) 6)))
(assert-true "the shards cover all of it and no two the same, and so do the bits" (and (vg-all? (vg-area 0 +vg_shards)) (vg-all? (vg-area +vg_shards (* 4 +vg_shards)))))
(assert-true "its edges are straight, and a corner in it is off where the cuts cross" (and (every (# (= (first (glass-corner vg_across vg_up 0 %0 +glass_out)) (first vg_across))) '(0 1 2 3))
	(nql (glass-corner vg_across vg_up 1 1 +glass_out) (list (second vg_across) (second vg_up)))))
(assert-true "a bit's corner on the side of a shard is between that side's ends" (progn
	(bind '((ax ay) (bx by) (cx cy)) (map (# (glass-spot vg_across vg_up 2 %0 +glass_out)) '(2 3 4)))
	(vg-near? (* (- bx ax) (- cy ay)) (* (- cx ax) (- by ay)))))

(defclass Vg-set (tumble) (Stander tumble)
	; (Vg-set tumble) -> set
	;two panes, one that faces z and one that faces x, over a floor at 100
	(defq d (. tumble :glaze vg_kit +vg_pane))
	(. this :pane_of d +vg_pane (sk-at 0 142 0) (quat-unity))
	(. this :pane_of d +vg_pane (sk-at 100 142 0) (quat-axis-angle (doubles +double_0 +double_1 +double_0) (/ +double_pi +double_2))))

(defq vg_tumble (sk-tumble vg_shapes 100) vg_set (Vg-set vg_tumble) vg_one (first (get :sets vg_set)) vg_two (second (get :sets vg_set))
	vg_up? (# (= (elem-get %0 +stood_at) +set_up)) vg_ball (lambda (from vel) (. vg_tumble :fire +vg_ball from vel)))
(def vg_set :down_for +double_4)
(sk-on vg_set vg_tumble 120)
(assert-list-eq "left alone they stay in the air they were put in, asleep" (list 0 (sk-at 0 142 0)) (list (length (. vg_tumble :pieces)) (elem-get (first (first vg_one)) +tumbled_at)))
(vg_ball (sk-at 0 150 28) (sk-at 0 0 -55))
(sk-on vg_set vg_tumble 60)
(assert-true "a ball too slow to break one is turned back by it" (and (vg_up? vg_one) (> (third (elem-get (last (get :things vg_tumble)) +tumbled_at)) +double_5)))
(vg_ball (sk-at 48 170 -92) (sk-at 0 0 400))
(vg_ball (sk-at 88 170 -92) (sk-at 0 0 400))
(sk-on vg_set vg_tumble 60)
(assert-true "a quick one that goes by the end of one, or along another, breaks neither" (and (vg_up? vg_one) (vg_up? vg_two)))
;the one that faces x, by its low end, so what is over that has nothing to hit it
(vg_ball (sk-at 148 112 0) (sk-at -450 0 0))
(assert-true "one at it breaks it before it is there, and goes on through" (progn
	(defq ball (last (get :things vg_tumble)))
	(sk-on vg_set vg_tumble 12)
	(and (not (vg_up? vg_two)) (vg_up? vg_one) (< (first (elem-get ball +tumbled_at)) (const (n2d 94))) (< (first (. vg_tumble :vel ball)) (const (n2d -200))))))
(assert-true "it is in shards then, all of that pane, that is turned as it was" (and (>= (length (. vg_tumble :pieces 1)) +vg_shards) (empty? (. vg_tumble :pieces 0))
	(every (# (< (abs (- (first (elem-get %0 +tumbled_at)) (const (n2d 100)))) (const (n2d 60)))) (. vg_tumble :pieces))))
(sk-on vg_set vg_tumble 180)
(assert-true "some break again as they land, and all lie flat by then, none under the floor" (and (> (length (. vg_tumble :pieces)) +vg_shards)
	(every (# (and (> (second (elem-get %0 +tumbled_at)) (const (n2d 98))) (> (abs (second (quat-vec3-rot (slice (elem-get %0 +tumbled_spin) +whirl_turn_first +whirl_size) (const (doubles +double_0 +double_0 +double_1))))) (const (n2d 0.7)))))
		(. vg_tumble :pieces))))
(sk-on vg_set vg_tumble 300)
(assert-list-eq "and a while after there is one pane there, and nothing over" (list :t 0 (sk-at 100 142 0))
	(list (vg_up? vg_two) (length (. vg_tumble :pieces)) (elem-get (first (first vg_two)) +tumbled_at)))
(assert-true "it breaks as it did" (progn (vg_ball (sk-at 148 150 0) (sk-at -450 0 0)) (sk-on vg_set vg_tumble 12) (not (vg_up? vg_two))))
