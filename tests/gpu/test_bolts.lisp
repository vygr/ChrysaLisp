(report-header "GPU: bolts and missiles of any sides, spun either way, and their light")

(import "lib/gpu/bolts.inc")
(import "lib/gpu/lights.inc")

(defq +tb_little (n2d 0.0001) tb_0 (doubles +double_0 +double_0 +double_0) tb_way (vec-norm (doubles +double_1 +double_2 +double_-3)))

(defun tb-tris (verts)
	;each triangle's three corners and the normal it gives
	(map (lambda (tri) (list (slice tri 0 3) (slice tri 7 10) (slice tri 14 17) (slice tri 4 7)))
		(partition (nums-convert verts (doubles)) 21)))

(defun tb-wrong (tris)
	;how many are wound clockwise, or have a normal not out of the solid
	(length (filter (lambda ((a b c n))
			(defq mid (nums-add a (nums-add b c)))
			(elem-set mid 2 (+ (third mid) (const (n2d 1.5))))
			(or (<= (nums-dot (vec-cross-3d (nums-sub b a) (nums-sub c a)) n) +double_0) (< (nums-dot n mid) +double_0)))
		tris)))

(defun tb-near? (a b)
	(< (vec-dist a b) +tb_little))

(assert-eq "a bolt is a box" 12 (length (tb-tris (bolt-verts))))
(assert-eq "a bolt of three sides" 8 (length (tb-tris (bolt-verts 3))))
(assert-eq "a bolt of six sides" 20 (length (tb-tris (bolt-verts 6))))
(assert-eq "a missile has six sides" 36 (length (tb-tris (missile-verts))))
(assert-eq "a missile of four sides" 24 (length (tb-tris (missile-verts 4))))
(each (lambda (verts) (assert-eq "every face wound and out" 0 (tb-wrong (tb-tris verts))))
	(list (bolt-verts) (bolt-verts 3) (bolt-verts 6) (missile-verts) (missile-verts 3) (missile-verts 8)))

(defun tb-axes (angle)
	;a bolt's axes, the columns of its matrix, 2 wide and 4 long so its
	;side is 1
	(defq m (second (first (second (bolt-draw 1 :nil tb_0 (doubles +double_3 +double_1 +double_2) tb_way +double_2 +double_4
			tb_way +bolt_files angle)))))
	(map (lambda (i) (doubles (elem-get m i) (elem-get m (+ i 4)) (elem-get m (+ i 8)))) '(0 1 2 3)))

(each (lambda (angle)
		(bind '(x y z at) (tb-axes angle))
		(assert-true "along its way, as long as asked" (tb-near? z (nums-scale tb_way +double_4)))
		(assert-true "its head where it is" (tb-near? at (doubles +double_3 +double_1 +double_2)))
		(assert-true "right handed, so not inside out" (tb-near? (vec-cross-3d x y) tb_way)))
	(list :nil +double_0 +double_1 +double_-1))

;spun by a little either way, its side goes toward its up or from it, up
;a quarter turn clockwise of it seen from behind
(bind '(side up &ignore) (tb-axes +double_0))
(assert-true "clockwise for more than 0" (> (nums-dot (first (tb-axes +double_1/10)) up) +double_0))
(assert-true "the other way for less" (< (nums-dot (first (tb-axes (neg +double_1/10))) up) +double_0))

(defun tb-tip (&optional tip)
	(second (third (third (bolt-draw 1 :nil tb_0 tb_way tb_way +double_1 +double_1 tb_way +bolt_files +double_0 tip)))))

(assert-true "hot at its head" (= (tb-tip) +double_1))
(assert-true "a missile at its tail" (= (tb-tip +double_-1) +double_-1))

;the lights, the nearest, none as many as short
(defq tb_lights (map (lambda (d) (light-of tb_0 (doubles (n2d d) +double_0 +double_0) +double_2 tb_way)) '(9 2 7 1 5))
	tb_vals (lights-vals (cat (lights-near tb_lights 4) (lights-near (list) 4))))
(assert-eq "the inputs of eight lights" 17 (length tb_vals))
(assert-list-eq "the nearest four, the nearest first" '(1 2 5 7) (map! (# (n2i (first (second %0)))) (list tb_vals) 0 4))
(assert-true "none has no brightness" (some! (# (= (elem-get (second %0) 3) +double_0)) (list tb_vals) :t 4 8))
(assert-true "lit if any is" (= (second (last tb_vals)) +double_1))
(assert-true "and not if none is" (= (second (last (lights-vals (lights-near (list) 8)))) +double_0))
