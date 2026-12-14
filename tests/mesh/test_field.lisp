(report-header "Mesh: the surface of a field written in the shader language")
;makes the native code of its kernels the first time a CPU meets them
;stands on the test field tests/mesh/test_field_ball.shader

(import "lib/mesh/field.inc")
(import "lib/mesh/rock.inc")
(import "lib/mesh/surface.inc")
(import "lib/crypto/sha256.inc")
(import "lib/consts/numbers.inc")

(defq +fd_r (n2d 0.7) +fd_near (n2d 0.003) fd_ball (field-load "tests/mesh/test_field_ball.shader")
	fd_none (floats +float_0 +float_0 +float_0 +float_0) fd_vals (list (list 'radius +fd_r)))
(defun fd-d (v) (nums-convert v (doubles)))

;a ball, the least shape: every corner on it, as near as a straight cut
;of an edge of a grid of 22 is, its normal the way out, the slope of the
;field there
(defq fd_c (field-corners fd_ball 22 fd_vals (list fd_none)) fd_n (/ (length fd_c) 7))
(assert-true "a ball of a field, whole triangles of corners of seven floats" (and (> fd_n 1000) (= (% fd_n 3) 0)))
(assert-true "every corner on the ball, its w 1"
	(not (some! (lambda ()
			(defq at (* (!) 7) p (fd-d (slice fd_c at (+ at 3))))
			(or (> (abs (- (sqrt (nums-dot p p)) +fd_r)) +fd_near) (/= (elem-get fd_c (+ at 3)) +float_1)))
		'() :nil 0 fd_n)))
(assert-true "its normal the way out, of length 1"
	(not (some! (lambda ()
			(defq at (* (!) 7) p (fd-d (slice fd_c at (+ at 3))) n (fd-d (slice fd_c (+ at 4) (+ at 7))))
			(or (< (/ (nums-dot p n) (sqrt (nums-dot p p))) (const (n2d 0.999)))
				(> (abs (- (nums-dot n n) +double_1)) +fd_near)))
		'() :nil 0 fd_n)))

;the same on the same machine: asked again, the same bytes, so what is
;made twice, by two tasks, is the one mesh
(assert-true "the same field again, the same bytes" (eql fd_c (field-corners fd_ball 22 fd_vals (list fd_none))))

;a place two grids share is the one sum in both: a grid of 8 from 0 and
;one from 5 on, a step of a quarter, are equal to the bit on the three
;planes they share
(defq fd_a (field-grid fd_ball 0 -3 -3 1 +double_1/4 8 fd_vals (list fd_none))
	fd_b (field-grid fd_ball 5 -3 -3 1 +double_1/4 8 fd_vals (list fd_none)))
(assert-true "two grids that share places have the same numbers at them"
	(not (some! (lambda ()
			(defq yz (* (!) 8))
			(some (# (nql (elem-get fd_a (+ yz 5 %0)) (elem-get fd_b (+ yz %0)))) '(0 1 2)))
		'() :nil 0 64)))
(assert-true "and they are of the field: a place inside the ball under 0, one outside over"
	(and (< (elem-get fd_a (+ 0 (* 8 3) (* 64 3))) +float_0) (> (elem-get fd_a (+ 7 (* 8 3) (* 64 3))) +float_0)))

;its buffers are read: a dent, a ball taken out of its side, takes the
;corners that were there
(defq fd_dent (floats (n2f +fd_r) +float_0 +float_0 (const (n2f 0.3)))
	fd_d (field-corners fd_ball 22 (list (list 'radius +fd_r) (list 'dented 1)) (list fd_dent)))
(assert-true "a dent in it: no corner where the ball's side was, and corners in the dent"
	(and (not (some! (lambda () (> (elem-get fd_d (* (!) 7)) (const (n2f 0.65)))) '() :nil 0 (/ (length fd_d) 7)))
		(some! (lambda () (defq at (* (!) 7) p (fd-d (slice fd_d at (+ at 3))))
			(< (sqrt (nums-dot p p)) (const (n2d 0.6)))) '() :nil 0 (/ (length fd_d) 7))))

;flat, each triangle's own normal at its three corners
(defq fd_f (field-corners fd_ball 12 fd_vals (list fd_none) :t))
(assert-true "flat: the three corners of a triangle have the one normal"
	(not (some! (lambda ()
			(defq at (* (!) 21))
			(nand (eql (slice fd_f (+ at 4) (+ at 7)) (slice fd_f (+ at 11) (+ at 14)))
				(eql (slice fd_f (+ at 4) (+ at 7)) (slice fd_f (+ at 18) (+ at 21)))))
		'() :nil 0 (/ (length fd_f) 21))))
(assert-eq "and as many corners as smooth" (length (field-corners fd_ball 12 fd_vals (list fd_none))) (length fd_f))

;a rock of lib/mesh/rock.inc, squashed, one cut and one bite: so many
;corners, and more of its field than it takes refused
(defq fd_picks (iso-picks 1000 26)
	fd_rock (rock-corners 22 (doubles +double_1 +double_2 +double_0) (list (const (n2d 0.9)) (const (n2d 0.6)) (const (n2d 0.8)))
		(list (push (iso-way (first fd_picks) (second fd_picks)) (const (n2d 0.4))))
		(list (push (iso-way (third fd_picks) (elem-get fd_picks 3) (const (n2d 0.85))) +double_1/5))))
(assert-eq "a rock, so many corners" 5148 (/ (length fd_rock) 7))
(assert-error "a rock of more cuts than its field takes"
	(rock-form (doubles +double_0 +double_0 +double_0) (list +double_1 +double_1 +double_1)
		(map (lambda (&ignore) (list +double_1 +double_0 +double_0 +double_1)) '(1 2 3 4 5 6 7 8 9)) '())
	{rock-form: more cuts, bites or chips than its field takes})
;the march is native, lib/mesh/lisp.vp: what it is given is checked
(defq fd_g (field-grid fd_ball -5 -5 -5 2 +double_1/4 6 fd_vals (list fd_none))
	fd_starts (apply (const nums) (map (const identity) +tri_start))
	fd_edges (apply (const nums) (map (const identity) +tri_edges))
	fd_sig {(field-march-cubes grid side bx by bz sk flat starts edges) wrong_types})
(assert-eq "a grid of 6 each way, marched: whole triangles" 0
	(% (length (field-march-cubes fd_g 6 +double_0 +double_0 +double_0 +double_1 :nil fd_starts fd_edges)) 21))
(assert-error "a grid that is not its side cubed"
	(field-march-cubes fd_g 5 +double_0 +double_0 +double_0 +double_1 :nil fd_starts fd_edges) fd_sig)
(assert-error "a side under 4, no cube to march"
	(field-march-cubes (floats +float_0 +float_0 +float_0 +float_0 +float_0 +float_0 +float_0 +float_0) 2
		+double_0 +double_0 +double_0 +double_1 :nil fd_starts fd_edges) fd_sig)
(assert-error "starts not a case each and one more"
	(field-march-cubes fd_g 6 +double_0 +double_0 +double_0 +double_1 :nil (slice fd_starts 0 256) fd_edges) fd_sig)
(assert-error "edges not as long as starts says"
	(field-march-cubes fd_g 6 +double_0 +double_0 +double_0 +double_1 :nil fd_starts (slice fd_edges 0 -4)) fd_sig)
(defq fd_bad (cat fd_edges))
(elem-set fd_bad 7 12)
(assert-error "an edge a cube has not"
	(field-march-cubes fd_g 6 +double_0 +double_0 +double_0 +double_1 :nil fd_starts fd_bad) fd_sig)
(undef (env) 'fd_g 'fd_starts 'fd_edges 'fd_sig 'fd_bad)
(undef (env) 'fd_ball 'fd_none 'fd_vals 'fd_c 'fd_n 'fd_a 'fd_b 'fd_dent 'fd_d 'fd_f 'fd_picks 'fd_rock)
