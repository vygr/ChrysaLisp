(report-header "Mesh: the surface of a field written in the shader language")
;makes the native code of its kernels the first time a CPU meets them
;stands on the test field tests/mesh/test_field_ball.shader

(import "lib/mesh/field.inc")
(import "lib/mesh/rock.inc")
(import "lib/mesh/surface.inc")
(import "lib/crypto/sha256.inc")
(import "lib/consts/numbers.inc")

(defq +fd_r (n2d 0.7) +fd_near (n2d 0.003) +fd_six_tenths (n2d 0.6) fd_ball (field-load "tests/mesh/test_field_ball.shader")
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
			(< (sqrt (nums-dot p p)) +fd_six_tenths)) '() :nil 0 (/ (length fd_d) 7))))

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
	fd_rock (rock-corners 22 (doubles +double_1 +double_2 +double_0) (list (const (n2d 0.9)) +fd_six_tenths (const (n2d 0.8)))
		(list (push (iso-way (first fd_picks) (second fd_picks)) (const (n2d 0.4))))
		(list (push (iso-way (third fd_picks) (elem-get fd_picks 3) (const (n2d 0.85))) +double_1/5))))
(assert-eq "a rock, so many corners" 5148 (/ (length fd_rock) 7))

;the islands of a mesh, (mesh-islands): a ball and a smaller one inside
;it share no corner, two islands, each as it was; a mesh of the one island
;given back as it is. The biggest kept, (mesh-mainland), whichever comes
;first
(defq fd_small (field-corners fd_ball 22 (list (list 'radius (const (n2d 0.3)))) (list fd_none))
	fd_isles (mesh-islands (cat fd_c fd_small)))
(assert-true "two islands, each as it was"
	(and (= (length fd_isles) 2) (eql (first fd_isles) fd_c) (eql (second fd_isles) fd_small)))
(assert-true "the one island, as it is" (and (= (length (mesh-islands fd_c)) 1) (eql (first (mesh-islands fd_c)) fd_c)))
(assert-true "the biggest kept" (eql (mesh-mainland (cat fd_small fd_c)) fd_c))
(assert-true "the one island, the biggest" (eql (mesh-mainland fd_c) fd_c))

(defun fd-specks? (raw)
	;the one island more than a speck, of no more than two cubes of the
	;grid
	(= (length (filter (lambda (isle) (> (length isle) (* 16 21))) (mesh-islands raw))) 1))

;the rock's field is the one piece of any numbers, how far it goes along
;each way out from its middle: rocks of four cuts, two bites at its face
;and six chips, made by the field alone, (field-corners), are the one
;island but specks of the grid, never a lump
(defun fd-rock-raw (seed)
	(defq picks (iso-picks seed 64)
		cuts (map (lambda (at) (push (iso-way (elem-get picks at) (elem-get picks (inc at))) (const (n2d 0.45)))) '(0 2 4 6))
		bites (map (lambda (at) (push (iso-way (elem-get picks at) (elem-get picks (inc at)) (const (n2d 0.85))) +double_1/4))
			'(8 10))
		chips (map! (lambda ()
				(defq at (+ 12 (* (!) 4)) way (apply (const doubles) (iso-way (elem-get picks at) (elem-get picks (inc at))))
					face (nums-add way (apply (const doubles) (iso-way (elem-get picks (+ at 2)) (elem-get picks (+ at 3)) +fd_six_tenths)))
					face (nums-scale face (recip (sqrt (nums-dot face face)))) on (nums-scale way (const (n2d 0.62))))
				(bind '(cx cy cz) on)
				(bind '(nx ny nz) face)
				(list cx cy cz (const (n2d 0.15)) nx ny nz (- (nums-dot face on) (const (n2d 0.06)))))
			'() 0 6))
	(bind '(vals bufs) (rock-form (doubles (n2d seed) +double_0 +double_0) (list +double_1 (const (n2d 0.7)) (const (n2d 0.9)))
		cuts bites :nil chips))
	(field-corners (field-load "lib/mesh/rock.shader") 32 vals bufs))
(assert-true "rocks of any numbers, the one island but specks"
	(every (lambda (seed) (fd-specks? (fd-rock-raw seed))) '(1 2 3 4 5 6)))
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
(undef (env) 'fd_ball 'fd_none 'fd_vals 'fd_c 'fd_n 'fd_a 'fd_b 'fd_dent 'fd_d 'fd_f 'fd_picks 'fd_rock 'fd_small 'fd_isles 'fd-specks? 'fd-rock-raw)
