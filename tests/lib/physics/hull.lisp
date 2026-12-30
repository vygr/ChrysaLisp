(report-header "Hulls, meshes as what may be met")

(import "lib/physics/hull.inc")
(import "lib/mesh/solid.inc")
(import "lib/mesh/member.inc")
(import "lib/math/matrix.inc")
(import "lib/math/random.inc")
(import "lib/consts/numbers.inc")

(defq +th_close (n2d 0.0001) +th_far (n2d 40) th_bare (lambda (&ignore) (doubles)))
(defun th-at (x y z) (doubles (n2d x) (n2d y) (n2d z)))
(defun th-near? (a b) (< (vec-dist a b) +th_close))

;a mesh of three solids: a drum along z, a box beside it, turned, and one
;standing in the drum's side
(defq th_s (solid-make))
(member-tube th_s (th-at 0 0 -10) (th-at 0 0 10) +double_4 16 (th-at 0 1 0) +double_0 th_bare)
(member-box th_s (th-at 8 0 0) (th-at 14 6 0) +double_2 +double_3 (th-at 0 0 1) +double_0 th_bare)
(member-box th_s (th-at 0 3 5) (th-at 0 9 5) +double_1 +double_1 (th-at 0 0 1) +double_0 th_bare)
(defq th_verts (solid-verts th_s) +th_stride 7 th_solids (mesh-solids th_verts +th_stride))
(assert-eq "a mesh's closed solids" 3 (length th_solids))
(assert-eq "every corner of it in one" (/ (length th_verts) +th_stride) (/ (reduce + (map (const length) th_solids)) 3))
(assert-eq "singles as doubles" 3 (length (mesh-solids (nums-convert th_verts (floats)) +th_stride)))
(assert-true "a solid of no hollow one piece" (every (# (= 1 (length (hull-pieces %0 +th_close)))) th_solids))

(defun th-first (v from way)
	; (th-first v from way) -> :nil | t
	;where a line first meets a mesh's triangles, every one of them asked
	(defq best :nil)
	(times (/ (length v) (* 3 +th_stride))
		(defq o (* (!) 3 +th_stride) a (slice v o (+ o 3)) e1 (nums-sub (slice v (+ o 7) (+ o 10)) a) e2 (nums-sub (slice v (+ o 14) (+ o 17)) a)
			h (vec-cross-3d way e2) det (nums-dot e1 h))
		(when (> (abs det) (const (/ +double_1 (n2d 1000000000))))
			(defq s (nums-sub from a) u (/ (nums-dot s h) det) q (vec-cross-3d s e1) w (/ (nums-dot way q) det) t (/ (nums-dot e2 q) det))
			(and (<= +double_0 u +double_1) (>= w +double_0) (<= (+ u w) +double_1) (<= +double_0 t +double_1) (or (not best) (< t best)) (setq best t))))
	best)

;lines from outside at random through it, each held to every triangle
(defq th_hull (Hull (mesh-solids th_verts +th_stride)) th_met 0 th_wrong 0)
(times 600
	(defq from (nums-scale (rnd-way) +th_far) way (nums-scale (nums-sub (nums-scale (rnd-way) (* (rnd-unit) (const (n2d 12)))) from) +double_2)
		t (th-first th_verts from way) g (. th_hull :meet from way))
	(if t (++ th_met))
	(unless (or (and t g (< (abs (- t g)) +th_close)) (nor t g)) (++ th_wrong)))
(assert-true "enough of the lines meet it" (< 200 th_met 600))
(assert-eq "each met where its first triangle is" 0 th_wrong)
(assert-eq "one that starts in it, at once" +double_0 (. th_hull :meet (th-at 0 0 0) (th-at 50 0 0)))
(assert-true "one that ends short of it, not" (not (. th_hull :meet (th-at 0 0 30) (th-at 0 0 -19))))
(assert-true "a thin thing is not stepped over"
	(let ((hull (Hull (mesh-solids (progn (defq s (solid-make)) (member-box s (th-at 0 0 0) (th-at 50 0 0) (const (n2d 50)) (const (n2d 0.01)) (th-at 0 0 1) +double_0 th_bare) (solid-verts s)) +th_stride))))
		(< (abs (- (. hull :meet (th-at 25 3 5000) (th-at 0 0 -10000)) +double_1/2)) +th_close)))

;one made of what was worked out of its solids is the same
(defq th_solids (mesh-solids th_verts +th_stride) th_baked (Hull :nil :nil (hull-bake th_solids)))
(assert-eq "of a bake, as big" (str (. th_hull :shape)) (str (. th_baked :shape)))
(assert-eq "of a bake, the same solids" (str (. th_hull :shapes)) (str (. th_baked :shapes)))
(setq th_wrong 0)
(times 100
	(defq from (nums-scale (rnd-way) +th_far) way (nums-scale from +double_-2))
	(unless (eql (. th_hull :meet from way) (. th_baked :meet from way)) (++ th_wrong)))
(assert-eq "of a bake, met at the same places" 0 th_wrong)

;how far in a place is, and the way out
(bind '(th_deep th_out) (. th_hull :near (th-at 0 0 12) +double_5))
(assert-true "off the drum's end, 2 away, 3 in 5" (and (< (abs (- th_deep +double_3)) +th_close) (th-near? th_out (th-at 0 0 1))))
(assert-true "nothing near, :nil" (not (. th_hull :near (th-at 0 0 40) +double_5)))
(assert-true "put out so far, in it no more"
	(every (lambda (&ignore)
			(defq p (nums-scale (rnd-way) (* (rnd-unit) +double_5)) n 8)
			(while (and (> n 0) (defq in (. th_hull :near p +double_1)))
				(setq n (dec n) p (nums-add p (nums-scale (second in) (+ (first in) +th_close)))))
			(> n 0))
		(str-alloc 40)))

;a solid with a hollow, a bent bar of two, cut till it has none: through
;the inside of its bend a line misses it
(defq th_bent (list) th_ring (map! (lambda ()
		(defq a (* (n2d (!)) (const (/ +double_pi (n2d 16)))))
		(map (lambda ((r z)) (doubles (* (cos a) (n2d r)) (* (sin a) (n2d r)) (n2d z))) '((20 -1) (22 -1) (22 1) (20 1)))) '() 0 17))
(defun th-quad (a b c d) (push th_bent a b c a c d))
(times 16
	(defq p (elem-get th_ring (!)) q (elem-get th_ring (inc (!))))
	(times 4 (defq j (% (inc (!)) 4)) (th-quad (elem-get p (!)) (elem-get p j) (elem-get q j) (elem-get q (!)))))
(apply th-quad (first th_ring))
(apply th-quad (last th_ring))
(defq th_bar (Hull (mesh-solids (apply cat th_bent) 3) +double_1/10))
(assert-true "a line past the inside of a bend" (not (. th_bar :meet (th-at 0 -5 0) (th-at 0 24 0))))
(assert-true "a line along where it is cut, square to it"
	(every (lambda (z) (. th_bar :meet (th-at 0 40 z) (th-at 0 -30 0))) '(0 0.5 -0.5)))
(assert-true "and on into it, near where it is" (< (const (n2d 0.655)) (. th_bar :meet (th-at 0 -5 0) (th-at 0 38 0)) (const (n2d 0.659))))

;a world of them, two of the one hull
(defq th_world (Hulls) th_turned (mat4x4-axes (th-at 0 0 1) (th-at 0 1 0) (th-at -1 0 0) (th-at 100 0 0))
	th_a (. th_world :put th_hull (mat4x4-axes (th-at 1 0 0) (th-at 0 1 0) (th-at 0 0 1) (th-at 0 0 0)))
	th_b (. th_world :put th_hull th_turned))
(bind '(th_t th_id) (. th_world :meet (th-at 0 0 50) (th-at 0 0 -100)))
(assert-true "the first where it is" (and (= th_id th_a) (< (abs (- th_t (const (n2d 0.4)))) +th_close)))
(bind '(th_t th_id) (. th_world :meet (th-at 150 0 0) (th-at -300 0 0)))
(assert-true "the nearer of the two, turned" (and (= th_id th_b) (< (abs (- (* th_t (const (n2d 300))) +th_far)) +th_close)))
(bind '(th_deep th_out th_id) (. th_world :near (th-at 88 0 0) +double_5))
(assert-true "the way out of it in the world" (and (= th_id th_b) (th-near? th_out (th-at -1 0 0)) (< (abs (- th_deep +double_3)) +th_close)))
(. th_world :place th_b (mat4x4-axes (th-at 1 0 0) (th-at 0 1 0) (th-at 0 0 1) (th-at 0 0 200)))
(assert-true "moved, met where it is" (= th_b (second (. th_world :meet (th-at 0 0 300) (th-at 0 0 -200)))))
(assert-true "and not where it was" (not (. th_world :meet (th-at 100 -50 0) (th-at 0 100 0))))
(. th_world :drop th_b)
(assert-true "let go of, met no more" (not (. th_world :near (th-at 0 0 211) +double_5)))
(assert-eq "nor by a line that leans every way" :nil (. th_world :meet (th-at 20 30 250) (th-at -40 -60 -100)))

;hulls in hulls: a yard of two of them side by side, that in a world,
;turned a quarter about z and moved, what is met there told by its path
(defq +th_50 (n2d 50) +th_100 (n2d 100) +th_1000 (n2d 1000)
	th_yard (Hulls) th_world (Hulls) th_model (lambda (x a) (mat4x4-axes (doubles (cos a) (sin a) +double_0) (doubles (neg (sin a)) (cos a) +double_0)
		(th-at 0 0 1) (doubles x +double_0 +double_0)))
	th_a (. th_yard :put th_hull (th_model +double_0 +double_0)) th_b (. th_yard :put th_hull (th_model +th_100 +double_0))
	th_in (. th_world :put th_yard (th_model +th_1000 +double_hpi)))
(assert-list-eq "what is in one in another is met there, by its path" (list th_in th_b) (rest (. th_world :meet (th-at 1000 100 50) (th-at 0 0 -100))))
(assert-list-eq "and near, by its path" (list th_in th_a) (slice (. th_world :near (th-at 1000 0 0) +double_1) 2 -1))
(assert-eq "nothing where it is not" :nil (. th_world :meet (th-at 1100 0 50) (th-at 0 0 -100)))
(assert-true "as deep as out of it" (th-near? (doubles (first (. th_world :near (th-at 1000 0 0) +double_1)) +double_0) (doubles (first (. th_hull :near (th-at 0 0 0) +double_1)) +double_0)))
(. th_world :place th_in (th_model (const (n2d 2000)) +double_0))
(assert-list-eq "moved, all in it goes" (list :nil th_in th_b) (list (. th_world :meet (th-at 1000 100 50) (th-at 0 0 -100)) (second (defq th_got (. th_world :meet (th-at 2100 0 50) (th-at 0 0 -100)))) (third th_got)))
(. th_yard :drop th_b)
(defq th_wide (. (. th_world :refit th_in) :shape))
(assert-true "one gone, bounded by what is left" (< (second (third th_wide)) (const (n2d 20))))
(assert-eq "and not met" :nil (. th_world :meet (th-at 2100 0 50) (th-at 0 0 -100)))
(assert-list-eq "nor by a line that leans, that meets what is left" (list th_in th_a) (rest (. th_world :meet (th-at 2003 5 50) (th-at -6 -10 -100))))
;round, turned on with no new bound, every way it may be turned in it
(defq th_ring (Hulls) th_c (. th_ring :put th_hull (th_model +th_100 +double_0)) th_turning (Hulls) th_r (. th_turning :put th_ring (th_model +double_0 +double_0) :round))
(assert-true "a round one is met however it is turned" (every (lambda (k)
		(defq a (/ (* (n2d k) +double_2pi) (const (n2d 16))))
		(. th_turning :place th_r (th_model +double_0 a))
		(. th_turning :meet (doubles (* +th_100 (cos a)) (* +th_100 (sin a)) +th_50) (th-at 0 0 -100)))
	(map! (const !) '() 0 16)))
;a thing of boxes alone is met as they are, by (hull-boxes), one of them
;turned an eighth about z: from outside, each side, past it and through a gap
(defq th_boxes (Hull :nil :nil (hull-boxes (list (list (th-at 0 0 0) (th-at 1 2 3)) (list (th-at 10 0 0) (th-at 2 2 2) (quat-axis-angle (th-at 0 0 1) (/ +double_hpi +double_2))))))
	th_drop (lambda (x) (if (defq t (. th_boxes :meet (th-at x 20 0) (th-at 0 -40 0))) (n2i (* t +th_1000)) -1)))
(assert-list-eq "boxes met where they are" '(450 -1 429 -1) (map th_drop '(0 5 10 14)))
(assert-list-eq "bounded by them all" '(-1 -2 -3) (progn (bind '(mid & (& hx hy hz)) (. th_boxes :shape)) (map (const n2i) (nums-sub mid (doubles hx (min hy +double_2) hz)))))
(assert-true "a long line meets what a short one does" (th-near? (nums-scale (th-at 1 0 0) (* +th_1000 (. th_boxes :meet (th-at 0 500 0) (th-at 0 -1000 0)))) (th-at 498 0 0)))
