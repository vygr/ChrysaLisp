(report-header "Bake")

(import "lib/physics/bake.inc")
(import "lib/consts/numbers.inc")

(defq +tb_close (n2d 0.0001))

;a vec3, the corners and the middles of the faces of a box of half sizes,
;and points on a ball, each made of numbers given
(defun tb-at (x y z) (doubles (n2d x) (n2d y) (n2d z)))
(defun tb-box (hx hy hz)
	(map (lambda ((sx sy sz)) (doubles (* hx (n2d sx)) (* hy (n2d sy)) (* hz (n2d sz))))
		(list '(-1 -1 -1) '(1 -1 -1) '(-1 1 -1) '(1 1 -1) '(-1 -1 1) '(1 -1 1) '(-1 1 1) '(1 1 1)
			'(1 0 0) '(-1 0 0) '(0 1 0) '(0 -1 0) '(0 0 1) '(0 0 -1))))
(defun tb-ball (n)
	;points on a ball of radius 1, a spiral over it, Fibonacci's
	(defq out (list) gold (* +double_pi (- +double_3 (sqrt +double_5))))
	(times n
		(defq i (n2d (length out)) y (- +double_1 (* +double_2 (/ (+ i +double_1/2) (n2d n))))
			r (sqrt (- +double_1 (* y y))) a (* gold i))
		(push out (doubles (* r (cos a)) y (* r (sin a)))))
	out)
(defun tb-verts (points &optional at turn)
	;the points turned, then moved, as one doubles of vec3s
	(apply (const cat) (map (lambda (p)
			(if turn (setq p (quat-vec3-rot turn p)))
			(if at (nums-add p at) p)) points)))
(defun tb-inside? (verts baked)
	;is every vertex in the bound baked of them
	(bind '(mid turn bound) baked)
	(defq back (if turn (quat-conj turn)))
	(every (lambda (p)
			(defq d (nums-sub p mid))
			(if back (setq d (quat-vec3-rot back d)))
			(if (eql (first bound) :sphere)
				(<= (sqrt (nums-dot d d)) (+ (second bound) +tb_close))
				(every (lambda (v h) (<= (abs v) (+ h +tb_close))) d (rest bound))))
		(partition verts 3)))
(defun tb-volume (baked)
	(bind '(& & bound) baked)
	(if (eql (first bound) :sphere)
		(* +double_4 (/ +double_pi +double_3) (second bound) (second bound) (second bound))
		(* +double_8 (elem-get bound 1) (elem-get bound 2) (elem-get bound 3))))
(defun tb-near? (a b e) (< (abs (- a b)) e))

;a box laid out on the mesh's axes: a box there, not turned
(defq tb_verts (tb-verts (tb-box +double_3 +double_1 +double_1/2) (tb-at 1 2 3)) tb (bound-bake tb_verts))
(assert-eq "a box on its own axes, a box" :box (first (third tb)))
(assert-true "not turned" (not (second tb)))
(assert-true "its middle where it is" (< (reduce max (map (const abs) (nums-sub (first tb) (tb-at 1 2 3))) +double_0) +tb_close))
(assert-true "its half sizes" (every (lambda (v h) (tb-near? v h +tb_close)) (rest (third tb)) (list +double_3 +double_1 +double_1/2)))
(assert-true "every vertex in it" (tb-inside? tb_verts tb))

;the same box turned in the mesh: a box turned as it is, as small
(defq tb_turn (quat-mul (quat-axis-angle (tb-at 0 0 1) +double_1/2) (quat-axis-angle (tb-at 1 0 0) (const (n2d 0.35))))
	tb_verts (tb-verts (tb-box +double_3 +double_1 +double_1/2) (tb-at -4 0 2) tb_turn) tb (bound-bake tb_verts))
(assert-eq "a box turned in its mesh, a box" :box (first (third tb)))
(assert-true "turned" (second tb))
(assert-true "as small as it is" (tb-near? (tb-volume tb) (const (n2d 12)) (const (n2d 0.01))))
(assert-true "every vertex in it" (tb-inside? tb_verts tb))
(assert-true "smaller than the box on the mesh's axes"
	(< (tb-volume tb) (* +double_8 (apply (const *) (map (lambda (lo hi) (* (- hi lo) +double_1/2))
		(reduce (const nums-min) (partition tb_verts 3)) (reduce (const nums-max) (partition tb_verts 3)))))))

;a ball: a ball, as big as it is
(defq tb_verts (tb-verts (tb-ball 300) (tb-at 5 5 5)) tb (bound-bake tb_verts))
(assert-eq "points on a ball, a ball" :sphere (first (third tb)))
(assert-true "of its radius" (tb-near? (second (third tb)) +double_1 (const (n2d 0.02))))
(assert-true "every vertex in it" (tb-inside? tb_verts tb))

;a slab, flat and turned: a thin box, turned
(defq tb_verts (tb-verts (tb-box +double_2 +double_1/20 (const (n2d 1.5))) :nil (quat-axis-angle (tb-at 0 1 1) (const (n2d 0.7))))
	tb (bound-bake tb_verts))
(assert-eq "a turned slab, a box" :box (first (third tb)))
(assert-true "turned" (second tb))
(assert-true "as thin as it is" (tb-near? (tb-volume tb) (const (n2d 1.2)) (const (n2d 0.01))))
(assert-true "every vertex in it" (tb-inside? tb_verts tb))

;vertices of more numbers than three, as a mesh's of four: the same
(defq tb_four (apply (const cat) (map (# (cat %0 (doubles +double_1))) (partition tb_verts 3))))
(assert-true "of a stride, the same" (eql (str (bound-bake tb_four 4)) (str tb)))

;a thing's bound placed: moved and turned with it
(defq tb_baked (list (tb-at 1 0 0) :nil '(:box 1 1 1)) tb_q (quat-axis-angle (tb-at 0 0 1) (* +double_pi +double_1/2))
	tb_placed (bake-place tb_baked (tb-at 10 0 0) tb_q))
(assert-true "placed, its middle turned with the thing"
	(< (reduce max (map (const abs) (nums-sub (first tb_placed) (tb-at 10 1 0))) +double_0) +tb_close))
(assert-true "and its turn the thing's" (eql (second tb_placed) tb_q))
(assert-true "a turn of its own after the thing's"
	(eql (str (second (bake-place (list (tb-at 0 0 0) tb_q '(:box 1 1 1)) (tb-at 0 0 0) tb_q))) (str (quat-mul tb_q tb_q))))

;a mesh's vertices as a mesh holds them, singles: the same bound, doubles
(defq tb_singles (nums-convert tb_verts (floats)) tb (bound-bake tb_singles))
(assert-true "of singles, a bound of doubles" (doubles?? (first tb)))
(assert-true "the same fit as of the doubles of them" (eql (str (bound-bake (nums-convert tb_singles (doubles)))) (str tb)))

;a shape as bytes, sent with its mesh from the child that made both, and
;the shape again: a turned box, a ball, and how far the mesh reaches
(defq tb_shape (bound-bake tb_verts) tb_back (bake-of (bake-str tb_shape (const (n2d 2.5)))))
(assert-eq "a shape's bytes, so many" +bake_bytes (length (bake-str tb_shape)))
(assert-true "a turned box the same there and back" (eql (str (first tb_back)) (str tb_shape)))
(assert-true "and how far its mesh reaches" (= (second tb_back) (const (n2d 2.5))))
(defq tb_ball (list (tb-at 1 2 3) :nil (list :sphere +double_4)))
(assert-true "a ball the same, not turned" (eql (str (first (bake-of (bake-str tb_ball)))) (str tb_ball)))

;a mesh baked where it is made: as (bound-bake) has it, the mesh as it
;was; centred, the mesh about the middle of its bound, the shape's 0
(defq tb_mesh (nums-convert (tb-verts (tb-box +double_3 +double_1 +double_1/2) (tb-at 10 0 0)) (floats))
	tb_was (cat tb_mesh) tb_made (bake-of (bake-mesh tb_mesh 3)))
(assert-true "baked as the mesh is" (eql (str (first tb_made)) (str (bound-bake tb_mesh))))
(assert-true "the mesh as it was" (eql tb_mesh tb_was))
(assert-true "how far it reaches from its middle, a corner" (tb-near? (second tb_made) (sqrt (const (n2d 10.25))) +tb_close))
(defq tb_made (bake-of (bake-mesh tb_mesh 3 :t)))
(assert-true "centred, the shape's middle 0" (eql (str (first (first tb_made))) (str (tb-at 0 0 0))))
(assert-true "and the mesh about it" (tb-near? (first (first (bound-bake tb_mesh))) +double_0 +tb_close))
