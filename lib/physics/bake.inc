;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the bake: the bound of a mesh, made the once, so an app need not say
; what shape its things are. Of three fits the least in volume:
;
;	a box square to the mesh's own axes, as a modelling tool most often
;	lays a thing out;
;	a box square to the axes its vertices spread along most, of their
;	moments, for one that is not laid out so;
;	a ball, the less of two, round the middle of its box out to its
;	furthest vertex, and Ritter's.
;
;	(bound-bake verts [stride]) -> (centre turn bound)
;
; in the mesh's own space: where the bound's middle is, its turn there, a
; quaternion, :nil if square to the mesh, and the bound, (:sphere r) or
; (:box hx hy hz), as Collide takes it. The bound stays till the mesh
; changes shape: a turn of the thing turns its bound, the box square to
; the world of it Collide's (collide-extent). (bake-place) is where the
; body of a thing is and its turn, the thing's place and turn given.
;
; A mesh is baked where it is made, a child of a farm, not in the app's
; task: (bake-mesh verts stride [centred]) is the shape as bytes, to send
; before the mesh's own, and (bake-of data) the shape again, as the reply
; comes in, to add the thing to the world with.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/quaternion.inc")

;module
(env-push)

;the least share of the most of a box's half sizes it may have, so a flat
;mesh is a thin box, not one of nothing; how much less the box of the
;spread must be than the mesh's own to be taken, as that is the plainer;
;how small a moment is as none; and how many times round the turns of
;the spread's axes are made
(defq +bake_thin (n2d 0.001) +bake_spread_win (n2d 0.97)
	+bake_tiny (/ +double_1 (n2d 1000000000000)) +bake_sweeps 16
	+bake_ball (* (n2d 4) (/ +double_pi (n2d 3))))

(defun bake-points (verts stride)
	; (bake-points verts stride) -> (vec3 ...)
	(map (# (slice %0 0 3)) (partition verts stride)))

(defun bake-mul (a b)
	; (bake-mul a b) -> mat3
	;two 3x3 matrices, rows first, multiplied
	(map (lambda (rc)
			(defq r (* (/ rc 3) 3) c (% rc 3))
			(+ (* (elem-get a r) (elem-get b c)) (* (elem-get a (inc r)) (elem-get b (+ c 3)))
				(* (elem-get a (+ r 2)) (elem-get b (+ c 6)))))
		'(0 1 2 3 4 5 6 7 8)))

(defun bake-across (a)
	; (bake-across a) -> mat3
	(map (# (elem-get a (+ (* (% %0 3) 3) (/ %0 3)))) '(0 1 2 3 4 5 6 7 8)))

(defun bake-one ()
	; (bake-one) -> mat3
	(map (# (if (= (% %0 4) 0) +double_1 +double_0)) '(0 1 2 3 4 5 6 7 8)))

(defun bake-axes (m)
	; (bake-axes m) -> (x y z)
	;the axes a symmetric 3x3 matrix holds, its eigenvectors, by Jacobi's
	;turns: each turn takes a part off the diagonal to nothing, and the
	;turns made one are the axes, its columns; z made x across y so the
	;three turn as the world's do
	(defq v (bake-one))
	(times +bake_sweeps
		(each (lambda ((p q))
				(defq apq (elem-get m (+ (* p 3) q)))
				(when (> (abs apq) +bake_tiny)
					(defq theta (/ (- (elem-get m (* q 4)) (elem-get m (* p 4))) (* +double_2 apq))
						tn (/ (if (< theta +double_0) +double_-1 +double_1)
							(+ (abs theta) (sqrt (+ (* theta theta) +double_1))))
						c (recip (sqrt (+ (* tn tn) +double_1))) s (* tn c) j (bake-one))
					(elem-set j (* p 4) c)
					(elem-set j (* q 4) c)
					(elem-set j (+ (* p 3) q) s)
					(elem-set j (+ (* q 3) p) (neg s))
					(setq m (bake-mul (bake-across j) (bake-mul m j)) v (bake-mul v j))))
			'((0 1) (0 2) (1 2))))
	(defq x (doubles (first v) (elem-get v 3) (elem-get v 6))
		y (doubles (second v) (elem-get v 4) (elem-get v 7)))
	(list x y (vec-cross-3d x y)))

(defun bake-box (points axes)
	; (bake-box points axes) -> (centre half volume)
	;the box square to three axes the points are in: its middle, its half
	;sizes, none less than +bake_thin of the most, and its volume
	(bind '(x y z) axes)
	(defq lo (doubles +double_0 +double_0 +double_0) hi (cat lo) first_point :t)
	(each (lambda (p)
			(defq at (doubles (nums-dot p x) (nums-dot p y) (nums-dot p z)))
			(cond
				(first_point (setq lo (cat at) hi (cat at) first_point :nil))
				(:t (nums-min lo at lo) (nums-max hi at hi))))
		points)
	(defq mid (nums-scale (nums-add lo hi) +double_1/2) half (nums-scale (nums-sub hi lo) +double_1/2)
		least (* (reduce max half +double_0) +bake_thin)
		half (map (# (max %0 least)) half)
		centre (nums-add (nums-add (nums-scale x (first mid)) (nums-scale y (second mid)))
			(nums-scale z (third mid))))
	(list centre half (* +double_8 (first half) (second half) (third half))))

(defun bake-ball (points verts stride)
	; (bake-ball points verts stride) -> (centre radius volume)
	;the less of two balls the points are in: round the middle of their
	;box out to the furthest, (vec-bounds-ball), and Ritter's,
	;(vec-bounds-sphere)
	(bind '(mid far) (vec-bounds-ball points))
	(bind '(ritter_mid ritter_r) (vec-bounds-sphere verts stride))
	(if (< ritter_r far) (setq mid (apply (const doubles) ritter_mid) far ritter_r))
	(list mid far (* +bake_ball far far far)))

(defun bound-bake (verts &optional stride)
	; (bound-bake verts [stride]) -> (centre turn bound)
	;the least of the three fits, in the mesh's own space, stride how many
	;numbers a vertex is, its x y z first, 3 if not said. The vertices
	;singles, as a mesh holds them, or doubles; the bound doubles, as the
	;world is
	;the other tasks of the node given a turn between each of its parts,
	;(task-slice): a stone's mesh is 60,000 points, and a farm's child
	;baking one may be on a desktop's node
	(setd stride 3)
	(if (floats?? verts) (setq verts (nums-convert verts (doubles))))
	(defq points (bake-points verts stride) n (n2d (length points)))
	(task-slice)
	(defq own (bake-box points (list (doubles +double_1 +double_0 +double_0)
			(doubles +double_0 +double_1 +double_0) (doubles +double_0 +double_0 +double_1))))
	(task-slice)
	(defq mean (nums-scale (reduce (const nums-add) points) (recip n))
		cov (map (const n2d) '(0 0 0 0 0 0 0 0 0)))
	;the moments of the spread round its mean
	(each (lambda (p)
			(defq d (nums-sub p mean))
			(each (lambda (rc) (elem-set cov rc (+ (elem-get cov rc)
					(* (elem-get d (/ rc 3)) (elem-get d (% rc 3))))))
				'(0 1 2 3 4 5 6 7 8)))
		points)
	(task-slice)
	(defq axes (bake-axes cov) spread (bake-box points axes))
	(task-slice)
	(defq ball (bake-ball points verts stride) box own turn :nil)
	(when (< (third spread) (* (third own) +bake_spread_win))
		(setq box spread turn (apply (const quat-axes-turn) axes)))
	(bind '(box_mid half box_volume) box)
	(bind '(ball_mid radius ball_volume) ball)
	(if (< ball_volume box_volume)
		(list ball_mid :nil (list :sphere radius))
		(list box_mid turn (cat '(:box) half))))

(defun bake-place (baked at turn)
	; (bake-place baked at turn) -> (centre turn)
	;where a thing's bound is in the world, and its turn, the thing at at,
	;turned by turn, :nil if not
	(bind '(mid fit &ignore) baked)
	(list (nums-add at (if turn (quat-vec3-rot turn mid) mid))
		(cond ((not fit) turn) ((not turn) fit) ((quat-mul turn fit)))))

;a shape as bytes: its middle, is it turned and its turn, is it a box and
;its sizes, and how far the mesh reaches from the middle, 13 doubles
(defq +bake_bytes (* 13 +long_size))

(defun bake-str (shape &optional reach)
	; (bake-str shape [reach]) -> str
	;a shape, (bound-bake), as bytes to send, and how far its mesh reaches
	;from its middle, 0 if not said, (bake-of)
	(bind '(mid turn bound) shape)
	(defq v (cat mid
		(if turn (cat (const (doubles +double_1)) turn)
			(const (doubles +double_0 +double_1 +double_0 +double_0 +double_0)))
		(if (eql (first bound) :sphere) (doubles +double_0 (second bound) +double_0 +double_0)
			(doubles +double_1 (second bound) (third bound) (elem-get bound 3)))
		(doubles (ifn reach +double_0))))
	(obj-set (str-alloc +bake_bytes) +str_data +bake_bytes v))

(defun bake-of (data)
	; (bake-of data) -> (shape reach)
	;the shape of the bytes of (bake-str), and how far its mesh reaches
	(defq v (push (doubles) data))
	(list (list (slice v 0 3) (if (/= (elem-get v 3) +double_0) (slice v 4 8))
			(if (= (elem-get v 8) +double_0) (list :sphere (elem-get v 9))
				(list :box (elem-get v 9) (elem-get v 10) (elem-get v 11))))
		(elem-get v 12)))

(defun bake-mesh (verts stride &optional centred shape)
	; (bake-mesh verts stride [centred shape]) -> str
	;a mesh's shape baked where the mesh is made, its bytes, (bake-str),
	;to send with the mesh: verts a floats, stride the numbers of a vertex,
	;its x y z first, and how far the mesh reaches from the middle of its
	;bound. centred, the mesh is moved, in place, so the middle of its
	;bound is its own, a thing of it then tumbling about its middle, the
	;shape's middle 0. shape, what (bound-bake) gave of these vertices
	;already, not baked again
	(bind '(mid turn bound) (setd shape (bound-bake verts stride)))
	(task-slice)
	(bind '(mx my mz) mid)
	(defq d (nums-convert verts (doubles)) far +double_0)
	(each! (lambda ()
			(defq i (* (!) stride) x (- (elem-get d i) mx) y (- (elem-get d (inc i)) my) z (- (elem-get d (+ i 2)) mz))
			(setq far (max far (+ (* x x) (* y y) (* z z))))
			(when centred
				(elem-set verts i (n2f x))
				(elem-set verts (inc i) (n2f y))
				(elem-set verts (+ i 2) (n2f z))))
		'() 0 (/ (length verts) stride))
	(bake-str (if centred (list (doubles +double_0 +double_0 +double_0) turn bound) shape) (sqrt far)))

;module
(export-symbols '(bound-bake bake-place bake-str bake-of bake-mesh +bake_bytes))
(env-pop)
