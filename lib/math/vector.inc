;;;;;;;;;;;;;
; vector math
;;;;;;;;;;;;;

(enums +vec2 0
	(enum x y))

(enums +vec3 0
	(enum x y z))

(enums +vec4 0
	(enum x y z w))

(defmacro Vec2-q (x y)
	`(fixeds ,x ,y))

(defmacro Vec3-q (x y z)
	`(fixeds ,x ,y ,z))

(defmacro Vec4-q (x y z w)
	`(fixeds ,x ,y ,z ,w))

(defmacro Vec3-d (x y z)
	`(doubles ,x ,y ,z))

(defmacro Vec4-d (x y z w)
	`(doubles ,x ,y ,z ,w))

;useful vector constants
(defq +nums_zero2 (nums 0 0)
	+nums_zero3 (nums 0 0 0)
	+fixeds_zero2 (fixeds 0.0 0.0)
	+fixeds_zero3 (fixeds 0.0 0.0 0.0)
	+fixeds_zero4 (fixeds 0.0 0.0 0.0 0.0)
	+doubles_zero3 (doubles (n2d 0) (n2d 0) (n2d 0))
	+doubles_zero4 (doubles (n2d 0) (n2d 0) (n2d 0) (n2d 0))
	+doubles_one3 (doubles (n2d 1) (n2d 1) (n2d 1))
	+doubles_one4 (doubles (n2d 1) (n2d 1) (n2d 1) (n2d 1))
	+floats_zero3 (floats (n2f 0) (n2f 0) (n2f 0))
	+nums_tmp3 (cat +nums_zero3) +nums_tmp2 (cat +nums_zero2)
	+fixeds_tmp3 (cat +fixeds_zero3) +fixeds_tmp4 (cat +fixeds_zero4)
	+doubles_tmp3 (cat +doubles_zero3) +doubles_tmp4 (cat +doubles_zero4))

;the double and float constants, +double_1 and the like
(import "././consts/numbers.inc")

(defun doubles-of (vals)
	; (doubles-of (num ...)) -> doubles
	;numbers as they are written, of any kind, as a doubles
	(apply (const doubles) (map (const n2d) vals)))

(defun vec3-of (x y z)
	; (vec3-of x y z) -> doubles
	;a place or a way of numbers as they are written, of any kind
	(doubles (n2d x) (n2d y) (n2d z)))

;macro to define macros that take optional output vector
(defmacro vec-macro (op &rest v)
	`(defmacro ,(sym (cat "vec" (slice op (find "-" op) -1))) (~v &optional _)
		(if _ `(,,(sym op) ~(list ~v) ,_) `(,,(sym op) ~(list ~v)))))

(vec-macro "nums-add" v0 v1)
(vec-macro "nums-sub" v0 v1)
(vec-macro "nums-min" v0 v1)
(vec-macro "nums-max" v0 v1)
(vec-macro "nums-mul" v0 v1)
(vec-macro "nums-div" v0 v1)
(vec-macro "nums-mod" v0 v1)
(vec-macro "nums-abs" v)
(vec-macro "nums-scale" v scale)
(vec-macro "fixeds-frac" v)
(vec-macro "fixeds-floor" v)
(vec-macro "fixeds-ceil" v)
(vec-macro "doubles-quant" v tol)
;these don't take an optional output but...
(vec-macro "nums-dot" v0 v1)
(vec-macro "nums-sum" v)

(undef (env) 'def-nums-consts 'vec-macro)

(defmacro vec-clamp (p1 p2 p3 &optional _)
	(if _
		`(nums-min (nums-max ,p1 ,p2 ,_) ,p3 ,_)
		`(nums-min (nums-max ,p1 ,p2) ,p3)))

(defun vec-once (p)
	; (vec-once p) -> (name first)
	;an argument a macro uses more than once, worked out the once: a name
	;is used as it is, anything else is bound to a new name where it is
	;first used, first, and read by that name after
	(if (sym? p) (list p p) (list (defq v (gensym)) (list 'defq v p))))

(defmacro vec-reflect (p n &optional _)
	;twice the dot, added to itself, of the class of the vectors
	(defq d (gensym))
	(bind '((p p1) (n n1)) (list (vec-once p) (vec-once n)))
	(if _
		`(progn (defq ,d (vec-dot ,p1 ,n1)) (vec-sub ,p (vec-scale ,n (+ ,d ,d) ,_) ,_))
		`(progn (defq ,d (vec-dot ,p1 ,n1)) (vec-sub ,p (vec-scale ,n (+ ,d ,d))))))

(defmacro vec-length-squared (p)
	(bind '(p p1) (vec-once p))
	`(vec-dot ,p1 ,p))

(defun vec-length (p)
	(sqrt (vec-dot p p)))

(defmacro vec-norm (p &optional _)
	(bind '(p p1) (vec-once p))
	(if _
		`(vec-scale ,p1 (recip (sqrt (vec-dot ,p ,p))) ,_)
		`(vec-scale ,p1 (recip (sqrt (vec-dot ,p ,p))))))

(defun vec-lerp (p1 p2 t &optional out)
	; (vec-lerp p1 p2 t [out]) -> vec
	;the place t of the way from p1 to p2, p1 + (p2 - p1) t
	(if out (nums-add-scaled p1 (nums-sub p2 p1) t out) (nums-add-scaled p1 (nums-sub p2 p1) t)))

(defun vec-unit (p none)
	; (vec-unit p none) -> vec
	;p made of length 1, or a copy of none where p has no length
	(if (> (defq d (vec-dot p p)) (- d d)) (vec-scale p (recip (sqrt d))) (cat none)))

(defun vec-sdist (p1 p2)
	(vec-dot (defq p1 (vec-sub p2 p1)) p1))

(defun vec-dist (p1 p2)
	(sqrt (vec-dot (defq p1 (vec-sub p2 p1)) p1)))

(defun vec-dist-to-line (p p1 p2)
	(defq lv (vec-sub p2 p1) c1 (vec-dot (vec-sub p p1) lv))
	(if (<= c1 0)
		(vec-dist p p1)
		(if (<= (defq c2 (vec-dot lv lv)) c1)
			(vec-dist p p2)
			(vec-dist p (vec-add p1 (vec-scale lv (/ c1 c2) lv) lv)))))

(defun vec-nearest-on-line (p p1 p2)
	; (vec-nearest-on-line p p1 p2) -> doubles
	;what of a line from p1 to p2 is nearest a place, p1 if it has no length
	(defq lv (nums-sub p2 p1) long (nums-dot lv lv))
	(if (> long +double_0)
		(nums-add p1 (nums-scale lv (max +double_0 (min +double_1 (/ (nums-dot (nums-sub p p1) lv) long)))))
		(cat p1)))

(ffi "lib/math/vec_box" vec-dist-to-box)
; (vec-dist-to-box p lo hi) -> length
;how far a place is from a box, 0 in it: a ball meets the box if it is less
;than the ball's radius. In VP, lib/math/lisp.vp

(defun vec-sdist-to-line (p p1 p2)
	(defq lv (vec-sub p2 p1) c1 (vec-dot (vec-sub p p1) lv))
	(if (<= c1 0)
		(vec-sdist p p1)
		(if (<= (defq c2 (vec-dot lv lv)) c1)
			(vec-sdist p p2)
			(vec-sdist p (vec-add p1 (vec-scale lv (/ c1 c2) lv) lv)))))

(defun vec-manhattan-distance (p1 p2)
	(nums-sum (nums-abs (nums-sub p1 p2))))

(defun vec-chebyshev-distance (p1 p2)
	(reduce max (nums-abs (nums-sub p1 p2))))

;specific vector stuff

(defun vec-perp-2d ((x y))
	(list y (neg x)))

(defun vec-det ((x1 y1) (x2 y2))
	(- (* x1 y2) (* y1 x2)))

(ffi "lib/math/vec_moments" vec-moments)
; (vec-moments points stride out) -> out
;of points a stride apart in a doubles, their x y z the first three of
;each: the mean of their places and the moments of their spread round it,
;the 3x3 rows first, to out, a doubles of 12, the mean and then the nine.
;The axes they spread along most are those of the nine, lib/physics/
;bake.inc. In VP, lib/math/lisp.vp

(ffi "lib/math/vec_extents" vec-extents)
; (vec-extents points stride axes out) -> out
;the least and the most of points a stride apart in a doubles along three
;axes, axes a doubles of the three, x y z each: the dot of each point with
;each axis, to out, a doubles of 6, the three least and the three most.
;In VP, lib/math/lisp.vp

(ffi "lib/math/vec_far" vec-far)
; (vec-far points stride at) -> double
;the square of the distance of the furthest of points a stride apart in a
;doubles from at, a doubles of x y z, 0 for none further. In VP

(ffi "lib/math/vec_ritter" vec-ritter)
; (vec-ritter points stride out) -> out
;Ritter's ball points a stride apart in a doubles are in, its middle and
;radius to out, a doubles of 4, (vec-bounds-sphere). In VP

(ffi "lib/math/nums_gather" nums-gather)
; (nums-gather src at) -> nums
;the numbers of a nums that are at each of some places in it, a nums too,
;as many as there are places: a table looked up many times at once. In VP

(ffi "lib/math/nums_keep" nums-keep)
; (nums-keep src mask) -> nums
;those of a nums, in order, whose own of the mask, as long, is not 0. In VP

(ffi "class/nums/lisp_cross" nums-cross)
; (nums-cross nums nums [nums]) -> nums
;the cross product of each vec3 of the first with that of the second, a
;run of whole vec3s, as many of each, of any kind of number vector, both
;of the one kind; the out, if given, as long, and may be either

(defmacro vec-cross-3d (p1 p2 &optional _)
	; (vec-cross-3d p1 p2 [out]) -> vec3
	;p1 cross p2, a vector of their class
	(if _ `(nums-cross ,p1 ,p2 ,_) `(nums-cross ,p1 ,p2)))

(defun vec-face-normal (p0 p1 p2 none)
	; (vec-face-normal p0 p1 p2 none) -> vec3
	;the normal of a triangle, the way it faces when its corners go round
	;counter clockwise, none if it has no area and faces no way. Of the
	;class of none, its corners of that class too, doubles or floats
	(defq n (vec-cross-3d (vec-sub p1 p0) (vec-sub p2 p0)) d (vec-dot n n))
	(if (> d (- d d)) (vec-scale n (recip (sqrt d))) none))

(defun vec-intersect-2d (l1_p1 av l2_p1 bv)
	(defq axb (vec-det av bv)
		da (vec-det (vec-add l1_p1 av) l1_p1)
		db (vec-det (vec-add l2_p1 bv) l2_p1))
	(if (/= axb 0)
		(list
			(/ (vec-det
					(list da (first av))
					(list db (first bv))) axb)
			(/ (vec-det
					(list da (second av))
					(list db (second bv))) axb))))

(defun vec-intersect-lines-2d (l1_p1 l1_p2 l2_p1 l2_p2)
	(defq av (vec-sub l1_p2 l1_p1)
		bv (vec-sub l2_p2 l2_p1)
		axb (vec-det av bv)
		da (vec-det l1_p2 l1_p1)
		db (vec-det l2_p2 l2_p1))
	(if (/= axb 0)
		(list
			(/ (vec-det
					(list da (first av))
					(list db (first bv))) axb)
			(/ (vec-det
					(list da (second av))
					(list db (second bv))) axb))))

(defun vec-collide-lines-2d (l1_p1 l1_p2 l2_p1 l2_p2)
	(defq av (vec-sub l1_p2 l1_p1)
		bv (vec-sub l2_p2 l2_p1)
		cv (vec-sub l2_p2 l1_p1)
		axb (vec-det av bv)
		axc (vec-det av cv)
		cxb (vec-det cv bv))
	(cond
		((= axb 0) :nil)
		((> axb 0)
			(cond
				((or (< axc 0) (> axc axb)) :nil)
				((or (< cxb 0) (> cxb axb)) :nil)
				(:t :t)))
		(:t
			(cond
				((or (> axc 0) (< axc axb)) :nil)
				((or (> cxb 0) (< cxb axb)) :nil)
				(:t :t)))))

(defun vec-collide-thick-lines-2d (l1_p1 l1_p2 l2_p1 l2_p2 r)
	(cond
		((vec-collide-lines-2d l1_p1 l1_p2 l2_p1 l2_p2))
		((<= (vec-sdist-to-line l2_p1 l1_p1 l1_p2) (setq r (* r r))))
		((<= (vec-sdist-to-line l2_p2 l1_p1 l1_p2) r))
		((<= (vec-sdist-to-line l1_p1 l2_p1 l2_p2) r))
		((<= (vec-sdist-to-line l1_p2 l2_p1 l2_p2) r))))

(defun vec-bounds-2d (paths)
	; (vec-bounds-2d paths) -> (min_v2 max_v2)
	(defq min_v (slice (first paths) 0 2) max_v (cat min_v))
	(each (# (each (#
					(vec-min %0 min_v min_v)
					(vec-max %0 max_v max_v)) (partition %0 2))) paths)
	(list min_v max_v))

(defun vec-bounds-ball (verts &optional stride)
	; (vec-bounds-ball verts [stride]) -> (centre radius)
	;a ball vertices a stride apart in a doubles are in, x y z the first
	;three of each: the middle of their box, out to the furthest of them,
	;(vec-extents) and (vec-far)
	(setd stride +vec3_size)
	(defq ext (vec-extents verts stride (const (doubles +double_1 +double_0 +double_0 +double_0 +double_1
			+double_0 +double_0 +double_0 +double_1)) (fill (doubles) 6 +double_0))
		centre (vec-scale (vec-add (slice ext 0 3) (slice ext 3 6)) +double_1/2))
	(list centre (sqrt (vec-far verts stride centre))))

(defun vec-bounds-box (verts &optional stride)
	; (vec-bounds-box verts [stride]) -> (lo hi)
	;the box vertices a stride apart in a doubles are in, x y z the first
	;three of each, its least corner and its most, (vec-extents)
	(setd stride +vec3_size)
	(defq ext (vec-extents verts stride (const (doubles +double_1 +double_0 +double_0 +double_0 +double_1
			+double_0 +double_0 +double_0 +double_1)) (fill (doubles) 6 +double_0)))
	(list (slice ext 0 3) (slice ext 3 6)))

(defun vec-box-of (places)
	; (vec-box-of (vec ...)) -> (lo hi)
	;the box places are in, a list of them, (vec-bounds-box) being of one
	;doubles of them all
	(list (reduce (const nums-min) places) (reduce (const nums-max) places)))

(defun vec-box-round (boxes)
	; (vec-box-round ((lo hi) ...)) -> (lo hi)
	;the box round boxes
	(list (reduce (const nums-min) (map (const first) boxes)) (reduce (const nums-max) (map (const second) boxes))))

(defun vec-bounds-sphere (verts &optional stride)
	; (vec-bounds-sphere verts [stride]) -> (center_v3 radius)
	;Ritter's ball the vertices are in, of the class of verts: their box's
	;middle and half its widest side, then each in turn, one further out
	;taking the ball out to it, (vec-ritter), in doubles, a floats made
	;doubles first and its answer singles
	(setd stride +vec3_size)
	(defq single (floats?? verts)
		out (vec-ritter (if single (nums-convert verts (doubles)) verts) stride (fill (doubles) 4 +double_0))
		center (slice out 0 3))
	(if single
		(list (nums-convert center (floats)) (n2f (elem-get out 3)))
		(list center (elem-get out 3))))

(defun vec-point-in-polygon (p paths winding_mode)
	; (vec-point-in-polygon p paths winding_mode) -> :t | :nil
	(defq winding 0)
	(bind '(px py) p)
	(if (some! (lambda (pth)
				(defq pth (partition pth 2) p1 (last pth))
				(some! (lambda (p2)
						(bind '(x1 y1) p1)
						(bind '(x2 y2) p2)
						(defq d (- (* (- x2 x1) (- py y1)) (* (- y2 y1) (- px x1))))
						(cond
							((and (= d 0)
									(<= (min x1 x2) px (max x1 x2))
									(<= (min y1 y2) py (max y1 y2)))
								:t)
							(:t
								(cond
									((<= y1 py)
										(and (> y2 py) (> d 0) (++ winding)))
									((and (<= y2 py) (< d 0))
										(-- winding)))
								(setq p1 p2)
								:nil)))
					(list pth)))
			(list paths))
		:t
		;0 is odd and even, +winding_odd_even of the canvas, which this
		;has no need of to be used
		(if (= winding_mode 0)
			(/= (logand winding 1) 0)
			(/= winding 0))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; boxes of the plane, a list (x y x1 y1), lines against them, and angles
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun vec-box-join-2d (a b)
	; (vec-box-join-2d a b) -> box | :nil
	;the box round two boxes, either can be :nil
	(cond
		((not a) b)
		((not b) a)
		(:t (list (min (first a) (first b)) (min (second a) (second b))
				(max (third a) (third b)) (max (elem-get a 3) (elem-get b 3))))))

(defun vec-collide-boxes-2d (a b)
	; (vec-collide-boxes-2d a b) -> :t | :nil
	(and a b (< (first a) (third b)) (< (first b) (third a))
		(< (second a) (elem-get b 3)) (< (second b) (elem-get a 3))))

(defun vec-collide-line-box-2d (x0 y0 x1 y1 bx by bx1 by1)
	; (vec-collide-line-box-2d x0 y0 x1 y1 bx by bx1 by1) -> :t | :nil
	;does a line from one point to another touch a box, be in it, cross
	;it or end in it. The line is cut to each side of the box in turn, and
	;touches if anything of it is left
	(defq dx (- x1 x0) dy (- y1 y0) t0 0.0 t1 1.0 ok :t)
	(each (lambda ((p q))
			(when ok
				(cond
					((= p 0.0) (if (< q 0.0) (setq ok :nil)))
					(:t (defq r (/ q p))
						(cond
							((< p 0.0) (cond ((> r t1) (setq ok :nil)) ((> r t0) (setq t0 r))))
							(:t (cond ((< r t0) (setq ok :nil)) ((< r t1) (setq t1 r)))))))))
		(list (list (neg dx) (- x0 bx)) (list dx (- bx1 x0)) (list (neg dy) (- y0 by)) (list dy (- by1 y0))))
	ok)

(defun vec-nearest-on-line-2d (x y x0 y0 x1 y1)
	; (vec-nearest-on-line-2d x y x0 y0 x1 y1) -> (px py t)
	;the point of a line nearest a point, and how far along it that is, 0 to 1
	(defq dx (- x1 x0) dy (- y1 y0) len2 (+ (* dx dx) (* dy dy))
		along (if (= len2 0.0) 0.0 (max 0.0 (min 1.0 (/ (+ (* (- x x0) dx) (* (- y y0) dy)) len2)))))
	(list (+ x0 (* along dx)) (+ y0 (* along dy)) along))

(defmacro num-wrap (k n)
	; (num-wrap k n) -> num
	;an index brought round into 0 to n less 1, one less than 0 too, n a
	;number or a var, read more than once
	`(% (+ (% ,k ,n) ,n) ,n))

(defun ray-span (from way lo hi)
	; (ray-span from way lo hi) -> :nil | (in out)
	;how far along a way a line from a place goes into the box lo to hi and
	;comes out, 0 if it starts in it; :nil if it never meets it ahead
	(defq in +double_0 out :nil)
	(each (lambda (o d l h)
			(cond
				((< (abs d) (const (/ +double_1 (n2d 1000000)))) (unless (<= l o h) (setq in +double_1 out +double_0)))
				(:t (defq s0 (/ (- l o) d) s1 (/ (- h o) d) s (max s0 s1))
					(setq in (max in (min s0 s1)) out (if out (min out s) s)))))
		from way lo hi)
	(and out (<= in out) (list in out)))

(ffi "lib/math/ray_box" ray-box)
; (ray-box from way lo hi most) -> :nil | along
;how far along a way a line from a place meets the box lo to hi, 0 if it
;starts in it, if it does by most. In VP, lib/math/lisp.vp

(ffi "lib/math/ray_ball" ray-ball)
; (ray-ball from way mid r most) -> :nil | along
;how far along a way, of length 1, a line from a place first meets a ball
;of a middle and a radius, if it does by most; none from in the ball, as it
;is only met on the way out. In VP, lib/math/lisp.vp

(defun vec-angle-wrap (a)
	; (vec-angle-wrap a) -> a
	;an angle as one of more than -pi and no more than pi
	(while (> a +fp_pi) (setq a (- a +fp_2pi)))
	(while (<= a (neg +fp_pi)) (setq a (+ a +fp_2pi)))
	a)
