;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A solid being built: its triangles, each going round counter clockwise
; seen from the side its normal is out of, worked out from the normal
; given, so no face is ever turned in by hand, and its box.
;
; A vertex is its place, 1, its normal and what else is drawn of it, the
; doubles of attrs. A face is four places, or three, its fourth its third,
; and an outward normal at its first two and its last two, (solid-face):
; its two triangles go round the way the normal says. What it holds,
; (solid-verts), is drawn as lib/gpu/ draws triangles, and is closed and
; wound right by the checks of lib/mesh/check.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/vector.inc")

;a vertex, (solid-put): its place, 1, and its normal, its attrs after,
;from +solid_vert_size
(enums +solid_vert 0
	(group at (enum x y z)) (enum w) (group normal (enum nx ny nz)))

;module
(env-push)

;the sides of a box no place is past
(defq +solid_far (n2d 1000000000))

(defun solid-make ()
	; (solid-make) -> solid
	;a solid with nothing in it: its vertices, and its box's least and most
	(list (doubles) (doubles +solid_far +solid_far +solid_far)
		(doubles (neg +solid_far) (neg +solid_far) (neg +solid_far))))

(defun solid-verts (s)
	; (solid-verts s) -> doubles
	(first s))

(defun solid-box (s)
	; (solid-box s) -> (lo hi)
	(rest s))

(defun solid-put (s p n attrs)
	; (solid-put s p n attrs)
	;a vertex: its place p, its normal n and attrs, a doubles, and the box
	;grown to hold it
	(push (first s) (first p) (second p) (third p) +double_1
		(first n) (second n) (third n))
	(each (# (push (first s) %0)) attrs)
	(elem-set s 1 (nums-min (second s) p))
	(elem-set s 2 (nums-max (third s) p)))

(defun solid-outward? (a b c d out)
	; (solid-outward? a b c d out) -> :t | :nil
	;do places a b c d go round counter clockwise seen from where out
	;points, by the cross of their diagonals, so a face with a corner of
	;its own twice, a triangle, is known as well
	(defq e (nums-sub c a) g (nums-sub d b))
	(>= (vec-dot out (vec-cross-3d e g)) +double_0))

(defun solid-face (s a b c d n0 n1 attrs_a attrs_b attrs_c attrs_d &optional out)
	; (solid-face s a b c d n0 n1 attrs_a attrs_b attrs_c attrs_d [out])
	;a face of four places in turn round it, its normal n0 at a and b and
	;n1 at c and d, each its attrs: two triangles, a b c and a c d, turned
	;to go round counter clockwise seen from out, n0 if none is given
	(defq out (ifn out n0))
	(cond
		((solid-outward? a b c d out)
			(solid-put s a n0 attrs_a) (solid-put s b n0 attrs_b) (solid-put s c n1 attrs_c)
			(solid-put s a n0 attrs_a) (solid-put s c n1 attrs_c) (solid-put s d n1 attrs_d))
		(:t
			(solid-put s a n0 attrs_a) (solid-put s d n1 attrs_d) (solid-put s c n1 attrs_c)
			(solid-put s a n0 attrs_a) (solid-put s c n1 attrs_c) (solid-put s b n0 attrs_b))))

(defun solid-prism (s corners lo hi attrs)
	; (solid-prism s corners lo hi attrs)
	;a solid upright prism, a column, its footprint the convex polygon of
	;corners, each (x z), from height lo to hi: its sides, its top and its
	;bottom, each face turned out of its middle, every vertex drawn with
	;attrs, a doubles
	(defq m (length corners) mid (doubles +double_0 +double_0 +double_0)
		up (const (doubles +double_0 +double_1 +double_0)) down (const (doubles +double_0 +double_-1 +double_0))
		at (lambda ((x z) y) (doubles x y z)))
	(each (lambda ((x z)) (setq mid (nums-add mid (doubles (/ x (n2d m)) +double_0 (/ z (n2d m)))))) corners)
	(each (lambda (a)
			(defq b (elem-get corners (% (inc (!)) m))
				out (vec-norm (nums-sub (nums-scale (nums-add (at a +double_0) (at b +double_0)) +double_1/2) mid)))
			(solid-face s (at a hi) (at b hi) (at b lo) (at a lo) out out attrs attrs attrs attrs))
		corners)
	(each! (lambda (b)
			(defq c (elem-get corners (inc (!))) a (first corners))
			(solid-face s (at a hi) (at b hi) (at c hi) (at c hi) up up attrs attrs attrs attrs)
			(solid-face s (at a lo) (at b lo) (at c lo) (at c lo) down down attrs attrs attrs attrs))
		(list corners) 1 (dec m)))

(defun solid-loft (s rings attrs)
	; (solid-loft s rings attrs)
	;a solid skinned over rings, each a list of as many places in turn round
	;it, all one way, the first and last filled: a hull, a limb, a cowl, flat
	;faced, every vertex drawn with attrs, a doubles. Which way is out is
	;by the way the rings go round, the once for all of it, so no face
	;however it is twisted is turned in
	(defq middle (lambda (ring) (nums-scale (reduce! (const nums-add) (list ring) (first ring) 1 -1) (/ +double_1 (n2d (length ring)))))
		ring (first rings) m (middle ring) n (length ring)
		area (reduce (const nums-add) (map (lambda (p)
			(vec-cross-3d (nums-sub p m) (nums-sub (elem-get ring (% (inc (!)) n)) m))) ring))
		rings (if (< (nums-dot area (nums-sub (middle (second rings)) m)) +double_0) (map (# (reverse %0)) rings) rings)
		face (lambda (a b c d)
			(defq out (vec-unit (vec-cross-3d (nums-sub c a) (nums-sub d b)) (const (doubles +double_0 +double_1 +double_0))))
			(each (# (solid-put s %0 out attrs)) (if (eql c d) (list a b c) (list a b c a c d)))))
	(each! (lambda (from to)
			(each (lambda (a d)
					(defq j (% (inc (!)) n))
					(face a (elem-get from j) (elem-get to j) d))
				from to))
		(list rings (rest rings)) 0 (dec (length rings)))
	;its ends, the first seen from behind
	(defq from (first rings) to (last rings) a (first from) e (first to))
	(each! (lambda (b c p q) (face a c b b) (face e p q q)) (list from (rest from) to (rest to)) 1 (dec n)))

;module
(export-symbols '(solid-make solid-verts solid-box solid-put solid-outward? solid-face solid-prism solid-loft))
(env-pop)
