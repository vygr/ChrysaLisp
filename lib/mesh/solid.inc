;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A solid being built: its triangles, each going round counter clockwise
; seen from the side its normal is out of, worked out from the normal
; given, so no face is ever turned in by hand, and its box.
;
; A vertex is its place, 1, its normal and what else is drawn of it, the
; doubles of attrs; of a solid made bare the 1 is left out, for a shader
; that has no use for it. A face is four places, or three, its fourth its third,
; and an outward normal at its first two and its last two, (solid-face):
; its two triangles go round the way the normal says. What it holds,
; (solid-verts), is drawn as lib/gpu/ draws triangles, and is closed and
; wound right by the checks of lib/mesh/check.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")

;a vertex, (solid-put): its place, 1, and its normal, its attrs after,
;from +solid_vert_size; one of a bare solid, its place and its normal
(enums +solid_vert 0
	(group at (enum x y z)) (enum w) (group normal (enum nx ny nz)))
(enums +solid_bare 0
	(group at (enum x y z)) (group normal (enum nx ny nz)))

;module
(env-push)

(ffi (path-to-absolute "./mesh_put") mesh-put)
; (mesh-put verts lo hi p w n attrs) -> :nil
;a vertex on the end of verts, its place p then all of w, n and attrs, each
;a doubles, and the box lo hi grown in place to hold p, native,
;lib/mesh/lisp.vp: every solid there is is put together by it

;the sides of a box no place is past
(defq +solid_far (n2d 1000000000))

(defun solid-make (&optional bare)
	; (solid-make [bare]) -> solid
	;a solid with nothing in it: its vertices, its box's least and most, and
	;what comes after the place of a vertex, a 1, or nothing if it is bare
	(list (doubles) (doubles +solid_far +solid_far +solid_far)
		(doubles (neg +solid_far) (neg +solid_far) (neg +solid_far))
		(if bare (doubles) (doubles +double_1))))

(defun solid-verts (s)
	; (solid-verts s) -> doubles
	(first s))

(defun solid-box (s)
	; (solid-box s) -> (lo hi)
	;as it is now: what is put in after grows the solid's own
	(list (cat (second s)) (cat (third s))))

(defun solid-put (s p n attrs)
	; (solid-put s p n attrs)
	;a vertex: its place p, its normal n and attrs, a doubles, and the box
	;grown to hold it
	(mesh-put (first s) (second s) (third s) p (elem-get s 3) n attrs))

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
	(bind '(verts lo hi w) s)
	(cond
		((solid-outward? a b c d (ifn out n0))
			(mesh-put verts lo hi a w n0 attrs_a) (mesh-put verts lo hi b w n0 attrs_b) (mesh-put verts lo hi c w n1 attrs_c)
			(mesh-put verts lo hi a w n0 attrs_a) (mesh-put verts lo hi c w n1 attrs_c) (mesh-put verts lo hi d w n1 attrs_d))
		(:t
			(mesh-put verts lo hi a w n0 attrs_a) (mesh-put verts lo hi d w n1 attrs_d) (mesh-put verts lo hi c w n1 attrs_c)
			(mesh-put verts lo hi a w n0 attrs_a) (mesh-put verts lo hi c w n1 attrs_c) (mesh-put verts lo hi b w n0 attrs_b))))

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

(defun solid-loft (s rings attrs &optional edge)
	; (solid-loft s rings attrs [edge])
	;a solid skinned over rings, each a list of as many places in turn round
	;it, all one way, the first and last filled: a hull, a limb, a cowl, flat
	;faced, every vertex drawn with attrs, a doubles. Which way is out is
	;by the way the rings go round, the once for all of it, so no face
	;however it is twisted is turned in. With edge, of rings of an even number
	;of places, every other face round it from the second, and all those of
	;its first length and its last, are drawn with that: its bevels
	(bind '(verts lo hi w) s)
	(defq middle (lambda (ring) (nums-scale (reduce! (const nums-add) (list ring) (first ring) 1 -1) (/ +double_1 (n2d (length ring)))))
		ring (first rings) m (middle ring) n (length ring)
		area (reduce (const nums-add) (map (lambda (p)
			(vec-cross-3d (nums-sub p m) (nums-sub (elem-get ring (% (inc (!)) n)) m))) ring))
		rings (if (< (nums-dot area (nums-sub (middle (second rings)) m)) +double_0) (map (# (reverse %0)) rings) rings)
		lengths (dec (length rings)) face (lambda (a b c d attrs)
			(defq out (vec-unit (vec-cross-3d (nums-sub c a) (nums-sub d b)) (const (doubles +double_0 +double_1 +double_0))))
			(mesh-put verts lo hi a w out attrs) (mesh-put verts lo hi b w out attrs) (mesh-put verts lo hi c w out attrs)
			(unless (eql c d)
				(mesh-put verts lo hi a w out attrs) (mesh-put verts lo hi c w out attrs) (mesh-put verts lo hi d w out attrs))))
	(each! (lambda (from to)
			(defq end (or (= (!) 0) (= (inc (!)) lengths)))
			(each (lambda (a d)
					(defq j (% (inc (!)) n))
					(face a (elem-get from j) (elem-get to j) d (if (and edge (or end (odd? (!)))) edge attrs)))
				from to))
		(list rings (rest rings)) 0 lengths)
	;its ends, the first seen from behind
	(defq from (first rings) to (last rings) a (first from) e (first to))
	(each! (lambda (b c p q) (face a c b b attrs) (face e p q q attrs)) (list from (rest from) to (rest to)) 1 (dec n)))

(defun solid-skin (s rings attrs_of front back)
	; (solid-skin s rings attrs_of front back)
	;(solid-loft)'s, but smooth, for what is all curves: at each place the
	;normal is of the rings either side of it and its neighbours round it.
	;Each face of four is drawn with (attrs_of normal place), the middle of
	;the normals of two of its corners and the first of its places, and its
	;ends, flat, with front and back. attrs_of runs in the caller's scope,
	;never this one's, so no name here hides one of its own, (callback)
	(bind '(verts lo hi w) s)
	(defq caller (penv) n (length rings) m (length (first rings))
		mids (map (# (nums-scale (reduce (const nums-add) %0 (doubles +double_0 +double_0 +double_0)) (recip (n2d m)))) rings)
		none (const (doubles +double_0 +double_1 +double_0))
		;do the rings go round counter clockwise seen from the first's end
		ring (first rings) mid (first mids)
		way (reduce (const nums-add) (map (# (vec-cross-3d (nums-sub %0 mid) (nums-sub (elem-get ring (% (inc (!)) m)) mid))) ring))
		seen (< (nums-dot way (nums-sub (second mids) mid)) +double_0)
		norms (map! (lambda (r)
				(defq i (!) ra (elem-get rings (max 0 (dec i))) rb (elem-get rings (min (dec n) (inc i))))
				(map! (lambda ()
						(defq j (!) round (nums-sub (elem-get r (% (inc j) m)) (elem-get r (% (+ j (dec m)) m))) along (nums-sub (elem-get rb j) (elem-get ra j)))
						(vec-unit (if seen (vec-cross-3d along round) (vec-cross-3d round along)) none))
					'() 0 m))
			(list rings) 0 n)
		tri (lambda (a b c na nb nc attrs)
			(mesh-put verts lo hi a w na attrs)
			(cond
				(seen (mesh-put verts lo hi b w nb attrs) (mesh-put verts lo hi c w nc attrs))
				(:t (mesh-put verts lo hi c w nc attrs) (mesh-put verts lo hi b w nb attrs))))
		end (lambda (ring out attrs)
			(defq a (first ring))
			(each! (lambda (b c) (tri a b c out out out attrs)) (list (slice ring 1 -2) (slice ring 2 -1)))))
	(each (lambda (r0 r1 n0 n1)
			(times m
				(defq j (!) k (% (inc j) m) a (elem-get r0 j) c (elem-get r1 k) na (elem-get n0 j) nc (elem-get n1 k)
					attrs (callback attrs_of caller (nums-scale (nums-add na nc) +double_1/2) a))
				(tri a (elem-get r1 j) c na (elem-get n1 j) nc attrs)
				(tri a c (elem-get r0 k) na nc (elem-get n0 k) attrs)))
		(most rings) (rest rings) (most norms) (rest norms))
	(end ring (vec-unit (nums-sub mid (second mids)) none) front)
	(end (reverse (last rings)) (vec-unit (nums-sub (last mids) (elem-get mids (- n 2))) none) back))

(defun solid-oval (many put along wide low high top bottom &optional side)
	; (solid-oval many put along wide low high top bottom [side]) -> (place ...)
	;a ring for (solid-skin) or (solid-loft), so many places round a cross
	;section from its top, so far along, so wide either way, from low to
	;high, and so far to a side. Its upper half is as square as the power top
	;and its lower as bottom, 2 an ellipse, more squarer. (put x h along)
	;gives the place of a corner, as of (solid-hull), in the caller's scope
	(setd side +double_0)
	(defq caller (penv) mid (* (+ low high) +double_1/2) tall (* (- high low) +double_1/2)
		curved (lambda (v e) (if (< v +double_0) (neg (pow (neg v) e)) (pow v e))))
	(map! (lambda ()
			(defq a (* (n2d (!)) (/ +double_2pi (n2d many))) c (cos a) s (sin a)
				e (/ +double_2 (if (>= c +double_0) top bottom)))
			(callback put caller (+ side (* wide (curved s e))) (+ mid (* tall (curved c e))) along))
		'() 0 many))

(defun solid-hull (s put rings attrs &optional edge)
	; (solid-hull s put ((along low_wide high_wide low high cut [side]) ...) attrs [edge])
	;a hull, (solid-loft) of rings of eight, each how far along it is, how
	;wide either way at its low side and at its high, from low to high, its
	;corners cut off by so much, and how far to a side. Which way it lies is
	;(put x h along)'s, that gives the place of a corner. Its bevels are drawn
	;with edge, if given
	(solid-loft s (map (lambda ((along low_wide high_wide low high cut &optional side))
			(setd side 0.0)
			(map (lambda ((x h)) (put (+ side x) h along))
				(list (list (- cut low_wide) low) (list (- low_wide cut) low) (list low_wide (+ low cut)) (list high_wide (- high cut))
					(list (- high_wide cut) high) (list (- cut high_wide) high) (list (neg high_wide) (- high cut)) (list (neg low_wide) (+ low cut)))))
		rings) attrs edge))

(defun solid-turned (s sides axis at profile attrs &optional soft)
	; (solid-turned s sides axis at profile attrs [soft])
	;a solid turned on a lathe, a drum, a bearing, a tank, a dome: round an
	;axis, 0 x, 1 y or 2 z, through a place, of so many sides, smooth round
	;it. The profile is a list of (radius along [attrs]), along going up or
	;the same, radius 0 at the first and the last for it to be closed, each with
	;what is drawn of the faces from it to the next, attrs if not said; its
	;rings are sharp edges, or smooth too with soft, the way out at one that
	;of the straight from the ring before it to the ring after. Going down
	;instead it is seen from inside, a bore, and with along the same out
	;to the axis or from it, a disc
	(bind '(verts lo hi w) s)
	(defq many (length profile) unit (lambda (n) (defq v (doubles +double_0 +double_0 +double_0)) (elem-set v (% (+ axis n) 3) +double_1) v)
		;the way along the axis, and that out from it at each side, the first
		;again after the last
		along_way (unit 0) across (unit 1) up (unit 2)
		ways (map! (lambda ()
			(defq turn (/ (* (n2d (!)) +double_2pi) (n2d sides)))
			(nums-add (nums-scale across (cos turn)) (nums-scale up (sin turn)))) '() 0 sides)
		ways (push ways (first ways))
		;so far out and along, all the way round
		round (lambda (r a) (defq mid (nums-scale along_way a)) (map (# (nums-add-scaled mid %0 r)) ways))
		;the way out, round the axis and along it, of the straight from a
		;ring to another
		out-of (lambda (from to)
			(bind '(r0 a0 &ignore) (elem-get profile from))
			(bind '(r1 a1 &ignore) (elem-get profile to))
			(defq dr (- r1 r0) da (- a1 a0) long (sqrt (+ (* dr dr) (* da da))))
			(if (> long +double_0) (list (/ da long) (/ (neg dr) long)) (list +double_1 +double_0)))
		;at a ring, for the length from here
		out-at (lambda (ring here)
			(if soft (out-of (max 0 (dec ring)) (min (dec many) (inc ring))) (out-of here (inc here)))))
	(each! (lambda ((r0 a0 &optional own) (r1 a1 &ignore))
			(defq here (!) what (ifn own attrs))
			(defq low (map (# (nums-add at %0)) (round r0 a0)) high (map (# (nums-add at %0)) (round r1 a1))
				outs0 (apply round (out-at here here)) outs1 (if soft (apply round (out-at (inc here) here)) outs0))
			;each face of four, a b round the lower ring and d c the upper
			(each (lambda (a b c d na nb nc nd)
					(when (> r0 +double_0) (mesh-put verts lo hi a w na what) (mesh-put verts lo hi b w nb what) (mesh-put verts lo hi c w nc what))
					(when (> r1 +double_0) (mesh-put verts lo hi a w na what) (mesh-put verts lo hi c w nc what) (mesh-put verts lo hi d w nd what)))
				(most low) (rest low) (rest high) (most high) (most outs0) (rest outs0) (rest outs1) (most outs1)))
		(list profile (rest profile)) 0 (dec many)))

;module
(export-symbols '(solid-make solid-verts solid-box solid-put solid-outward? solid-face solid-prism solid-loft solid-skin solid-oval solid-hull solid-turned))
(env-pop)
