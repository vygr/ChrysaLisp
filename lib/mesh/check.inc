;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Checks of a mesh of triangles, a doubles of vertices, three a triangle,
; each stride doubles, its place x y z first and its normal from the fifth
; on, as lib/gpu/ draws them.
;
; A solid is closed: every edge of it is an edge of two of its triangles,
; once each way, each going round counter clockwise seen from its outside,
; so none is open and none faces in among the rest, (mesh-edges). Each
; triangle goes round the way its normal says, (mesh-misturned). Places
; are the same within +mesh_near, a tenth of a millimetre, so two made of
; the same corner by two sums are the one place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/vector.inc")

;module
(env-push)

;how many places to a metre a place is known by, so within a tenth of a
;millimetre is the same
(defq +mesh_near (n2d 10000)
	;the least twice the area of a triangle that turns either way, a
	;square millimetre, so one flat as a line, its turn only the rounding
	;of places thousands of metres out, is not counted
	+mesh_flat (/ +double_2 (n2d 1000000))
	;how far against its normal a triangle must face to be turned the wrong
	;way, the cos of the angle past a right angle, so one at right angles,
	;a skirt hung down with the land's normal, is neither
	+mesh_lean (/ +double_1 (n2d 10)))

(defun mesh-turn (verts t stride)
	; (mesh-turn verts t stride) -> doubles
	;the cross of two edges of triangle t, its way out and twice its area
	(defq b (* t 3 stride)
		p0 (slice verts b (+ b 3)) e1 (nums-sub (slice verts (+ b stride) (+ b stride 3)) p0)
		e2 (nums-sub (slice verts (+ b stride stride) (+ b stride stride 3)) p0))
	(doubles (- (* (elem-get e1 1) (elem-get e2 2)) (* (elem-get e1 2) (elem-get e2 1)))
		(- (* (elem-get e1 2) (elem-get e2 0)) (* (elem-get e1 0) (elem-get e2 2)))
		(- (* (elem-get e1 0) (elem-get e2 1)) (* (elem-get e1 1) (elem-get e2 0)))))

(defun mesh-flat? (verts t stride)
	; (mesh-flat? verts t stride) -> :t | :nil
	;is triangle t of no area, to +mesh_flat
	(defq g (mesh-turn verts t stride))
	(<= (nums-dot g g) (* +mesh_flat +mesh_flat)))

(defun mesh-place (verts i stride)
	; (mesh-place verts i stride) -> str
	;the place of vertex i, known to +mesh_near
	(defq b (* i stride) known (# (str (n2i (floor (+ (* %0 +mesh_near) +double_1/2))))))
	(cat (known (elem-get verts b)) " " (known (elem-get verts (inc b))) " " (known (elem-get verts (+ b 2)))))

(defun mesh-edges (verts stride)
	; (mesh-edges verts stride) -> (open doubled)
	;how many of a mesh's edges have no triangle the other way, open, and
	;how many have more than one the same way, doubled: a closed solid none
	;of either. A triangle of no area is not counted
	(defq edges (Fmap 1009) open 0 doubled 0 places (list))
	(times (/ (length verts) stride) (push places (mesh-place verts (!) stride)))
	(times (/ (length places) 3)
		(defq t (* 3 (!)) a (elem-get places t) b (elem-get places (inc t)) c (elem-get places (+ t 2)))
		(unless (or (eql a b) (eql b c) (eql c a) (mesh-flat? verts (!) stride))
			(each (lambda ((p q)) (. edges :update (cat p ">" q) (# (inc (ifn %0 0)))))
				(list (list a b) (list b c) (list c a)))))
	(. edges :each (lambda (k v)
		(defq at (find ">" k) back (cat (slice k (inc at) -1) ">" (slice k 0 at)))
		(unless (. edges :find back) (setq open (inc open)))
		(if (> v 1) (setq doubled (inc doubled)))))
	(list open doubled))

(defun mesh-misturned (verts stride)
	; (mesh-misturned verts stride) -> num
	;how many triangles go round against the normal of their first corner,
	;more than +mesh_lean past a right angle, seen from the side it points
	;to: one drawn culled would be seen only from behind. A triangle of no
	;area is not counted
	(defq out 0)
	(times (/ (length verts) (* 3 stride))
		(defq g (mesh-turn verts (!) stride) b (* (!) 3 stride) n (slice verts (+ b 4) (+ b 7)) len2 (nums-dot g g))
		(and (> len2 (* +mesh_flat +mesh_flat)) (< (nums-dot g n) (neg (* +mesh_lean (sqrt len2))))
			(setq out (inc out))))
	out)

(defun mesh-open-inside (verts stride x0 z0 x1 z1 &optional hole)
	; (mesh-open-inside verts stride x0 z0 x1 z1 [hole]) -> num
	;how many of a surface's edges have no triangle the other way and an end
	;inside its border, x0 to x1 and z0 to z1 more than +mesh_near in: a
	;surface's own edges, a chunk of land's say, all on its border, and the
	;rest closed; but an edge (hole a b), a and b its ends' places, is of a
	;hole the surface has
	(defq edges (Fset 1009) out 0 places (list) near (/ +double_1 +mesh_near)
		inside? (lambda (i) (defq b (* i stride) x (elem-get verts b) z (elem-get verts (+ b 2)))
			(and (< (+ x0 near) x (- x1 near)) (< (+ z0 near) z (- z1 near)))))
	(times (/ (length verts) stride) (push places (mesh-place verts (!) stride)))
	(times (/ (length places) 3)
		(defq t (* 3 (!)) a (elem-get places t) b (elem-get places (inc t)) c (elem-get places (+ t 2)))
		(unless (or (eql a b) (eql b c) (eql c a) (mesh-flat? verts (!) stride))
			(. edges :insert (cat a ">" b)) (. edges :insert (cat b ">" c)) (. edges :insert (cat c ">" a))))
	(times (/ (length places) 3)
		(defq t (* 3 (!)))
		(unless (mesh-flat? verts (!) stride) (each (lambda ((u w))
				(defq p (elem-get places u) q (elem-get places w))
				(and (not (eql p q)) (not (. edges :find (cat q ">" p))) (or (inside? u) (inside? w))
					(not (and hole (hole (slice verts (* u stride) (+ (* u stride) 3)) (slice verts (* w stride) (+ (* w stride) 3)))))
					(setq out (inc out))))
			(list (list t (inc t)) (list (inc t) (+ t 2)) (list (+ t 2) t)))))
	out)

;module
(export-symbols '(mesh-edges mesh-misturned mesh-place mesh-open-inside mesh-turn mesh-flat?))
(env-pop)
