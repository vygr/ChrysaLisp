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
	+mesh_flat (/ +double_2 (n2d 1000000)))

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
		(unless (or (eql a b) (eql b c) (eql c a))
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
	;seen from the side it points to: one drawn culled would be seen only
	;from behind. A triangle of no area is not counted
	(defq out 0)
	(times (/ (length verts) (* 3 stride))
		(defq b (* (!) 3 stride)
			p0 (slice verts b (+ b 3)) p1 (slice verts (+ b stride) (+ b stride 3)) p2 (slice verts (+ b stride stride) (+ b stride stride 3))
			n (slice verts (+ b 4) (+ b 7)) e1 (nums-sub p1 p0) e2 (nums-sub p2 p0)
			g (doubles (- (* (elem-get e1 1) (elem-get e2 2)) (* (elem-get e1 2) (elem-get e2 1)))
				(- (* (elem-get e1 2) (elem-get e2 0)) (* (elem-get e1 0) (elem-get e2 2)))
				(- (* (elem-get e1 0) (elem-get e2 1)) (* (elem-get e1 1) (elem-get e2 0)))))
		(and (> (nums-dot g g) (* +mesh_flat +mesh_flat)) (< (nums-dot g n) +double_0) (setq out (inc out))))
	out)

;module
(export-symbols '(mesh-edges mesh-misturned mesh-place))
(env-pop)
