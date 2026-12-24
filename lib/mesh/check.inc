;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Checks of a mesh of triangles, a doubles of vertices, three a triangle,
; each stride doubles, its place x y z first and its normal from the fifth
; on, as lib/gpu/ draws them.
;
; A solid is closed: every edge of it is an edge of two of its triangles,
; once each way, each going round counter clockwise seen from its outside,
; so none is open and none faces in among the rest, (mesh-edges). Each
; triangle goes round the way its normal says, (mesh-misturned), and none
; is in one plane with one of another kind over it, (mesh-fights). Places
; are the same within +mesh_near, a tenth of a millimetre, so two made of
; the same corner by two sums are the one place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/vector.inc")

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
	+mesh_lean (/ +double_1 (n2d 10))
	;how steep a triangle is a wall, upright, a skirt or the wall of a cut,
	;not a slope of the land
	+mesh_wall (n2d 50)
	;how near two planes are the one, metres, and how many ways to 1 a
	;normal is told apart by
	+mesh_fight (/ +double_1 (n2d 50)) +mesh_ways (n2d 50)
	;the cell and those round it, of a place's grid
	+mesh_round ''((-1 -1 -1) (-1 -1 0) (-1 -1 1) (-1 0 -1) (-1 0 0) (-1 0 1) (-1 1 -1) (-1 1 0) (-1 1 1)
		(0 -1 -1) (0 -1 0) (0 -1 1) (0 0 -1) (0 0 0) (0 0 1) (0 1 -1) (0 1 0) (0 1 1)
		(1 -1 -1) (1 -1 0) (1 -1 1) (1 0 -1) (1 0 0) (1 0 1) (1 1 -1) (1 1 0) (1 1 1)))

(defun mesh-turn (verts t stride)
	; (mesh-turn verts t stride) -> doubles
	;the cross of two edges of triangle t, its way out and twice its area
	(defq b (* t 3 stride)
		p0 (slice verts b (+ b 3)) e1 (nums-sub (slice verts (+ b stride) (+ b stride 3)) p0)
		e2 (nums-sub (slice verts (+ b stride stride) (+ b stride stride 3)) p0))
	(vec-cross-3d e1 e2))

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
				(and (nql p q) (not (. edges :find (cat q ">" p))) (or (inside? u) (inside? w))
					(nand hole (hole (slice verts (* u stride) (+ (* u stride) 3)) (slice verts (* w stride) (+ (* w stride) 3))))
					(setq out (inc out))))
			(list (list t (inc t)) (list (inc t) (+ t 2)) (list (+ t 2) t)))))
	out)

(defun mesh-slope (verts t stride)
	; (mesh-slope verts t stride) -> double | :nil
	;how steep triangle t is, its rise over its run, :nil if of no area
	(defq g (mesh-turn verts t stride) across (sqrt (+ (* (first g) (first g)) (* (third g) (third g))))
		up (abs (second g)))
	(cond ((mesh-flat? verts t stride) :nil) ((= up +double_0) +mesh_wall) ((min +mesh_wall (/ across up)))))

(defun mesh-steep (verts stride slope)
	; (mesh-steep verts stride slope) -> (t ...)
	;the triangles of a surface steeper than slope but not a wall, not
	;+mesh_wall steep or more: a land's spike or horn, where nothing of it
	;may be steeper than its slopes, its walls and skirts upright
	(defq out (list))
	(times (/ (length verts) (* 3 stride))
		(defq k (mesh-slope verts (!) stride))
		(and k (> k slope) (< k +mesh_wall) (push out (!))))
	out)

(defun mesh-folds (verts stride turn)
	; (mesh-folds verts stride turn) -> ((t u) ...)
	;the pairs of triangles of a surface meeting on an edge over a crest,
	;each going down from it, their ways out more than turn apart, the cos
	;of the angle: a knife edge a grid's places miss the top of, a saw's
	;tooth seen against the sky. Not a wall, +mesh_wall steep or more
	(defq edges (Fmap 1009) out (list) places (list) ways (list))
	(times (/ (length verts) stride) (push places (mesh-place verts (!) stride)))
	(times (/ (length places) 3)
		(defq t (!) g (mesh-turn verts t stride) k (mesh-slope verts t stride))
		(push ways (and k (< k +mesh_wall) (vec-norm g)))
		(when (elem-get ways t)
			(defq a (elem-get places (* 3 t)) b (elem-get places (inc (* 3 t))) c (elem-get places (+ (* 3 t) 2)))
			(each (lambda ((p q)) (. edges :insert (cat p ">" q) t)) (list (list a b) (list b c) (list c a)))))
	(. edges :each (lambda (k t)
		(defq at (find ">" k) back (. edges :find (cat (slice k (inc at) -1) ">" (slice k 0 at))))
		(when (and back (< t back))
			(defq gt (elem-get ways t) gb (elem-get ways back))
			(when (< (nums-dot gt gb) turn)
				;over a crest: the far corner of each under the other's plane
				(defq bc (* 3 back) far (some (lambda (i) (defq v (slice verts (* (+ bc i) stride) (+ (* (+ bc i) stride) 3)))
						(unless (find (mesh-place verts (+ bc i) stride) (list (slice k 0 at) (slice k (inc at) -1))) v)) '(0 1 2))
					on (slice verts (* 3 t stride) (+ (* 3 t stride) 3)))
				(and far (< (nums-dot (nums-sub far on) gt) +double_0) (push out (list t back)))))))
	out)

(defun mesh-hairs (verts stride near)
	; (mesh-hairs verts stride near) -> (pairs slivers)
	;how many pairs of a mesh's vertices are within near and not the same
	;place, to +mesh_near, each pair once, and how many triangles are of
	;less than near squared in area, none too: no tool may make either
	(defq cells (Fmap 1009) pairs 0 slivers 0 inv (/ +double_1 (* near +double_2)) seen (Fset 1009)
		key (lambda (p) (str (n2i (floor (* (first p) inv))) " " (n2i (floor (* (second p) inv))) " " (n2i (floor (* (third p) inv))))))
	(times (/ (length verts) stride)
		(defq k (mesh-place verts (!) stride))
		(unless (. seen :find k) (. seen :insert k)
			(defq p (slice verts (* (!) stride) (+ (* (!) stride) 3)))
			(. cells :update (key p) (# (push (ifn %0 (list)) p)))))
	(. cells :each (lambda (k ps)
		(bind '(gx gy gz) (map (const str-to-num) (split k " ")))
		(each (lambda (p)
				(each (lambda ((dx dy dz))
						(each (lambda (q)
								(defq d (nums-sub p q) l (sqrt (nums-dot d d)))
								(and (> l (/ +double_1 +mesh_near)) (< l near) (setq pairs (inc pairs))))
							(ifn (. cells :find (str (+ gx dx) " " (+ gy dy) " " (+ gz dz))) '())))
					+mesh_round))
			ps)))
	(times (/ (length verts) (* 3 stride))
		(defq g (mesh-turn verts (!) stride))
		(if (< (sqrt (nums-dot g g)) (* +double_2 near near)) (setq slivers (inc slivers))))
	(list (/ pairs 2) slivers))

(defun mesh-overshoot (verts stride x0 z0 cell tol)
	; (mesh-overshoot verts stride x0 z0 cell tol) -> ((p by) ...)
	;the vertices of a surface made of a grid, its places cell apart from x0
	;z0, that are not on a place of it and stand above the highest corner of
	;their cell, or below the lowest, by more than tol: a point of a cut or a
	;fan between the grid's places is of the land between them, never a horn
	;out of it, each place once. The corners those of the mesh, its highest
	;at each place, so a skirt under it is not one
	(defq tops (Fmap 1009) inv (/ +double_1 cell) near (/ +double_1 +mesh_near) out (list) seen (Fset 101)
)
	(times (/ (length verts) stride)
		(defq b (* (!) stride) x (elem-get verts b) y (elem-get verts (inc b)) z (elem-get verts (+ b 2))
			fi (* (- x x0) inv) fj (* (- z z0) inv) i (n2i (floor (+ fi +double_1/2))) j (n2i (floor (+ fj +double_1/2))))
		(and (< (abs (- fi (n2d i))) near) (< (abs (- fj (n2d j))) near)
			(. tops :update (str i " " j) (# (if %0 (max %0 y) y)))))
	(times (/ (length verts) stride)
		(defq b (* (!) stride) x (elem-get verts b) y (elem-get verts (inc b)) z (elem-get verts (+ b 2))
			fi (* (- x x0) inv) fj (* (- z z0) inv) i (n2i (floor fi)) j (n2i (floor fj)))
		(unless (and (< (abs (- fi (n2d (n2i (floor (+ fi +double_1/2)))))) near) (< (abs (- fj (n2d (n2i (floor (+ fj +double_1/2)))))) near))
			(defq cs (map (# (. tops :find (str (+ i (first %0)) " " (+ j (second %0))))) '((0 0) (1 0) (0 1) (1 1))))
			(unless (or (find :nil cs) (. seen :find (defq k (mesh-place verts (!) stride))))
				(. seen :insert k)
				(defq hi (reduce (const max) cs (first cs)) lo (reduce (const min) cs (first cs)))
				(cond
					((> y (+ hi tol)) (push out (list (slice verts b (+ b 3)) (- y hi))))
					((< y (- lo tol)) (push out (list (slice verts b (+ b 3)) (- y lo))))))))
	out)

(defun mesh-fights (verts stride kind)
	; (mesh-fights verts stride kind) -> num
	;how many pairs of triangles of two kinds, the double at kind of a
	;vertex, face one way in one plane, to +mesh_fight, the middle of one
	;on the other: which of them is seen is by the rounding of their
	;depths, so the two flicker through each other
	(defq faces (Fmap 101) fights 0
		on? (lambda (m n (a b c))
			(every (lambda (p q) (>= (nums-dot n (vec-cross-3d (nums-sub q p) (nums-sub m p))) (neg +mesh_flat)))
				(list a b c) (list b c a))))
	(times (/ (length verts) (* 3 stride))
		(unless (mesh-flat? verts (!) stride)
			(defq b (* (!) 3 stride) n (vec-norm (mesh-turn verts (!) stride))
				tri (map! (# (slice verts (defq o (+ b (* (!) stride))) (+ o 3))) '() 0 3)
				mid (nums-scale (nums-add (nums-add (first tri) (second tri)) (third tri)) (const (/ +double_1 (n2d 3))))
				far (nums-dot n mid) sort_of (elem-get verts (+ b kind))
				key (str (map (# (n2i (floor (+ (* %0 +mesh_ways) +double_1/2)))) n)) same (. faces :find key))
			(each (lambda ((far1 sort1 tri1 mid1))
					(and (/= sort_of sort1) (< (abs (- far far1)) +mesh_fight) (or (on? mid n tri1) (on? mid1 n tri))
						(setq fights (inc fights))))
				(ifn same '()))
			(. faces :insert key (push (ifn same (list)) (list far sort_of tri mid)))))
	fights)

;module
(export-symbols '(mesh-edges mesh-misturned mesh-fights mesh-place mesh-open-inside mesh-turn mesh-flat?
	mesh-slope mesh-steep mesh-folds mesh-hairs mesh-overshoot))
(env-pop)
