;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A surface of one value at each place of a plane, a height field, made of
; fewer triangles: each vertex taken out that the triangles left without it
; hold to within a tolerance, of its height and anything else asked, and of
; every place taken out before under them, the surface as first made.
;
; The hole a vertex leaves is the ring of vertices round it, cut by its ears
; as seen from over the plane, so every triangle still goes round the one
; way and the surface stays a height field, closed as it was. A vertex the
; caller locks stays: the surface's border, so a neighbour's meets it, and
; where what it is drawn with changes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/vector.inc")

;module
(env-push)

;the least twice the area of a triangle seen from over the plane
(defq +reduce_tiny (/ +double_1 (n2d 1000000)))

(defun mesh-reduce (verts tris locked tol plan held)
	; (mesh-reduce verts tris locked tol plan held) -> tris
	;a surface's triangles fewer, a surface of one value at each place of a
	;plane, a height field: verts its vertices, each a doubles; tris each
	;(a b c) of them, going round the one way seen from over the plane; plan
	;the two of a vertex's doubles that are its place in the plane, (0 2) a
	;land's x and z; held the others that must stay within tol, its height
	;and any other; locked each vertex's :t if it is to stay. A vertex not
	;locked is taken out where the hole it leaves, filled by its ears seen
	;from over the plane, is within tol of each held value of every place
	;taken out under it, as first made, so no taking out adds to another's
	;error. Two sweeps, each vertex in turn
	(bind '(u w) plan)
	;each vertex's place in the plane and its held values, a doubles each
	(defq us (doubles) ws (doubles) hs (map (lambda (k) (doubles)) held))
	(each (lambda (v)
			(push us (elem-get v u)) (push ws (elem-get v w))
			(each (lambda (k h) (push h (elem-get v k))) held hs))
		verts)
	(defq tri_v (list) covers (list) around (list) s0 +double_0 tiny +reduce_tiny
		area2 (lambda (a b c)
			(defq ua (elem-get us a) wa (elem-get ws a))
			(- (* (- (elem-get us b) ua) (- (elem-get ws c) wa))
				(* (- (elem-get ws b) wa) (- (elem-get us c) ua))))
		;the triangle of tris holding place p seen from above, and how much of
		;each corner it is, or :nil
		holding (lambda (p tris)
			(defq out :nil)
			(each (lambda ((a b c))
					(unless out
						(defq t (area2 a b c) la (/ (area2 p b c) t) lb (/ (area2 a p c) t) lc (/ (area2 a b p) t))
						(and (>= la (neg tiny)) (>= lb (neg tiny)) (>= lc (neg tiny))
							(setq out (list a b c la lb lc)))))
				tris)
			out)
		;the vertices round v in turn, the way its triangles go, :nil if not
		;all the way round
		ring (lambda (v ts)
			(defq nexts (list))
			(each (lambda (t)
					(bind '(a b c) (elem-get tri_v t))
					(push nexts (cond ((= a v) (list b c)) ((= b v) (list c a)) ((list a b)))))
				ts)
			(defq out (list (first (first nexts))) at (second (first nexts)) ok :t)
			(while (and ok (/= at (first out)))
				(push out at)
				(if (defq e (some (lambda (e) (if (= (first e) at) e)) nexts))
					(setq at (second e))
					(setq ok :nil))
				(if (> (length out) (length nexts)) (setq ok :nil)))
			(and ok (= (length out) (length nexts)) out))
		;a ring's triangles by its ears, each going round as s0 says, :nil if
		;it will not cut; the ring, made for the one try, cut as it goes
		ears (lambda (left)
			(defq out (list) guard (* 2 (length left)))
			(while (and (> (length left) 3) (> guard 0))
				(setq guard (dec guard))
				(defq m (length left) k 0 found :nil)
				(while (and (not found) (< k m))
					(defq a (elem-get left (% (+ k m -1) m)) b (elem-get left k) c (elem-get left (% (inc k) m)))
					(when (and (> (* s0 (area2 a b c)) tiny)
							(notany (lambda (q) (and (/= q a) (/= q b) (/= q c)
									(>= (* s0 (area2 a b q)) +double_0) (>= (* s0 (area2 b c q)) +double_0)
									(>= (* s0 (area2 c a q)) +double_0)))
								left))
						(push out (list a b c))
						(setq left (erase left k (inc k)) found :t guard (* 2 (length left))))
					(setq k (inc k))))
			(cond
				((and (= (length left) 3) (> (* s0 (apply area2 left)) tiny)) (push out left))
				((setq out :nil)))
			out)
		;the triangle holding each place, if each held value of each under it
		;is within tol of its own, else :nil
		fits (lambda (places tris)
			(defq out (list))
			(and (every (lambda (p)
						(when (defq h (holding p tris))
							(bind '(a b c la lb lc) h)
							(push out (list a b c))
							(every (lambda (vs)
									(<= (abs (- (+ (* la (elem-get vs a)) (* lb (elem-get vs b)) (* lc (elem-get vs c))) (elem-get vs p))) tol))
								hs)))
					places)
				out)))
	(times (length verts) (push around (list)))
	(each (lambda ((a b c))
			(defq t (length tri_v))
			(push tri_v (list a b c)) (push covers (list))
			(push (elem-get around a) t) (push (elem-get around b) t) (push (elem-get around c) t)
			(if (= s0 +double_0) (setq s0 (if (> (area2 a b c) +double_0) +double_1 +double_-1))))
		tris)
	(times 2
		(times (length verts)
			(defq v (!))
			(unless (elem-get locked v)
				;its triangles, those gone dropped from its list
				(elem-set around v (defq ts (filter (# (elem-get tri_v %0)) (elem-get around v))))
				(when (and (nempty? ts) (defq poly (ring v ts)) (defq made (ears poly)))
					(defq places (list v))
					(each (lambda (t) (each (# (push places %0)) (elem-get covers t))) ts)
					(when (defq holders (fits places made))
						(each (# (elem-set tri_v %0 :nil)) ts)
						(defq news (list))
						(each (lambda ((a b c))
								(defq t (length tri_v))
								(push news t) (push tri_v (list a b c)) (push covers (list))
								(push (elem-get around a) t) (push (elem-get around b) t) (push (elem-get around c) t))
							made)
						;each place taken out under the triangle holding it
						(each (lambda (p (a b c))
								(some (lambda (t) (if (eql (elem-get tri_v t) (list a b c)) (push (elem-get covers t) p))) news))
							places holders)
						(elem-set locked v :t))))))
	(filter (# %0) tri_v))

;module
(export-symbols '(mesh-reduce))
(env-pop)
