;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A sweep: a closed section run along a path, lib/mesh/path.inc, from one
; sample to another, its ends capped, a closed solid of lib/mesh/solid.inc.
;
; A section is a closed polygon across the path, its points (d drop kind),
; d across to the left of the path's middle and drop under it, in turn
; counter clockwise with d and up as x and y, as it is seen looking back
; along the path, kind what its
; edge to the next is of. It is asked for at each sample, so it may change
; along the way, the same number of points at each: a barrier rising at
; its ends, a girder less deep at a bridge's ends. Each edge of it is a
; face from sample to sample, its normal its own, so its corners are sharp;
; each end is the section, a cap, (sweep-cap), cut into triangles by its
; ears, so any simple polygon caps, convex or not.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./path.inc")
(import "./solid.inc")

;module
(env-push)

;the least twice the area, square metres, of a section or a triangle of
;one that is not flat
(defq +sweep_flat (/ +double_1 (n2d 1000000)))

(defun sweep-area (pts)
	; (sweep-area pts) -> double
	;twice the area of a section, more than 0 if it goes counter clockwise,
	;d to the left and up
	(defq a +double_0 n (length pts))
	(each (lambda ((d0 y0 &ignore))
			(bind '(d1 y1 &ignore) (elem-get pts (% (inc (!)) n)))
			(setq a (+ a (- (* d1 (neg y0)) (* d0 (neg y1))))))
		pts)
	(neg a))

(defun sweep-turn (pts a b c)
	; (sweep-turn pts a b c) -> double
	;twice the area of the triangle of points a b c of a section, more than
	;0 if they go counter clockwise, d to the left and up
	(bind '(ax ay &ignore) (elem-get pts a))
	(bind '(bx by &ignore) (elem-get pts b))
	(bind '(cx cy &ignore) (elem-get pts c))
	(- (* (- bx ax) (- ay cy)) (* (- ay by) (- cx ax))))

(defun sweep-inside? (pts p a b c)
	; (sweep-inside? pts p a b c) -> :t | :nil
	;is point p of a section in the triangle a b c of it, or on its edge
	(and (>= (sweep-turn pts a b p) +double_0) (>= (sweep-turn pts b c p) +double_0)
		(>= (sweep-turn pts c a p) +double_0)))

(defun sweep-ears (pts)
	; (sweep-ears pts) -> (((d drop kind) ...) ...)
	;a simple polygon of points (d drop kind), counter clockwise as
	;(sweep-area) has it, cut into triangles of its points by its ears, each
	;of three in turn round it, so each counter clockwise, or flat where its
	;points lie in a line, to +sweep_flat, or are the same: those last, so
	;every point is a corner and the triangles meet each edge of it whole
	(defq left (list) out (list) guard (* 2 (length pts)))
	(times (length pts) (push left (!)))
	(while (and (> (length left) 3) (> guard 0))
		(setq guard (dec guard))
		(defq m (length left) found :nil)
		(each (lambda (flat)
				(defq k 0)
				(while (and (not found) (< k m))
					(defq a (elem-get left (% (+ k m -1) m)) b (elem-get left k) c (elem-get left (% (inc k) m))
						turn (sweep-turn pts a b c))
					(when (if flat (<= (abs turn) +sweep_flat)
							(and (> turn +sweep_flat)
								(notany (# (and (/= %0 a) (/= %0 b) (/= %0 c) (sweep-inside? pts %0 a b c))) left)))
						(push out (list a b c))
						(setq left (erase left k (inc k)) found :t guard (* 2 (length left))))
					(setq k (inc k))))
			'(:nil :t)))
	(if (= (length left) 3) (push out left))
	(map (lambda (tri) (map (# (elem-get pts %0)) tri)) out))

(defun sweep-at (spine k t d drop)
	; (sweep-at spine k t d drop) -> doubles
	;the place d across and drop under the path t of the way from sample k
	;to the next, (path-at) at each, the straight between
	(defq p (first (path-at spine k d drop)))
	(if (= t +double_0) p (vec-lerp p (first (path-at spine (inc k) d drop)) t)))

(defun sweep-section (section k t)
	; (sweep-section section k t) -> ((d drop kind [from to]) ...)
	;the section t of the way from sample k to the next, each point the
	;straight between its two, of the kind it is at k, and its across from
	;and to if it has them; caller, of (sweep-along), its caller's scope
	(defq a (callback section caller k) after (+ k 1))
	(if (= t +double_0) a
		(map (lambda (p q)
				(defq mix (lambda (j) (+ (elem-get p j) (* t (- (elem-get q j) (elem-get p j))))))
				(if (> (length p) 3)
					(list (mix 0) (mix 1) (third p) (mix 3) (mix 4))
					(list (mix 0) (mix 1) (third p))))
			a (callback section caller after))))

(defun sweep-cap (s spine k t pts way attrs along)
	; (sweep-cap s spine k t pts way attrs along)
	;the section pts t of the way from sample k to the next as a face of the
	;solid s, facing way, 1 on along the path, -1 back: its triangles of its
	;ears as it lies, banked, (sweep-ears), each counter clockwise there,
	;all turned the one way, as a turn that way faces there, left across up
	;of the path's frame, each place the very sum the sides' is, all of the
	;kind of the section's first point; a section of no area, the sides
	;meeting in a line, none
	(defq f (if (< t +double_1/2) k (inc k)) out (nums-scale (path-way spine f) (n2d way))
		left (path-out spine f 1) up (second (path-at spine f +double_0 +double_0))
		lu (vec-cross-3d left up)
		ccw_out (> (nums-dot lu out) +double_0)
		lift (lambda (d) (+ (path-lift spine k d) (* t (- (path-lift spine (inc k) d) (path-lift spine k d)))))
		banked (map (lambda ((d drop kind &ignore)) (list d (- drop (lift d)) kind drop)) pts))
	(when (> (sweep-area banked) +sweep_flat)
		(each (lambda (tri)
				(unless ccw_out (setq tri (list (first tri) (third tri) (second tri))))
				(defq kind (third (first pts)))
				(each (lambda (p) (defq d (first p))
						(solid-put s (sweep-at spine k t d (elem-get p 3)) out (callback attrs caller along d kind)))
					tri))
			(sweep-ears banked))))

(defun sweep-ring (spine k t section)
	; (sweep-ring spine k t section) -> (left up (place ...))
	;the path's way across and its up at the sample nearest, and where each
	;point of the section is t of the way from sample k to the next, the
	;first again after the last: worked out the once for all the faces that
	;meet there
	(defq f (if (< t +double_1/2) k (inc k)) places (map (lambda ((d drop &ignore)) (sweep-at spine k t d drop)) section))
	(list (path-out spine f 1) (second (path-at spine f +double_0 +double_0)) (push places (first places))))

(defun sweep-along (s spine i0 i1 section attrs &optional open t0 t1)
	; (sweep-along s spine i0 i1 section attrs [open t0 t1])
	;the section run along the path from sample i0 to i1 into the solid s:
	;(section i) -> ((d drop kind [from to]) ...), from and to what the edge
	;from the point to the next is drawn with across at each end, else its
	;d at each, the same number of points at every
	;sample, counter clockwise looking back along; (attrs along d kind) ->
	;doubles, what else a vertex is drawn with, along how far along the
	;path; open :nil, the default, both ends capped, :t neither, or a list
	;of two, each end :t open, as a ring all the way round is; t0 how far
	;into its first segment it starts, and t1 how far into its last it ends,
	;0 and 1 the default, so it may start and end between samples, there
	;the section and the places the straight between the samples'. Both
	;functions run in the caller's scope, never this one's, so no name
	;here hides one of theirs, (callback)
	(defq caller (penv) open (cond ((list? open) open) (open '(:t :t)) ('(:nil :nil)))
		t0 (ifn t0 +double_0) t1 (ifn t1 +double_1)
		stations (list (list i0 t0)))
	(each! (lambda () (push stations (list (!) +double_0))) '() (inc i0) i1)
	(push stations (if (>= t1 +double_1) (list i1 +double_0) (list (dec i1) t1)))
	(bind '(k t) (first stations))
	(defq prev (sweep-section section k t) at (list k t) along0 (path-along spine k t) ring0 (sweep-ring spine k t prev))
	(if (< (sweep-area prev) +double_0) (throw "sweep: a section must go counter clockwise" prev))
	(unless (first open) (sweep-cap s spine k t prev -1 attrs (path-along spine k t)))
	(each! (lambda ((k1 t1))
			(defq next (sweep-section section k1 t1) along1 (path-along spine k1 t1) ring1 (sweep-ring spine k1 t1 next) m (length prev))
			(bind '(left0 up0 places0) ring0)
			(bind '(left1 up1 places1) ring1)
			(each (lambda ((d0 y0 kind &ignore))
					(defq j (!) p (elem-get prev j) q (elem-get next j)
						;what the edge is drawn with across at its start and its end
						ap (if (> (length p) 3) (elem-get p 3) d0) bp (if (> (length p) 3) (elem-get p 4))
						aq (if (> (length q) 3) (elem-get q 3)) bq (if (> (length q) 3) (elem-get q 4)))
					(bind '(d1 y1 &ignore) (elem-get prev (% (inc j) m)))
					(bind '(e0 z0 &ignore) (elem-get next j))
					(bind '(e1 z1 &ignore) (elem-get next (% (inc j) m)))
					;the d of each corner, where it is not said
					(setq bp (ifn bp d1) aq (ifn aq e0) bq (ifn bq e1))
					;the edge's way out of the section, across and up, made a way in
					;the world at each end of the path's frame there
					(defq ex (- d1 d0) ey (- y0 y1) len (sqrt (+ (* ex ex) (* ey ey))))
					;of no length here, its way out of the other end's
					(when (= len +double_0)
						(setq ex (- e1 e0) ey (- z0 z1) len (sqrt (+ (* ex ex) (* ey ey)))))
					(when (> len +double_0)
						(defq nd (/ ey len) nu (neg (/ ex len))
							n0 (vec-norm (nums-add (nums-scale left0 nd) (nums-scale up0 nu)))
							n1 (vec-norm (nums-add (nums-scale left1 nd) (nums-scale up1 nu))))
						(solid-face s (elem-get places0 j) (elem-get places0 (inc j)) (elem-get places1 (inc j)) (elem-get places1 j) n0 n1
							(callback attrs caller along0 ap kind) (callback attrs caller along0 bp kind)
							(callback attrs caller along1 bq kind) (callback attrs caller along1 aq kind))))
				prev)
			(setq prev next at (list k1 t1) along0 along1 ring0 ring1))
		(list stations) 1 -1)
	(bind '(k t) at)
	(unless (second open) (sweep-cap s spine k t prev 1 attrs (path-along spine k t))))

;module
(export-symbols '(sweep-along sweep-area sweep-ears sweep-cap sweep-turn sweep-inside? sweep-at sweep-section))
(env-pop)
