;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Triangles of a polygon with holes.
;
; The points are two doubles, xs and ys, a point by its index. A ring is
; a nums of the indices of its points in turn, closed, its first not again
; at its end. An outer ring goes counter clockwise, x right and y up, a
; hole clockwise: (tri-rings) finds which outer each hole is in, bridges
; each hole into its outer, from the hole's rightmost point to a point of
; the outer it sees, as Eberly has it, so the two are one ring that goes
; out to the hole and back along the bridge, and cuts that ring into
; triangles by its ears. Each triangle is three indices of the points
; given, counter clockwise, so two rings that share an edge, the same two
; points, are cut to triangles that meet along it whole: no point is made.
;
; A ring that will not close to ears, its points in a line, crossing
; itself, is cut at the corner that turns the most still, so it always
; ends; what comes of a ring that crosses itself is triangles, not
; always the right ones. No function here calls itself.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")

;how far inside a hole the place is that says which ring it is in
(defq +tri_in (/ +double_1 (n2d 1024)))

;module
(env-push)

(defun tri-turn (xs ys a b c)
	; (tri-turn xs ys a b c) -> double
	;twice the area of the triangle of points a b c, more than 0 if it goes
	;counter clockwise
	(defq ax (elem-get xs a) ay (elem-get ys a))
	(- (* (- (elem-get xs b) ax) (- (elem-get ys c) ay))
		(* (- (elem-get ys b) ay) (- (elem-get xs c) ax))))

(defun tri-area (xs ys ring)
	; (tri-area xs ys ring) -> double
	;twice the area of a ring, more than 0 if it goes counter clockwise
	(defq n (length ring) sum +double_0)
	(each! (lambda (a)
			(defq b (elem-get ring (% (inc (!)) n)))
			(setq sum (+ sum (- (* (elem-get xs a) (elem-get ys b)) (* (elem-get xs b) (elem-get ys a))))))
		(list ring))
	sum)

(defun tri-same? (xs ys a b)
	; (tri-same? xs ys a b) -> :t | :nil
	;two indices of the one place
	(and (= (elem-get xs a) (elem-get xs b)) (= (elem-get ys a) (elem-get ys b))))

(defun tri-in? (xs ys p a b c)
	; (tri-in? xs ys p a b c) -> :t | :nil
	;is point p in the counter clockwise triangle a b c, or on its edge
	(and (>= (tri-turn xs ys a b p) +double_0) (>= (tri-turn xs ys b c p) +double_0)
		(>= (tri-turn xs ys c a p) +double_0)))

(defun tri-wedge? (xs ys a b c p)
	; (tri-wedge? xs ys a b c p) -> :t | :nil
	;is point p inside the corner at b of a counter clockwise ring, its
	;edges a to b and b to c: left of both if it turns left, of either if
	;it turns right
	(defq l1 (>= (tri-turn xs ys a b p) +double_0) l2 (>= (tri-turn xs ys b c p) +double_0))
	(if (>= (tri-turn xs ys a b c) +double_0) (and l1 l2) (or l1 l2)))

(defun tri-in-at? (tri x y)
	; (tri-in-at? (ax ay bx by cx cy) x y) -> :t | :nil
	;is a place in a counter clockwise triangle of places, or on its edge
	(bind '(ax ay bx by cx cy) tri)
	(and (>= (- (* (- bx ax) (- y ay)) (* (- by ay) (- x ax))) +double_0)
		(>= (- (* (- cx bx) (- y by)) (* (- cy by) (- x bx))) +double_0)
		(>= (- (* (- ax cx) (- y cy)) (* (- ay cy) (- x cx))) +double_0)))

(defun tri-holds? (xs ys ring x y)
	; (tri-holds? xs ys ring x y) -> :t | :nil
	;is a place inside a ring, by how many of its edges a line to the right
	;of it crosses
	(defq n (length ring) in :nil)
	(each! (lambda (a)
			(defq b (elem-get ring (% (inc (!)) n)) ay (elem-get ys a) by (elem-get ys b))
			(and (nql (> ay y) (> by y))
				(< x (+ (elem-get xs a) (/ (* (- (elem-get xs b) (elem-get xs a)) (- y ay)) (- by ay))))
				(setq in (not in))))
		(list ring))
	in)

(defun tri-right (xs ring)
	; (tri-right xs ring) -> num
	;where in a ring its rightmost point is
	(defq at 0)
	(each! (lambda (p) (if (> (elem-get xs p) (elem-get xs (elem-get ring at))) (setq at (!))))
		(list ring) 1)
	at)

(defun tri-bridge (xs ys outer hole)
	; (tri-bridge xs ys outer hole) -> nums
	;a hole joined to the ring it is in, as one ring: from the hole's
	;rightmost point m a line right meets the ring's nearest edge at i, the
	;point of that edge furthest right, p, is seen from m, unless a corner
	;of the ring that turns in is in the triangle m i p, then of those the
	;one nearest the line right; the ring goes to p, to m, round the hole,
	;back to m and to p again. The ring as it was if no edge is met
	(defq h (tri-right xs hole) m (elem-get hole h) mx (elem-get xs m) my (elem-get ys m)
		n (length outer) best :nil best_x +double_0 hn (length hole) touch :nil)
	;a hole touching the ring at a corner of both is joined there, no
	;bridge: where the corner is in the ring more than once, at the one
	;whose corner the hole's next point is inside
	(each! (lambda (v)
			(unless touch
				(defq after (elem-get hole (% (inc (!)) hn)) hv (!))
				(each! (lambda (c)
						(and (not touch) (tri-same? xs ys c v)
							(tri-wedge? xs ys (elem-get outer (% (+ (!) n -1) n)) c (elem-get outer (% (inc (!)) n)) after)
							(setq touch (list (!) hv))))
					(list outer))))
		(list hole))
	(when touch
		(bind '(at hv) touch)
		(setq h hv best :touch))
	;the nearest edge to the right that the line crosses
	(unless touch (each! (lambda (a)
			(defq b (elem-get outer (% (inc (!)) n)) ay (elem-get ys a) by (elem-get ys b))
			(when (and (<= (min ay by) my) (>= (max ay by) my) (/= ay by))
				;where it crosses, an end's own x where it is at the line's height,
				;so a corner met is met exactly
				(defq x (cond
					((= ay my) (elem-get xs a))
					((= by my) (elem-get xs b))
					((+ (elem-get xs a) (/ (* (- (elem-get xs b) (elem-get xs a)) (- my ay)) (- by ay))))))
				(and (>= x mx) (or (not best) (< x best_x)) (setq best (!) best_x x))))
		(list outer)))
	(cond
		((not best) outer)
		((eql best :touch)
			(cat (slice outer 0 (inc at)) (slice hole (inc h) hn) (slice hole 0 h) (slice outer at n)))
		(:t (defq a (elem-get outer best) b (elem-get outer (% (inc best) n))
				corner (cond
					;the line met a corner: that corner, seen, nothing in the way
					((and (= (elem-get ys a) my) (= (elem-get xs a) best_x)) best)
					((and (= (elem-get ys b) my) (= (elem-get xs b) best_x)) (% (inc best) n)))
				at (cond (corner) ((> (elem-get xs a) (elem-get xs b)) best) ((% (inc best) n)))
				p (elem-get outer at) px (elem-get xs p) py (elem-get ys p) near_turn :nil)
			;a corner that turns in inside the triangle m i p, i where the line
			;meets the edge, hides p: the one of those the line right turns
			;least to, then the nearest, is seen in its place
			(defq tri (if (< py my) (list mx my px py best_x my) (list mx my best_x my px py)))
			(each! (lambda (c)
					(when (and (not corner) (/= (!) at) (not (tri-same? xs ys c p)) (> (elem-get xs c) mx)
							(< (tri-turn xs ys (elem-get outer (% (+ (!) n -1) n)) c (elem-get outer (% (inc (!)) n))) +double_0)
							(tri-in-at? tri (elem-get xs c) (elem-get ys c)))
						(defq dx (- (elem-get xs c) mx) dy (abs (- (elem-get ys c) my))
							turn (if (> dx +double_0) (/ dy dx) (const (n2d 1000000000))))
						(when (or (not near_turn) (< turn near_turn))
							(setq near_turn turn at (!)))))
				(list outer))
			;p may be in the ring more than once, where an earlier bridge
			;left it and came back: the one whose corner m is inside
			(defq p (elem-get outer at))
			(each! (lambda (c)
					(and (tri-same? xs ys c p)
						(tri-wedge? xs ys (elem-get outer (% (+ (!) n -1) n)) c (elem-get outer (% (inc (!)) n)) m)
						(setq at (!))))
				(list outer))
			(cat (slice outer 0 (inc at)) (slice hole h (length hole)) (slice hole 0 (inc h)) (slice outer at n)))))

(defun tri-crossed? (xs ys ring a c)
	; (tri-crossed? xs ys ring a c) -> :t | :nil
	;does an edge of a ring cross the line from a to c, through it, not at
	;a place of a or c: where a ring touches itself, a corner in it twice,
	;a triangle may reach past the touch with no corner inside it
	(defq n (length ring))
	(some! (lambda (p)
			(defq q (elem-get ring (% (inc (!)) n)))
			(and (not (tri-same? xs ys p a)) (not (tri-same? xs ys p c))
				(not (tri-same? xs ys q a)) (not (tri-same? xs ys q c))
				(< (* (tri-turn xs ys a c p) (tri-turn xs ys a c q)) +double_0)
				(< (* (tri-turn xs ys p q a) (tri-turn xs ys p q c)) +double_0)))
		(list ring) :nil))

(defun tri-ears (xs ys ring out)
	; (tri-ears xs ys ring out) -> out
	;a ring, counter clockwise, cut into triangles by its ears, pushed to
	;out, three indices each: a corner that turns left with no other point
	;inside its triangle, but one at the same place as a corner of it, is
	;cut off; if none is, one in a line, then the one that turns the most
	(defq left (cat ring))
	(while (> (length left) 3)
		(defq m (length left) cut :nil k 0)
		(while (and (not cut) (< k m))
			(defq a (elem-get left (% (+ k m -1) m)) b (elem-get left k) c (elem-get left (% (inc k) m)))
			(when (> (tri-turn xs ys a b c) +double_0)
				(and (notany (lambda (p)
						(and (not (tri-same? xs ys p a)) (not (tri-same? xs ys p b)) (not (tri-same? xs ys p c))
							(tri-in? xs ys p a b c))) left)
					(not (tri-crossed? xs ys left a c))
					(setq cut k)))
			(setq k (inc k)))
		;none: a corner in a line, else the one that turns most left
		(unless cut
			(defq most :nil k 0)
			(while (< k m)
				(defq turn (tri-turn xs ys (elem-get left (% (+ k m -1) m)) (elem-get left k) (elem-get left (% (inc k) m))))
				(if (or (not most) (> turn most) (= turn +double_0)) (setq most turn cut k))
				(setq k (if (= turn +double_0) m (inc k)))))
		(defq a (elem-get left (% (+ cut m -1) m)) b (elem-get left cut) c (elem-get left (% (inc cut) m)))
		(if (> (tri-turn xs ys a b c) +double_0) (push out a b c))
		(setq left (erase left cut (inc cut))))
	(and (= (length left) 3) (> (tri-turn xs ys (first left) (second left) (third left)) +double_0)
		(push out (first left) (second left) (third left)))
	out)

(defun tri-inside (xs ys hole)
	; (tri-inside xs ys hole) -> (x y)
	;a place just inside a hole, clockwise: off the middle of its longest
	;edge to its right, never on the ring it is in, as a corner of it may be
	(defq n (length hole) best +double_0 at (list +double_0 +double_0))
	(each! (lambda (a)
			(defq b (elem-get hole (% (inc (!)) n)) ax (elem-get xs a) ay (elem-get ys a)
				dx (- (elem-get xs b) ax) dy (- (elem-get ys b) ay) len (sqrt (+ (* dx dx) (* dy dy))))
			(when (> len best)
				(setq best len at (list (+ ax (* dx +double_1/2) (* (/ dy len) +tri_in))
					(- (+ ay (* dy +double_1/2)) (* (/ dx len) +tri_in))))))
		(list hole))
	at)

(defun tri-rings (xs ys rings)
	; (tri-rings xs ys rings) -> nums
	;rings of points, outers counter clockwise and holes clockwise, cut
	;into triangles, three indices each: each hole bridged into the outer
	;it is in, the least such, those rightmost first, (tri-bridge), each
	;outer then cut by its ears, (tri-ears). A hole in no outer is left out
	(defq outers (list) holes (list) out (nums))
	(each (lambda (ring)
			(if (> (tri-area xs ys ring) +double_0) (push outers (list (cat ring) (tri-area xs ys ring)))
				(if (< (tri-area xs ys ring) +double_0) (push holes ring))))
		rings)
	;the holes rightmost first, each to the least outer it is in
	(sort holes (lambda (a b)
		(defq xa (elem-get xs (elem-get a (tri-right xs a))) xb (elem-get xs (elem-get b (tri-right xs b))))
		(cond ((> xa xb) -1) ((< xa xb) 1) (0))))
	(each (lambda (hole)
			(bind '(x y) (tri-inside xs ys hole))
			(defq home :nil)
			(each (lambda (outer)
					(and (tri-holds? xs ys (first outer) x y)
						(or (not home) (< (second outer) (second home)))
						(setq home outer)))
				outers)
			(if home (elem-set home 0 (tri-bridge xs ys (first home) hole))))
		holes)
	(each (lambda ((ring &ignore)) (tri-ears xs ys ring out)) outers)
	out)

;module
(export-symbols '(tri-turn tri-area tri-rings tri-ears tri-bridge tri-right))
(env-pop)
