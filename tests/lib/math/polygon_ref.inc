;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the natives of lib/math/polygon.inc in Lisp, what each is held to: the
; same calls, the same answers to the bit, (poly-hit-ref?) for (poly-hit)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/polygon.inc")

(defun poly-band-ref (edges active y0 y1 mode out)
	; (poly-band-ref edges active y0 y1 mode out) -> :nil | out
	;the pieces of the answer in a band, from the left, put in out, 6
	;numbers each: its left at the top and at the bottom, its right at
	;each, the number of its left edge and of its right.
	;
	;active is the edges that are in the band, the place of each in
	;edges. Those that end at its top are taken out of it, and it is put
	;in order across. With +poly_by_middle in the mode
	;that is by the middle of each, for a band none cross in. Without, it
	;is by the top, and if any two cross in the band nothing is made and
	;:nil comes back: the band is to be cut where they cross.
	;
	;This is the reference, in Lisp, and is not what is used: the native
	;(poly-band) below does the very same, and a test holds the two
	;together on every machine, a band at a time.
	(defq by_middle (/= 0 (logand mode +poly_by_middle)))
	;those that end at or above the top of the band are not in it, and go
	(defq stay (filter (# (> (elem-get edges (+ (* %0 +poly_edge_size) +poly_edge_yb)) y0)) active))
	(clear active)
	(each (# (push active %0)) stay)
	(defq n (length active) i 0)
	;where each is at the top and the bottom of the band, its ends as they are
	(each (lambda (e)
			(defq o (* e +poly_edge_size) yt (elem-get edges (+ o +poly_edge_yt)) yb (elem-get edges (+ o +poly_edge_yb))
				xt (elem-get edges (+ o +poly_edge_xt)) xb (elem-get edges (+ o +poly_edge_xb))
				x0 (cond ((= y0 yt) xt) ((= y0 yb) xb) (:t (+ xt (/ (* (- xb xt) (- y0 yt)) (- yb yt)))))
				x1 (cond ((= y1 yt) xt) ((= y1 yb) xb) (:t (+ xt (/ (* (- xb xt) (- y1 yt)) (- yb yt))))))
			(elem-set edges (+ o +poly_edge_x0) x0)
			(elem-set edges (+ o +poly_edge_x1) x1)
			(elem-set edges (+ o +poly_edge_key) (if by_middle (+ x0 x1) x0)))
		active)
	;in order, each put back past those that are after it. They were in
	;order in the band above, so few move, and not far
	(setq i 1)
	(while (< i n)
		(defq v (elem-get active i) kv (elem-get edges (+ (* v +poly_edge_size) +poly_edge_key))
			xv (elem-get edges (+ (* v +poly_edge_size) +poly_edge_x1)) j i more :t)
		(while (and more (> j 0))
			(defq u (elem-get active (dec j)) ku (elem-get edges (+ (* u +poly_edge_size) +poly_edge_key)))
			(cond
				((or (< ku kv) (and (= ku kv) (<= (elem-get edges (+ (* u +poly_edge_size) +poly_edge_x1)) xv)))
					(setq more :nil))
				(:t (elem-set active j u) (setq j (dec j)))))
		(elem-set active j v)
		(setq i (inc i)))
	;do any cross: is one further left at the bottom than one before it
	(defq cross :nil)
	(unless by_middle
		(defq top +min_long)
		(each (lambda (e)
				(defq x (elem-get edges (+ (* e +poly_edge_size) +poly_edge_x1)))
				(if (< x top) (setq cross :t) (setq top x)))
			active))
	(cond
		(cross :nil)
		(:t (clear out)
			(defq wa 0 wb 0 inside 0 px0 +min_long px1 +min_long
				gx0 0 gx1 0 gid -1 lx0 0 lx1 0 lid 0 op (logand mode +poly_op_mask))
			(each (lambda (e)
					;none is to the left of the one before it, at either end
					(defq o (* e +poly_edge_size) x0 (max (elem-get edges (+ o +poly_edge_x0)) px0)
						x1 (max (elem-get edges (+ o +poly_edge_x1)) px1))
					(setq px0 x0 px1 x1)
					(cond
						((and (>= gid 0) (<= (- x0 gx0) +poly_near) (<= (- x1 gx1) +poly_near))
							;one edge with the last
							(setq gid (min gid (elem-get edges (+ o +poly_edge_id)))))
						(:t (when (>= gid 0)
								;is what is wound round here in the answer
								(defq ia (if (= 0 (logand mode +poly_mode_a)) (logand wa 1) (if (= wa 0) 0 1))
									ib (if (= 0 (logand mode +poly_mode_b)) (logand wb 1) (if (= wb 0) 0 1))
									now (case op
										(+poly_op_union (logior ia ib))
										(+poly_op_intersect (logand ia ib))
										(+poly_op_difference (logand ia (logxor ib 1)))
										(:t (logxor ia ib))))
								(cond
									((= now inside))
									((= now 1) (setq lx0 gx0 lx1 gx1 lid gid inside 1))
									(:t (push out lx0 lx1 gx0 gx1 lid gid) (setq inside 0))))
							(setq gx0 x0 gx1 x1 gid (elem-get edges (+ o +poly_edge_id)))))
					(if (= (elem-get edges (+ o +poly_edge_set)) 0)
						(setq wa (+ wa (elem-get edges (+ o +poly_edge_wind))))
						(setq wb (+ wb (elem-get edges (+ o +poly_edge_wind))))))
				active)
			;after the last edge nothing is wound round, so a piece that is open ends at it
			(and (>= gid 0) (= inside 1) (push out lx0 lx1 gx0 gx1 lid gid))
			out)))

(defun poly-cuts-ref (edges active ya yb cuts)
	; (poly-cuts-ref edges active ya yb cuts) -> cuts
	;the ys within a band at which two of its edges cross, put on the end
	;of cuts. As (poly-band) left them: active in order across the top,
	;and each edge with where it is at the top and at the bottom.
	;The reference, as (poly-band-ref) is
	(defq n (length active) i 0)
	(while (< i (dec n))
		(defq o (* (elem-get active i) +poly_edge_size) x0 (elem-get edges (+ o +poly_edge_x0))
			x1 (elem-get edges (+ o +poly_edge_x1)) j (inc i))
		(while (< j n)
			(defq o (* (elem-get active j) +poly_edge_size) x3 (elem-get edges (+ o +poly_edge_x1)))
			(when (> x1 x3)
				;as far down the band as the gap at its top is of the
				;gap at its top and the gap, the other way, at its bottom
				(defq num (- (elem-get edges (+ o +poly_edge_x0)) x0) den (+ num (- x1 x3))
					y (+ ya (/ (* (- yb ya) num) den)))
				(if (< ya y yb) (push cuts y)))
			(setq j (inc j)))
		(setq i (inc i)))
	cuts)

(defun poly-lines-ref (out y0 y1 above below segs openl openr)
	; (poly-lines-ref out y0 y1 above below segs openl openr) -> below
	;the lines of the pieces of a band, as (poly-band) gave them, put on
	;segs, 5 numbers each, from x y to x y and the number of the edge it
	;is along, -1 for one that goes across: down the left of each piece,
	;up its right, and across at the top of the band where it or the band
	;above, above, u v u v ..., has a piece and the other has none.
	;
	;A side that goes on from where the same side of the same edge ended
	;in the band above is not a new line, that one is made longer: openl
	;and openr have, for each edge, where in segs its last left and its
	;last right are, -1 for none.
	;
	;below is made what is along the bottom, for the band below.
	;The reference, as (poly-band-ref) is
	(clear below)
	(defq k 0 n (length out))
	(while (< k n)
		(defq xl0 (elem-get out k) xl1 (elem-get out (+ k 1)) xr0 (elem-get out (+ k 2))
			xr1 (elem-get out (+ k 3)) idl (elem-get out (+ k 4)) idr (elem-get out (+ k 5))
			i (elem-get openl idl))
		(push below xl1 xr1)
		(cond
			((and (>= i 0) (= (elem-get segs (+ i 2)) xl0) (= (elem-get segs (+ i 3)) y0))
				(elem-set segs (+ i 2) xl1) (elem-set segs (+ i 3) y1))
			(:t (elem-set openl idl (length segs))
				(push segs xl0 y0 xl1 y1 idl)))
		(setq i (elem-get openr idr))
		(cond
			((and (>= i 0) (= (elem-get segs i) xr0) (= (elem-get segs (+ i 1)) y0))
				(elem-set segs i xr1) (elem-set segs (+ i 1) y1))
			(:t (elem-set openr idr (length segs))
				(push segs xr1 y1 xr0 y0 idr)))
		(setq k (+ k 6)))
	;across: the ends of what is above and of the tops of these, each in
	;order, taken the least first
	(defq pa 0 na (length above) pb 0 nb (/ n 3) ia :nil ib :nil px 0)
	(while (or (< pa na) (< pb nb))
		(defq xa (if (< pa na) (elem-get above pa) +max_long)
			xb (if (< pb nb) (elem-get out (+ (* (>>> pb 1) 6) (* (logand pb 1) 2))) +max_long)
			x (min xa xb))
		(when (> x px)
			(cond
				((and ia (not ib)) (push segs px y0 x y0 -1))
				((and ib (not ia)) (push segs x y0 px y0 -1))))
		(if (<= xa xb)
			(setq ia (not ia) pa (inc pa))
			(setq ib (not ib) pb (inc pb)))
		(setq px x))
	below)

(defun poly-rings-ref (segs)
	; (poly-rings-ref segs) -> ((x y ...) ...)
	;the lines, 5 numbers each, joined end to start into rings. Lines that
	;follow one another with the one number are one line
	(defq n (/ (length segs) 5) from (Fmap (max 31 n)) used (cap n (list)) out (list) s 0)
	(while (< s n)
		(defq key (+ (<< (elem-get segs (* s 5)) 32) (+ (elem-get segs (inc (* s 5))) 0x80000000)))
		(if (defq l (. from :find key)) (push l s) (. from :insert key (list s)))
		(push used 0)
		(setq s (inc s)))
	(setq s 0)
	(while (< s n)
		(when (= 0 (elem-get used s))
			(defq ring (list) ids (list) i s)
			(while i
				(elem-set used i 1)
				(defq o (* i 5) id (elem-get segs (+ o 4)))
				;a point, unless this goes on along the line before it
				(unless (and (nempty? ids) (= id (last ids)))
					(push ring (elem-get segs o) (elem-get segs (+ o 1)))
					(push ids id))
				(defq l (. from :find (+ (<< (elem-get segs (+ o 2)) 32) (+ (elem-get segs (+ o 3)) 0x80000000))))
				(setq i :nil)
				(while (and l (nempty? l) (not i))
					(defq j (pop l))
					(if (= 0 (elem-get used j)) (setq i j))))
			;and round to its start, the last may go on along the first
			(and (> (length ids) 1) (= (first ids) (last ids))
				(setq ring (slice ring 2 -1)))
			;a point that is on the line from the one before it to the one
			;after it is not a corner, two edges that lay along each other met there
			(defq m (length ring) tidy (list) k 0)
			(while (< k m)
				(defq ax (elem-get ring (% (+ k m -2) m)) ay (elem-get ring (% (+ k m -1) m))
					bx (elem-get ring k) by (elem-get ring (inc k))
					cx (elem-get ring (% (+ k 2) m)) cy (elem-get ring (% (+ k 3) m)))
				(unless (= 0 (- (* (- bx ax) (- cy ay)) (* (- by ay) (- cx ax)))) (push tidy bx by))
				(setq k (+ k 2)))
			(if (>= (length tidy) 6) (push out tidy)))
		(setq s (inc s)))
	out)

(defun poly-scan-ref (edges ys openl openr mode segs)
	; (poly-scan-ref edges ys openl openr mode segs) -> segs
	;every band, from the top to the bottom, its lines put on segs
	(defq above (nums) below (nums) out (nums) cuts (nums))
	(defq next 0 n (length openl) active (nums) yi 0 swap :nil)
	(while (< yi (dec (length ys)))
		(defq ya (elem-get ys yi) yb (elem-get ys (inc yi)))
		;those that begin here come, those that end here (poly-band) takes out
		(while (and (< next n) (= (elem-get edges (+ (* next +poly_edge_size) +poly_edge_yt)) ya))
			(push active next)
			(setq next (inc next)))
		(cond
			((poly-band edges active ya yb mode out)
				;none cross in it
				(poly-lines out ya yb above below segs openl openr)
				(setq swap above above below below swap))
			(:t ;some do, and it is cut where they do
				(clear cuts)
				(push cuts ya yb)
				(poly-cuts edges active ya yb cuts)
				(defq at (usort (map (# %0) cuts) (const -)) ci 0)
				(while (< ci (dec (length at)))
					(defq y0 (elem-get at ci) y1 (elem-get at (inc ci)))
					(poly-band edges active y0 y1 (+ mode +poly_by_middle) out)
					(poly-lines out y0 y1 above below segs openl openr)
					(setq swap above above below below swap ci (inc ci)))))
		(setq yi (inc yi)))
	;and across the bottom of the last
	(when (nempty? ys)
		(clear out)
		(poly-lines out (last ys) (last ys) above below segs openl openr))
	segs)

(defun poly-edges-in (raw x0 y0 x1 y1)
	; (poly-edges-in raw x0 y0 x1 y1) -> nums
	;the edges of raw paths that have any part in a box, or on it, 4
	;numbers each, where one starts and where it ends
	(defq out (nums))
	(each (lambda (p)
			(defq n (length p) ax (elem-get p (- n 2)) ay (elem-get p (- n 1)) i 0)
			(while (< i n)
				(defq bx (elem-get p i) by (elem-get p (inc i)))
				(unless (or (< (max ax bx) x0) (> (min ax bx) x1) (< (max ay by) y0) (> (min ay by) y1))
					(push out ax ay bx by))
				(setq ax bx ay by i (+ i 2))))
		raw)
	out)

(defun poly-hit-ref? (a b &optional mode_a mode_b)
	; (poly-hit-ref? a b [mode_a mode_b]) -> :t | :nil
	;do two sets of polygons touch: have they any point that is of both,
	;an edge or a corner that only meets the other counts. a and b are
	;lists of paths, of any shape, with holes, as (poly-op) takes them,
	;and a mode is the winding rule a set is filled by, as there.
	;
	;It is told the cheap way first. Their boxes are apart and they do
	;not. Then an edge of the one meets an edge of the other, and only the
	;edges that are in the box both boxes share are looked at, in whole
	;numbers, so it is exact.
	;If none do, no line of either is on a line of the other, and each
	;path is all in the other set or all out of it: one point of it says.
	;
	;This is the reference, in Lisp, and is not what is used: the native
	;(poly-hit?) below tells the same, and a test holds the two together
	(setd mode_a 0 mode_b 0)
	(defq a (filter (# (>= (length %0) 6)) a) b (filter (# (>= (length %0) 6)) b) hit :nil)
	(when (and (nempty? a) (nempty? b))
		(defq ra (poly-raw a) rb (poly-raw b)
			box (lambda (raw)
				(defq x0 (first (first raw)) y0 (second (first raw)) x1 x0 y1 y0)
				(each (lambda (p)
						(defq i 0 n (length p))
						(while (< i n)
							(defq x (elem-get p i) y (elem-get p (inc i)))
							(setq x0 (min x0 x) x1 (max x1 x) y0 (min y0 y) y1 (max y1 y) i (+ i 2))))
					raw)
				(list x0 y0 x1 y1)))
		(bind '(ax0 ay0 ax1 ay1) (box ra))
		(bind '(bx0 by0 bx1 by1) (box rb))
		;the box that is in both
		(defq x0 (max ax0 bx0) y0 (max ay0 by0) x1 (min ax1 bx1) y1 (min ay1 by1))
		(when (and (<= x0 x1) (<= y0 y1))
			(defq ea (poly-edges-in ra x0 y0 x1 y1) eb (poly-edges-in rb x0 y0 x1 y1)
				na (length ea) nb (length eb) i 0)
			(while (and (not hit) (< i na))
				(defq px (elem-get ea i) py (elem-get ea (+ i 1)) qx (elem-get ea (+ i 2)) qy (elem-get ea (+ i 3))
					lx (min px qx) hx (max px qx) ly (min py qy) hy (max py qy)
					dx (- qx px) dy (- qy py) j 0)
				(while (and (not hit) (< j nb))
					(defq rx (elem-get eb j) ry (elem-get eb (+ j 1)) sx (elem-get eb (+ j 2)) sy (elem-get eb (+ j 3)))
					(unless (or (< (max rx sx) lx) (> (min rx sx) hx) (< (max ry sy) ly) (> (min ry sy) hy))
						;which side of each line the ends of the other are. The
						;boxes of the two meet, so two ends that are on a line,
						;or either side of it, both ways, is the two meeting
						(defq d1 (- (* dx (- ry py)) (* dy (- rx px))) d2 (- (* dx (- sy py)) (* dy (- sx px)))
							ex (- sx rx) ey (- sy ry)
							d3 (- (* ex (- py ry)) (* ey (- px rx))) d4 (- (* ex (- qy ry)) (* ey (- qx rx))))
						(and (or (<= d1 0 d2) (<= d2 0 d1)) (or (<= d3 0 d4) (<= d4 0 d3))
							(setq hit :t)))
					(setq j (+ j 4)))
				(setq i (+ i 4)))
			;no edge meets an edge. Is a path of the one in the other
			(unless hit
				(setq hit (or
						(some (# (vec-point-in-polygon (slice %0 0 2) b mode_b)) a)
						(some (# (vec-point-in-polygon (slice %0 0 2) a mode_a)) b)))
				(if hit (setq hit :t)))))
	hit)
