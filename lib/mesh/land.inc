;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Land: a surface, one height for each place of a grid, made a mesh, a
; chunk of it at a time, at a level of detail.
;
; A chunk's heights with a place more all round, and the normal of the
; slope at each, (land-normals); its mesh, two triangles a cell, each
; place too what the chunk a level coarser has there, so the two morph
; one into the other, a skirt hung under each edge so chunks of other
; levels meet with no crack, and the cells a face crosses cut along it,
; a step the face hides, each side its own height, (land-mesh). A
; vertex is its place, 1, its normal, what else the caller has at the
; place, then the height and normal of the level up. Its heights are
; fitted to bounds, (land-fit), the ground held up to a floor or down to
; a ceiling, soft for slopes and hard for what must be, its creases eased.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/vector.inc")
(import "././math/curve.inc")
(import "./reduce.inc")
(import "./solid.inc")

;a face the land is cut along, (land-mesh): its middle, the way behind it,
;how far across it cuts, and what stands along it, :nil or its heights
(enums +land_face 0
	(enum x z wx wz near edges))
;a cell cut by a face: the vertices of its corners, how far each is past
;the cut, the face's way and middle, which cell, what stands along the
;face, and the face
(enums +land_cut 0
	(enum ps ss wx wz fx fz ci cj edges face))
;a place's height and its normal, (land-normals); a vertex of the land is
;a +solid_vert, its extras, then one of these, as the level up has it
(enums +land_up 0
	(enum y nx ny nz))

;each height fitted to its bounds, in VP, lib/mesh/lisp.vp
(ffi (path-to-absolute "./land_fit") land-fit)
;a grid's seeds spread, in VP, lib/mesh/lisp.vp, (land-spread)
(ffi (path-to-absolute "./land_spread") land-spread-grid)
; (land-fit hs los his hlo hhi floors soft share) -> :nil
;each height of hs fitted to its bounds, each a doubles of a height a
;place, none +land_no_lo or +land_no_hi: held up to its soft floor, los,
;a bank's, and down to its soft ceiling, his, a cutting's, that crease
;eased over a shoulder k, the land lower by the square of how far it is
;into it over 4 k, so never higher than either and no crease where they
;cross, k soft at most and no more than share
;of how far the two are apart, only ever lowering the land, and not where
;a hard bound or a floor of floors is, so no land is eased up into what is
;there; then between its hard bounds, hlo and hhi, the ceiling last so
;nothing is buried; los and his then all of them

;module
(env-push)

;further than any land, so the least and most of a chunk's heights start
;past them; a bound that is none, under and over any land
(defq +land_far (n2d 1000000000)
	;a step of a cut less than this, a centimetre, is welded, the one point
	+land_weld (/ +double_1 (n2d 100)) +land_no_lo (n2d -1000000) +land_no_hi (n2d 1000000)
	;each number of a +land_up
	+land_ups `'(,+land_up_y ,+land_up_nx ,+land_up_ny ,+land_up_nz))

(defun land-slabs (x0 z0 cell v line_xs line_zs line_txs line_tzs line_ks line_step line_spread line_inside reach_at start visit)
	; (land-slabs x0 z0 cell v line_xs line_zs line_txs line_tzs line_ks line_step line_spread line_inside reach_at start visit)
	;each sample of a closed line, line_xs line_zs, its ways line_txs
	;line_tzs and sharpness line_ks, line_step apart, whose slab, (reach_at
	;i) across, may reach a grid of v by v
	;places, the first at x0 z0, cell apart: (start i) -> ctx of it, then
	;(visit ctx i q a d ad dx dz) for each place q of the grid in its slab,
	;a along and d across to the left of it, ad how far across, dx dz how
	;far from it. A slab is so
	;long along as spread steps and as many more a metre across as it bends,
	;fanned
	;by how sharp it bends, the smoothed sharpness or the turn from the way
	;before to the way after, whichever is sharper, so the slabs of a tight
	;bend meet on its outside, and on its inside reaches no further past
	;its middle than inside, so none crosses the bend's own middle
	(defq line_n (length line_xs) grid_far (* cell (n2d (dec v))) grid_last (dec v))
	(times line_n
		(defq i (!) lx (elem-get line_xs i) lz (elem-get line_zs i) lreach (reach_at i))
		(when (and (> lx (- x0 lreach)) (< lx (+ x0 grid_far lreach)) (> lz (- z0 lreach)) (< lz (+ z0 grid_far lreach)))
			;a node's tasks take turns: the music's player may be on this one
			(task-slice)
			(defq ltx (elem-get line_txs i) ltz (elem-get line_tzs i) lnx (neg ltz) lnz ltx lk (elem-get line_ks i)
				la (% (+ i line_n -1) line_n) lb (% (inc i) line_n)
				lak (max (abs lk) (abs (/ (- (* (elem-get line_txs la) (elem-get line_tzs lb)) (* (elem-get line_tzs la) (elem-get line_txs lb)))
					(* +double_2 line_step))))
				ctx (start i)
				;the places of the grid its slab may hold
				lrx (+ (* (abs lnx) lreach) line_step) lrz (+ (* (abs lnz) lreach) line_step)
				gi0 (max 0 (n2i (floor (/ (- lx lrx x0) cell)))) gi1 (min grid_last (n2i (ceil (/ (+ (- lx x0) lrx) cell))))
				gj0 (max 0 (n2i (floor (/ (- lz lrz z0) cell)))) gj1 (min grid_last (n2i (ceil (/ (+ (- lz z0) lrz) cell)))))
			;none if its slab is all off the grid, (each!) would go back from
			;past its edge
			(and (<= gi0 gi1) (<= gj0 gj1) (each! (lambda ()
					(defq j (!) dz (- (+ z0 (* (n2d j) cell)) lz))
					(each! (lambda ()
							(defq dx (- (+ x0 (* (n2d (!)) cell)) lx)
								a (+ (* dx ltx) (* dz ltz)) d (+ (* dx lnx) (* dz lnz)) ad (abs d))
							(and (<= ad lreach) (<= (abs a) (* line_step (+ line_spread (* lak ad))))
								(or (<= (* d lk) +double_0) (< (* ad lak) line_inside))
								(visit ctx i (+ (* j v) (!)) a d ad dx dz)))
						'() gi0 (inc gi1)))
				'() gj0 (inc gj1))))))

(defun land-spread (vals w cell slope up)
	; (land-spread vals w cell slope up)
	;a grid of w by w values, cell apart, those set its seeds and the rest
	;none, +land_no_hi, or with up +land_no_lo: each place given the lowest
	;of every seed's value and slope a metre the way from it, or with up the
	;highest less it, so nowhere is it steeper than slope, and the land of
	;two lines meets with no step. Each pass carries the seed that is best
	;for each place on to its neighbours, the way from it the true distance,
	;corners and all; down and back, twice, in VP. In place
	(land-spread-grid vals (cat vals) (fill (nums) (* w w) 0) w (* (if up (neg slope) slope) cell) up))

(defun land-edge (edges across)
	; (land-edge edges across) -> :nil | height
	;the height of what stands along a face across from its middle, edges
	;((across height) ...) each side, to the left first, :nil if nothing
	;does there, (land-mesh)
	(when edges
		(defq tops (elem-get edges (if (> across +double_0) 0 1)) l (abs across))
		(when (and (> (length tops) 1) (<= (first (first tops)) l (first (last tops))))
			(defq k (some (lambda ((at &ignore)) (if (> at l) (!))) tops))
			(cond ((not k) (second (last tops)))
				((bind '(l0 t0) (elem-get tops (dec k)))
					(bind '(l1 t1) (elem-get tops k))
					(+ t0 (* (- t1 t0) (/ (- l l0) (- l1 l0)))))))))

(defun land-crop (a w m v)
	; (land-crop a w m v) -> doubles
	;the v by v grid of the w by w grid a, m places in each way
	(defq out (doubles))
	(times v (defq j (+ (!) m))
		(each! (lambda (x) (push out x)) (list a) (+ (* j w) m) (+ (* j w) m v)))
	out)

(defun land-normals (hs v cell)
	; (land-normals hs v cell) -> doubles
	;of a grid with a place more all round, each inner place's height and
	;its normal of the slope across it, a +land_up each, row by row
	(defq out (doubles) two (* +double_2 cell))
	(each! (lambda ()
			(defq j (!))
			(each! (lambda ()
					(defq q (+ (* j v) (!)) sx (- (elem-get hs (dec q)) (elem-get hs (inc q)))
						sz (- (elem-get hs (- q v)) (elem-get hs (+ q v))) s (recip (sqrt (+ (* sx sx) (* two two) (* sz sz)))))
					(push out (elem-get hs q) (* sx s) (* two s) (* sz s)))
				'() 1 (dec v)))
		'() 1 (dec v))
	out)

(defun land-mesh (fine rim coarse x0 z0 cell cells extras floors faces face_near side_reach eps skirt flat)
	; (land-mesh fine rim coarse x0 z0 cell cells extras floors faces face_near side_reach eps skirt flat) -> (verts lo hi)
	;the mesh of a chunk of cells by cells, cell apart, its first place at
	;x0 z0: fine its heights and normals with a place more all round,
	;(land-normals), rim the heights of the grid fine is of, a place more
	;all round, coarse those of the level up, a cell twice as big,
	;or :nil for the top level, its own; extras the doubles of what else a
	;vertex has at each place of fine's grid, floors how high a skirt may
	;hang down to; faces each (x z wx wz near edges) a face it is cut along
	;within near of its middle across it, face_near the most of them, eps
	;behind it, edges :nil or the heights of what stands along it each side,
	;((across height) ...) out from its middle, to the left of its way and to
	;the right, the land behind it meeting them, a wall of the land closing
	;its step but
	;within side_reach of the face along it, its mouth, open, the heights
	;where it crosses a cell's side its corners' on each side, along the
	;cut between them;
	;skirt how far a skirt hangs; flat how far from its height, and the
	;level coarser's, a place may be left by the cells not cut being made of
	;fewer triangles, (mesh-reduce), 0 for none.
	;Its
	;vertices, and the least and most of its heights, fine and coarse
	(defq up (if coarse :t :nil) half (/ cells 2) cw (inc half) size (* (n2d cells) cell)
		none (fill (doubles) (length extras) +double_0))
	;the mesh: two triangles a cell, then the skirts. Each place's vertex
	;made the once, its height, its normal, its gravel and verge, and the
	;height and normal up, and one under it for a skirt at the edges, not
	;under a tunnel's roof, nor hung into its tube; then the triangles'
	;corners joined in one, (cat)
	(defq w (inc cells) edge_i cells lo +land_far hi (neg +land_far)
		verts (list) skirts (list))
	(times w (defq j (!))
		(times w (defq i (!) q (* +land_up_size (+ (* j w) i)) g (+ (* (inc j) (+ cells 3)) (inc i)))
			(bind '(cy cnx cny cnz) (if up
				(progn (defq a (* +land_up_size (+ (* (>> j 1) cw) (>> i 1))) b (* +land_up_size (+ (* (+ (>> j 1) (logand j 1)) cw) (+ (>> i 1) (logand i 1)))))
					(map (# (* +double_1/2 (+ (elem-get coarse (+ a %0)) (elem-get coarse (+ b %0))))) +land_ups))
				(map (# (elem-get fine (+ q %0))) +land_ups)))
			(defq x (+ x0 (* (n2d i) cell)) z (+ z0 (* (n2d j) cell)) y (elem-get fine (+ q +land_up_y))
				nx (elem-get fine (+ q +land_up_nx)) ny (elem-get fine (+ q +land_up_ny)) nz (elem-get fine (+ q +land_up_nz))
				more (apply (const doubles) (map (# (elem-get %0 g)) extras)))
			(push verts (cat (doubles x y z +double_1 nx ny nz) more (doubles cy cnx cny cnz)))
			(push skirts (if (or (= i 0) (= j 0) (= i edge_i) (= j edge_i))
				(cat (doubles x (max (- y skirt) (defq foot (elem-get floors g))) z +double_1 nx ny nz) more
					(doubles (max (- cy skirt) foot) cnx cny cnz))))))
	(defq corners (list) put (lambda (i j) (push corners (elem-get verts (+ (* j w) i))))
		;where in a vertex the height and normal up are
		ce (+ +solid_vert_size (length extras)))
	;a cell a face crosses is cut along it, eps behind it, its front's land
	;and its back's, the step between closed by a wall of the land; the
	;heights where the cut crosses the cell's sides each its corner's on
	;that side, so every height of the mesh is of the one grid
	(defq faces (filter (lambda ((fx fz &ignore))
				(and (< (- x0 face_near) fx (+ x0 size face_near)) (< (- z0 face_near) fz (+ z0 size face_near))))
			faces)
		cut-s (lambda (i j wx wz fx fz)
			;how far place i j is past the cut, behind it plus
			(- (+ (* (- (+ x0 (* (n2d i) cell)) fx) wx) (* (- (+ z0 (* (n2d j) cell)) fz) wz)) eps))
		cut-l (lambda (i j wx wz fx fz)
			;how far place i j is across the face from its middle
			(- (* (- (+ z0 (* (n2d j) cell)) fz) wx) (* (- (+ x0 (* (n2d i) cell)) fx) wz)))
		;a place within +land_weld of the cut is on it, so no point of the cut
		;is a hair from a place of the grid
		weld-s (lambda (d) (if (< (abs d) +land_weld) +double_0 d))
		cell-ss (lambda (i j wx wz fx fz)
			(map (lambda ((u v)) (weld-s (cut-s (+ i u) (+ j v) wx wz fx fz))) '((0 0) (0 1) (1 1) (1 0))))
		cell-hit? (lambda (i j (fx fz wx wz near &ignore))
			;is cell i j cut by the face: a place of it on the cut, or one each
			;side of it, near enough across, wherever the cell is
			(defq ss (cell-ss i j wx wz fx fz)
				ls (map (lambda ((u v)) (abs (cut-l (+ i u) (+ j v) wx wz fx fz))) '((0 0) (0 1) (1 1) (1 0))))
			(and (< (reduce (const min) ls (first ls)) near)
				(or (find +double_0 ss)
					(and (< (reduce (const min) ss (first ss)) +double_0) (> (reduce (const max) ss (first ss)) +double_0)))))
		cut-cell (lambda (i j)
			;the face that cuts cell i j, if one does, its corners and their
			;places along it, those on the cut 0
			(defq hit :nil)
			(each (lambda (f)
					(and (not hit) (cell-hit? i j f)
						(bind '(fx fz wx wz near edges) f)
						(setq hit (list (map (lambda ((a b)) (elem-get verts (+ (* (+ j b) w) i a))) '((0 0) (0 1) (1 1) (1 0)))
							(cell-ss i j wx wz fx fz) wx wz fx fz i j edges f))))
				faces)
			hit)
		rim-at (lambda (i j) (elem-get rim (+ (* (+ j 1) (+ cells 3)) i 1)))
		cut-smooth (lambda (around way wx wz fx fz lm)
			;the height on the side way of the cut, -1 its front, 1 its back,
			;lm across the face, of the cells around: along the cut between
			;that side's places next to it, each that side's next to a place
			;over the cut or on it, and each on it that is of that side, so
			;the edge of the land along the cut is no staircase, the same
			;whichever cell asks, rim past the chunk's edge
			(defq pts (list) seen (list))
			(each (lambda ((ci cj))
					(defq cs (map (lambda ((u v)) (list (+ ci u) (+ cj v))) '((0 0) (0 1) (1 1) (1 0)))
						raws (map (lambda ((i j)) (cut-s i j wx wz fx fz)) cs) ss (map weld-s raws))
					(each (lambda ((i j) raw sq)
							(defq k (!) way_d (n2d way))
							(when (if (= sq +double_0)
									(= (if (> raw +double_0) 1 -1) way)
									(and (> (* way_d sq) +double_0)
										(or (<= (* way_d (elem-get ss (% (inc k) 4))) +double_0)
											(<= (* way_d (elem-get ss (% (+ k 3) 4))) +double_0))))
								(unless (find (defq key (+ (* (+ j 2) 100000) i 2)) seen)
									(push seen key)
									(push pts (list (cut-l i j wx wz fx fz) (rim-at i j))))))
						cs raws ss))
				around)
			(setq pts (sort pts (lambda (p q) (if (< (first p) (first q)) -1 1))))
			(cond
				((empty? pts) :nil)
				((<= lm (first (first pts))) (second (first pts)))
				((>= lm (first (last pts))) (second (last pts)))
				(:t (defq k (some (lambda ((l &ignore)) (if (> l lm) (!))) pts))
					(bind '(l0 h0) (elem-get pts (dec k)))
					(bind '(l1 h1) (elem-get pts k))
					(+ h0 (* (- h1 h0) (/ (- lm l0) (- l1 l0)))))))
		past? (lambda (edges l)
			;is l across the face past all that stands along it that side,
			;the wings' ends, or the mouth where none: no step there, the
			;land the grid's on both sides of the cut
			(defq tops (if edges (elem-get edges (if (> l +double_0) 0 1))))
			(> (abs l) (if (nempty? tops) (first (last tops)) side_reach)))
		cut-point (lambda (m y)
			;m at height y, brought to the level up as it is
			(setq y (doubles y))
			(cat (slice m 0 +solid_vert_y) y (slice m +solid_vert_z ce) y (slice m (+ ce +land_up_nx) (+ ce +land_up_size))))
		corner-pair (lambda (p i j face)
			;a place on the cut, its point in front and its point behind: its
			;own height on its own side, the other side's along the cut,
			;(cut-smooth), behind of what stands along the face there if
			;anything does, (land-edge), the one height where they are less
			;than +land_weld apart, or where a cell round it is not cut, the
			;cut ended there, or past all that stands along the face, (past?)
			(bind '(fx fz wx wz &ignore) face)
			(defq raw (cut-s i j wx wz fx fz) lp (cut-l i j wx wz fx fz) py (second p)
				around (list (list (dec i) (dec j)) (list i (dec j)) (list (dec i) j) (list i j)))
			(cond
				((and (not (past? (elem-get face +land_face_edges) lp)) (every (lambda ((ci cj)) (cell-hit? ci cj face)) around))
					(defq edges (elem-get face +land_face_edges)
						fy (if (<= raw +double_0) py (ifn (cut-smooth around -1 wx wz fx fz lp) py))
						by (cond ((land-edge edges lp)) ((> raw +double_0) py) ((ifn (cut-smooth around 1 wx wz fx fz lp) py))))
					(when (< (abs (- by fy)) +land_weld) (if (> raw +double_0) (setq fy by) (setq by fy))))
				((defq fy py by py)))
			(list (cut-point p fy) (cut-point p by)))
		cut-at (lambda (a b sa sb wx wz fx fz edges)
			;where the face crosses from a to b, each a place off the cut, the
			;point in front, the point behind and the point of the side as
			;the grid has it: each the height of its side along the cut, but
			;past all that stands along the face that, no step,
			;(cut-smooth), the one behind of what stands along the face there
			;if anything does, (land-edge), the one height where they are
			;less than +land_weld apart
			(defq t (/ sa (- sa sb)) m (vec-lerp a b t)
				x (first m) z (third m) lm (- (* (- z fz) wx) (* (- x fx) wz))
				ai (n2i (floor (+ (/ (- (first a) x0) cell) +double_1/2))) aj (n2i (floor (+ (/ (- (third a) z0) cell) +double_1/2)))
				bi (n2i (floor (+ (/ (- (first b) x0) cell) +double_1/2))) bj (n2i (floor (+ (/ (- (third b) z0) cell) +double_1/2)))
				around (if (= ai bi)
					(list (list (dec ai) (min aj bj)) (list ai (min aj bj)))
					(list (list (min ai bi) (dec aj)) (list (min ai bi) aj)))
				fy (ifn (cut-smooth around -1 wx wz fx fz lm) (second (if (< sa +double_0) a b)))
				by (cond ((land-edge edges lm)) ((cut-smooth around 1 wx wz fx fz lm)) ((second (if (< sa +double_0) b a)))))
			(if (< (abs (- by fy)) +land_weld) (setq by fy))
			;past all that stands along the face, (past?), the one point on
			;the side as the grid has it
			(if (past? edges lm) (list m m m) (list (cut-point m fy) (cut-point m by) m)))
		fan-put (lambda (p0 p1 p2)
			(defq e (nums-sub (slice p1 0 +solid_vert_w) (slice p0 0 +solid_vert_w)) g (nums-sub (slice p2 0 +solid_vert_w) (slice p0 0 +solid_vert_w))
				own (vec-cross-3d e g))
			(if (and (> (nums-dot own own) +double_0)
					(some (lambda (p) (< (nums-dot own (slice p +solid_vert_normal_first +solid_vert_size)) +double_0)) (list p0 p1 p2)))
				(progn (setq own (vec-norm own))
					(each (lambda (p) (push corners (cat (slice p 0 +solid_vert_normal_first) own (slice p +solid_vert_size ce) (slice p ce (+ ce +land_up_nx)) own))) (list p0 p1 p2)))
				(push corners p0 p1 p2)))
		cut (lambda ((ps ss wx wz fx fz ci cj edges face))
			;the cell's front and back, each a fan of its corners and where
			;the face crosses its sides. Each of them brought to the level up
			;as it is, its own height and normal: the level up has the same
			;step along the same face, and a mean across it would hang into
			;the tunnel's mouth as the land is brought to it
			(defq front (list) back (list))
			(each (lambda (a)
					(elem-set a (+ ce +land_up_y) (elem-get a +solid_vert_y)) (elem-set a (+ ce +land_up_nx) (elem-get a +solid_vert_nx))
					(elem-set a (+ ce +land_up_ny) (elem-get a +solid_vert_ny)) (elem-set a (+ ce +land_up_nz) (elem-get a +solid_vert_nz)))
				ps)
			(defq crossed (list))
			(each (lambda (a sa b sb)
					(defq k (!))
					;a place on the cut its two points, each on its side
					(cond
						((= sa +double_0)
							(bind '(u v) (elem-get '((0 0) (0 1) (1 1) (1 0)) k))
							(bind '(pf pb) (corner-pair a (+ ci u) (+ cj v) face))
							(push front pf) (push back pb) (push crossed (list pf pb k)))
						((< sa +double_0) (push front a))
						((push back a)))
					(when (< (* sa sb) +double_0)
						(bind '(fv bv mv) (cut-at a b sa sb wx wz fx fz edges))
						;welded, the one point, where its step is less than
						;+land_weld, or the cell over the side is not cut, the cut
						;ended there: that cell has the point as a corner more,
						;on the side as the grid has it, between its corners, so
						;no step is made where the cut ends
						(bind '(di dj) (elem-get '((-1 0) (0 1) (1 0) (0 -1)) k))
						(defq ni (+ ci di) nj (+ cj dj) inside (and (< -1 ni cells) (< -1 nj cells))
							open (if inside (not (cut-of ni nj)) (not (cell-hit? ni nj face))))
						(if open (setq fv mv))
						(when open
							(setq bv fv)
							(if inside (. sides :update (str ni " " nj) (# (push (ifn %0 (list)) (list (% (+ k 2) 4) fv))))))
						(push crossed (list fv bv -1))
						(push front fv) (push back bv)))
				ps ss (cat (rest ps) (list (first ps))) (cat (rest ss) (list (first ss))))
			;the step closed by a wall of the land along the cut from its front
			;to its back, the front's edge along the cut run back and the
			;back's, so the land goes on through it unbroken, facing the lower
			;side; but not within side_reach of the face along it, its mouth,
			;the land open there, the cut a corner more each side of it. Where
			;the step turns over, the back higher at one end and the front at
			;the other, the cut has a corner more where they meet, and the wall
			;is two triangles, each facing its own lower side
			(defq walls (list) on_cut (list)
				insert-on (lambda (poly u v x)
					;x into poly between u and v, next to each other in it
					(defq iu (find u poly) iv (find v poly) after (if (= iv (% (inc iu) (length poly))) iu iv))
					(cat (slice poly 0 (inc after)) (list x) (slice poly (inc after) -1)))
				between (lambda (a b t) (vec-lerp a b t))
				wall-over (lambda (fa ba fc bc)
					;the wall of the cut from fa ba to fc bc, front and back; a
					;turn over within +land_weld of an end none, so no point is
					;made a hair from another
					(defq s1 (- (second ba) (second fa)) s2 (- (second bc) (second fc))
						run (sqrt (+ (* (- (first fc) (first fa)) (- (first fc) (first fa)))
							(* (- (third fc) (third fa)) (- (third fc) (third fa)))))
						at (if (< (* s1 s2) +double_0) (* run (/ s1 (- s1 s2))) +double_0))
					(cond
						((and (< (* s1 s2) +double_0) (> at +land_weld) (> (- run at) +land_weld))
							(defq mid (between fa fc (/ s1 (- s1 s2))))
							(setq front (insert-on front fa fc mid) back (insert-on back ba bc mid))
							(push on_cut mid)
							(push walls (list fa ba mid) (list mid bc fc)))
						((push walls (list fa ba bc) (list fa bc fc))))))
			(each (lambda ((f b &ignore)) (push on_cut f b)) crossed)
			(when (= (length crossed) 2)
				(bind '((f1 b1k1) (f2 b2k2)) (map (lambda ((f b k)) (list f (list b k))) crossed))
				(bind '(b1 k1) b1k1) (bind '(b2 k2) b2k2)
				;a cut along a side of the cell, both its places on it: its wall
				;made by the cell of which it is the top or right side alone
				(defq along (cond ((or (< k1 0) (< k2 0)) :nil) ((= k2 (% (inc k1) 4)) k1) ((= k1 (% (inc k2) 4)) k2))
					own_walls (or (not along) (= along 1) (= along 2)))
				;the way round the front's fan its edge along the cut goes, or
				;the other way round the back's if the front is no more than
				;its edge, the cut welded along the cell's side
				(unless (if (> (length front) 2)
						(= (find f2 front) (% (inc (find f1 front)) (length front)))
						(= (find b1 back) (% (inc (find b2 back)) (length back))))
					(defq held f1 f1 f2 f2 held held b1 b1 b2 b2 held))
				;how far along the cut the mouth is, ta to tb of the way from f1
				;to f2, none if ta is not less than tb
				(defq lat (# (- (* (- (third %0) fz) wx) (* (- (first %0) fx) wz))) l1 (lat f1) l2 (lat f2))
				(bind '(ta tb) (cond
					((= l1 l2) (if (< (abs l1) side_reach) (list +double_0 +double_1) (list +double_1 +double_1)))
					(:t (defq ua (/ (- (neg side_reach) l1) (- l2 l1)) ub (/ (- side_reach l1) (- l2 l1)))
						(list (max +double_0 (min ua ub)) (min +double_1 (max ua ub))))))
				;an end of the mouth within +land_weld of an end of the cut is
				;that end, so no point is made a hair from another
				(defq span (abs (- l2 l1))
					ta (cond ((< (* ta span) +land_weld) +double_0) ((< (* (- +double_1 ta) span) +land_weld) +double_1) (ta))
					tb (cond ((< (* tb span) +land_weld) +double_0) ((< (* (- +double_1 tb) span) +land_weld) +double_1) (tb)))
				(cond
					((>= ta tb) (wall-over f1 b1 f2 b2))
					(:t (defq fa f1 ba b1 fb f2 bb b2)
						(when (> ta +double_0)
							(setq fa (between f1 f2 ta) ba (between b1 b2 ta)
								front (insert-on front f1 f2 fa) back (insert-on back b1 b2 ba))
							(push on_cut fa ba))
						(when (< tb +double_1)
							(setq fb (between f1 f2 tb) bb (between b1 b2 tb)
								front (insert-on front fa f2 fb) back (insert-on back ba b2 bb))
							(push on_cut fb bb))
						(if (> ta +double_0) (wall-over f1 b1 fa ba))
						(if (< tb +double_1) (wall-over fb bb f2 b2))))
				(unless own_walls (setq walls (list))))
			;each a fan from a corner of the cell, not one on the cut, so none
			;of its triangles lies flat along the cut; one facing away from the
			;normal of a corner of it lit by its own, as a wall is, so none is
			;lit as if it faced the other way
			(each (lambda (poly)
					(defq at 0)
					(while (and (< at (length poly)) (find (elem-get poly at) on_cut)) (setq at (inc at)))
					(if (< at (length poly)) (setq poly (cat (slice poly at -1) (slice poly 0 at))))
					;none of a side all on the cut
					(and (> (length poly) 2) (< at (length poly))
						(each! (lambda (corner) (fan-put (first poly) corner (elem-get poly (inc (!)))))
							(list poly) 1 (dec (length poly)))))
				(list front back))
			;each its normal its own, so it is lit as it faces
			(each (lambda ((p0 p1 p2))
					(defq e (nums-sub (slice p1 0 +solid_vert_w) (slice p0 0 +solid_vert_w)) g (nums-sub (slice p2 0 +solid_vert_w) (slice p0 0 +solid_vert_w))
						way_n (vec-cross-3d e g)
						way_n (if (> (nums-dot way_n way_n) +double_0) (vec-norm way_n) (doubles (neg wx) +double_0 (neg wz)))
						wall (lambda (v) (cat (slice v 0 +solid_vert_normal_first) way_n none (slice v +solid_vert_y +solid_vert_z) way_n)))
					(push corners (wall p0) (wall p1) (wall p2)))
				walls)))
	;which cells are cut, first, so a cut knows where it ends
	(defq hits (list) sides (Fmap 31)
		cut-of (lambda (i j) (elem-get hits (+ (* j cells) i))))
	(times cells (defq j (!))
		(times cells (push hits (if (nempty? faces) (cut-cell (!) j)))))
	(times cells (defq j (!))
		(times cells (defq i (!))
			(if (defq hit (cut-of i j)) (cut hit))))
	;a cell not cut, two triangles, then as few as flat lets them be, its
	;vertices on the chunk's edge, a cut cell's corners and where what is
	;drawn changes kept; one a cut ended on, a fan of its corners and the
	;points on its sides, from a corner of a side none is on
	(defq plain (list) locked (list) vi (lambda (i j) (+ (* j w) i)))
	(times (* w w) (push locked (or (= (% (!) w) 0) (= (% (!) w) cells) (< (!) w) (>= (!) (* cells w)))))
	(times cells (defq j (!))
		(times cells (defq i (!))
			(cond
				((cut-of i j)
					(each (# (elem-set locked %0 :t)) (list (vi i j) (vi (inc i) j) (vi i (inc j)) (vi (inc i) (inc j)))))
				((defq more (. sides :find (str i " " j)))
					(defq ps (map (lambda ((a b)) (elem-get verts (+ (* (+ j b) w) i a))) '((0 0) (0 1) (1 1) (1 0)))
						poly (list) from (% (+ (first (first more)) 2) 4))
					(each (lambda (p)
							(defq k (!) at (elem-get ps k) on (filter (# (= (first %0) k)) more))
							(push poly p)
							;those on the side in turn from its corner
							(each (# (push poly (second %0)))
								(sort on (lambda ((& p) (& q))
									(defq dp (nums-sub (slice p 0 +solid_vert_w) (slice at 0 +solid_vert_w)) dq (nums-sub (slice q 0 +solid_vert_w) (slice at 0 +solid_vert_w)))
									(if (< (nums-dot dp dp) (nums-dot dq dq)) -1 1)))))
						ps)
					(defq start (find (elem-get ps from) poly) poly (cat (slice poly start -1) (slice poly 0 start)))
					(each! (lambda (corner) (push corners (first poly) corner (elem-get poly (inc (!)))))
						(list poly) 1 (dec (length poly)))
					(each (# (elem-set locked %0 :t)) (list (vi i j) (vi (inc i) j) (vi i (inc j)) (vi (inc i) (inc j)))))
				(:t (push plain (list (vi i j) (vi i (inc j)) (vi (inc i) (inc j))) (list (vi i j) (vi (inc i) (inc j)) (vi (inc i) j)))))))
	;where what is drawn changes, from a vertex to one of its cell's, both
	(each (lambda ((a b c))
			(each (lambda ((p q))
					(defq vp (elem-get verts p) vq (elem-get verts q) same :t)
					(each! (lambda (a b) (if (/= a b) (setq same :nil))) (list vp vq) +solid_vert_size ce)
					(unless same (elem-set locked p :t) (elem-set locked q :t)))
				(list (list a b) (list b c) (list c a))))
		plain)
	(if (> flat +double_0) (setq plain (mesh-reduce verts plain locked flat (list +solid_vert_x +solid_vert_z) (list +solid_vert_y (+ ce +land_up_y)))))
	(each (lambda ((a b c)) (push corners (elem-get verts a) (elem-get verts b) (elem-get verts c))) plain)
	;the skirts, each edge of a cell at the chunk's edge hung down; one a
	;face crosses hung in two, each side's part from its own height, the
	;cell's cut, not across the step into the tunnel's mouth
	(defq vert-at (lambda (i j) (elem-get verts (+ (* j w) i)))
		skirt-at (lambda (i j) (elem-get skirts (+ (* j w) i)))
		hung (lambda (p h) (cat (slice p 0 +solid_vert_y) (slice h +solid_vert_y +solid_vert_z) (slice p +solid_vert_z ce)
			(slice h ce (+ ce +land_up_nx)) (slice p (+ ce +land_up_nx) (+ ce +land_up_size))))
		;from p to q and down, facing out of the chunk, back for an edge
		;walked the other way round it
		skirt-seg (lambda (p q hp hq back)
			(if back (push corners p hq q p hp hq) (push corners p q hq p hq hp))))
	(times cells (defq k (!))
		(each (lambda ((ai aj bi bj ci cj back))
				(defq a (vert-at ai aj) b (vert-at bi bj) ha (skirt-at ai aj) hb (skirt-at bi bj)
					hit (if (nempty? faces) (cut-cell ci cj)) sa +double_0 sb +double_0)
				(when hit
					(enum-bind +land_cut hit wx wz fx fz edges)
					(defq sa (- (+ (* (- (first a) fx) wx) (* (- (third a) fz) wz)) eps)
						sb (- (+ (* (- (first b) fx) wx) (* (- (third b) fz) wz)) eps)))
				(if hit (setq sa (weld-s sa) sb (weld-s sb)))
				(cond
					((< (* sa sb) +double_0)
						(bind '(fv bv on_side) (cut-at a b sa sb wx wz fx fz edges))
						;the cell over the chunk's edge not cut, the cut ended
						;there, the one point on the side as the grid has it, as
						;the cell's own cut has it
						(unless (cell-hit? (+ ci (cond ((/= ai bi) 0) ((= ai 0) -1) (1))) (+ cj (cond ((/= aj bj) 0) ((= aj 0) -1) (1))) (elem-get hit +land_cut_face))
							(setq fv on_side bv on_side))
						(defq pa (if (< sa +double_0) fv bv) pb (if (< sa +double_0) bv fv))
						(skirt-seg a pa ha (hung pa ha) back) (skirt-seg pb b (hung pb hb) hb back))
					((and hit (or (= sa +double_0) (= sb +double_0)))
						;a place on the cut its point of the side the land along
						;the edge is on
						(defq way (cond ((/= sa +double_0) sa) ((/= sb +double_0) sb)
								((some (# (if (/= %0 +double_0) %0)) (elem-get hit +land_cut_ss))) (+double_-1))
							pick (lambda (p i j) (bind '(pf pb) (corner-pair p i j (elem-get hit +land_cut_face))) (if (< way +double_0) pf pb))
							va (if (= sa +double_0) (pick a ai aj) a) vb (if (= sb +double_0) (pick b bi bj) b))
						(skirt-seg va vb (hung va ha) (hung vb hb) back))
					((skirt-seg a b ha hb back))))
			(list (list k 0 (inc k) 0 k 0 :nil) (list k cells (inc k) cells k (dec cells) :t)
				(list 0 k 0 (inc k) 0 k :t) (list cells k cells (inc k) (dec cells) k :nil))))
	(task-slice)
	;no triangle with a corner twice, a wall of a step welded to none say,
	;of no area: none is made
	(defq kept (list) same (lambda (a b) (and (= (first a) (first b)) (= (second a) (second b)) (= (third a) (third b)))))
	(times (/ (length corners) 3)
		(defq p0 (elem-get corners (* 3 (!))) p1 (elem-get corners (inc (* 3 (!)))) p2 (elem-get corners (+ (* 3 (!)) 2)))
		(unless (or (same p0 p1) (same p1 p2) (same p2 p0)) (push kept p0 p1 p2)))
	(defq out (apply (const cat) kept))
	;its box holds the land, fine and as it is brought to the level up
	(each! (lambda () (defq y (elem-get fine (+ (* +land_up_size (!)) +land_up_y))) (setq lo (min lo y) hi (max hi y)))
		'() 0 (* (inc cells) (inc cells)))
	(if up (each! (lambda () (defq y (elem-get coarse (+ (* +land_up_size (!)) +land_up_y))) (setq lo (min lo y) hi (max hi y)))
		'() 0 (* cw cw)))
	(list out lo hi))

;module
(export-symbols '(+land_no_lo +land_no_hi land-slabs land-spread land-edge land-crop land-normals land-mesh))
(env-pop)
