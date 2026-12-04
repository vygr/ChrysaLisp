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

(import "lib/math/vector.inc")
(import "lib/math/curve.inc")
(import "./reduce.inc")

;module
(env-push)

;further than any land, so the least and most of a chunk's heights start
;past them; a bound that is none, under and over any land
(defq +land_far (n2d 1000000000)
	;a step of a cut less than this, a centimetre, is welded, the one point
	+land_weld (/ +double_1 (n2d 100)) +land_no_lo (n2d -1000000) +land_no_hi (n2d 1000000))

(defun land-crease (a b k)
	; (land-crease a b k) -> double
	;the lower of two heights, eased from one to the other where they are
	;within k, so never higher than either and no crease where they cross
	(defq d (max +double_0 (- k (abs (- a b)))))
	(if (> d +double_0) (- (min a b) (/ (* d d) (* +double_4 k))) (min a b)))

(defun land-fit (hs los his hlo hhi floors soft share)
	; (land-fit hs los his hlo hhi floors soft share)
	;each height of hs fitted to its bounds, each a doubles of a height a
	;place, none +land_no_lo or +land_no_hi: held up to its soft floor, los,
	;a bank's, and down to its soft ceiling, his, a cutting's, that crease
	;eased over a shoulder, (land-crease), soft at most and no more than
	;share of how far the two are apart, only ever lowering the land, and
	;not where a hard bound or a floor of floors is, so no land is eased up
	;into what is there; then between its hard bounds, hlo and hhi, the
	;ceiling last so nothing is buried; los and his then all of them
	(times (length hs)
		(defq q (!) lo (elem-get los q) hi (elem-get his q)
			k (if (or (> (elem-get hlo q) +land_no_lo) (< (elem-get hhi q) +land_no_hi) (> (elem-get floors q) +land_no_lo))
				+double_0 (min soft (* (- hi lo) share)))
			h (land-crease (max (elem-get hs q) lo) hi k)
			h (min (max h (elem-get hlo q)) (elem-get hhi q)))
		(elem-set hs q h)
		(elem-set los q (max (elem-get los q) (elem-get hlo q)))
		(elem-set his q (min (elem-get his q) (elem-get hhi q)))))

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

(defun land-nears (vv)
	; (land-nears vv) -> nears
	;for each of vv places, the level of the nearest sample of a line that
	;reaches it, how far from it, the first that reaches it, 1 if another
	;of the same crossing does, and the highest and lowest level of all
	(list (fill (doubles) vv +double_0) (fill (doubles) vv +land_no_hi) (fill (doubles) vv +double_-1)
		(fill (doubles) vv +double_0) (fill (doubles) vv +land_no_lo) (fill (doubles) vv +land_no_hi)))

(defun land-near (nears q i ad to zones n apart)
	; (land-near nears q i ad to zones n apart)
	;sample i of a closed line of n reaches place q, ad from it, its level
	;there to: the nearest kept, and q marked of a crossing if a sample of
	;the same zone of zones, a crossing's, more than apart round the line
	;from the first that reached it, does too
	(bind '(levels near firsts mixed tops bottoms) nears)
	(defq led (elem-get firsts q))
	(cond
		((< led +double_0) (elem-set firsts q (n2d i)))
		((and (> (elem-get zones i) +double_0) (= (elem-get zones i) (elem-get zones (n2i led)))
				(> (curve-apart i (n2i led) n) apart))
			(elem-set mixed q +double_1)))
	(elem-set tops q (max (elem-get tops q) to))
	(elem-set bottoms q (min (elem-get bottoms q) to))
	(when (< ad (elem-get near q))
		(elem-set near q ad)
		(elem-set levels q to)))

(defun land-near-fit (nears hlo hhi)
	; (land-near-fit nears hlo hhi)
	;the hard bounds held to the nearest line's level at each place one
	;reaches, so where one stretch reaches over another's, round a hairpin,
	;by a stretch back the other way, a place is never held to the other's;
	;where both roads of a crossing reach it, as high as the highest and no
	;higher than the lowest, the lowest winning, so no place stands up to
	;the road over among its neighbours
	(bind '(levels near & mixed tops bottoms) nears)
	(times (length near)
		(when (< (elem-get near (!)) +land_no_hi)
			(defq lo (elem-get levels (!)) hi lo)
			(when (> (elem-get mixed (!)) +double_0)
				(setq lo (elem-get tops (!)) hi (elem-get bottoms (!))))
			(elem-set hlo (!) (max (elem-get hlo (!)) lo))
			(elem-set hhi (!) (min (elem-get hhi (!)) hi)))))

(defun land-normals (hs v cell)
	; (land-normals hs v cell) -> doubles
	;of a grid with a place more all round, each inner place's height and
	;its normal of the slope across it, four doubles each, row by row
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

(defun land-mesh (fine coarse x0 z0 cell cells extras floors faces face_near side_reach ground eps skirt flat)
	; (land-mesh fine coarse x0 z0 cell cells extras floors faces face_near side_reach ground eps skirt flat) -> (verts lo hi)
	;the mesh of a chunk of cells by cells, cell apart, its first place at
	;x0 z0: fine its heights and normals with a place more all round,
	;(land-normals), coarse those of the level up, a cell twice as big,
	;or :nil for the top level, its own; extras the doubles of what else a
	;vertex has at each place of fine's grid, floors how high a skirt may
	;hang down to; faces each (x z wx wz) a face it is cut along within
	;face_near, eps behind it, a wall of the land closing its step but
	;within side_reach of the face along it, its mouth, open, (ground x z)
	;the land's height eps in front of the face and eps behind the cut;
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
		(times w (defq i (!) q (* 4 (+ (* j w) i)) g (+ (* (inc j) v) (inc i)))
			(bind '(cy cnx cny cnz) (if up
				(progn (defq a (* 4 (+ (* (>> j 1) cw) (>> i 1))) b (* 4 (+ (* (+ (>> j 1) (logand j 1)) cw) (+ (>> i 1) (logand i 1)))))
					(map (# (* +double_1/2 (+ (elem-get coarse (+ a %0)) (elem-get coarse (+ b %0))))) '(0 1 2 3)))
				(map (# (elem-get fine (+ q %0))) '(0 1 2 3))))
			(defq x (+ x0 (* (n2d i) cell)) z (+ z0 (* (n2d j) cell)) y (elem-get fine q)
				nx (elem-get fine (inc q)) ny (elem-get fine (+ q 2)) nz (elem-get fine (+ q 3))
				more (apply (const doubles) (map (# (elem-get %0 g)) extras)))
			(push verts (cat (doubles x y z +double_1 nx ny nz) more (doubles cy cnx cny cnz)))
			(push skirts (if (or (= i 0) (= j 0) (= i edge_i) (= j edge_i))
				(cat (doubles x (max (- y skirt) (defq foot (elem-get floors g))) z +double_1 nx ny nz) more
					(doubles (max (- cy skirt) foot) cnx cny cnz))))))
	(defq corners (list) put (lambda (i j) (push corners (elem-get verts (+ (* j w) i))))
		;where in a vertex the height and normal up are
		ce (+ 7 (length extras)))
	;a cell a face crosses is cut along it, eps behind it, its front's land
	;and its back's, the step between closed by a wall of the land; the
	;heights where the cut crosses the cell's sides each the land's just in
	;front or just behind, (ground x z), the same at every level
	(defq faces (filter (lambda ((fx fz &ignore))
				(and (< (- x0 face_near) fx (+ x0 size face_near)) (< (- z0 face_near) fz (+ z0 size face_near))))
			faces)
		at_side (Fmap 31)
		side-at (lambda (x z wx wz side)
			(defq key (str x " " z " " side))
			(unless (defq h (. at_side :find key))
				;the cut is eps behind the face: the front's land eps in front
				;of the face, the back's eps behind the cut, neither on the face
				(defq off (if (< side +double_0) (* +double_-2 eps) eps))
				(. at_side :insert key (setq h (ground (+ x (* off wx)) (+ z (* off wz))))))
			h)
		cut-cell (lambda (i j)
			;the face that crosses cell i j near enough, if one does, its
			;corners' places along it
			(defq ps (map (lambda ((a b)) (elem-get verts (+ (* (+ j b) w) i a))) '((0 0) (0 1) (1 1) (1 0))) hit :nil)
			(each (lambda ((fx fz wx wz))
					(unless hit
						(defq ss (map (# (- (+ (* (- (elem-get %0 0) fx) wx) (* (- (elem-get %0 2) fz) wz)) eps)) ps)
							ls (map (# (abs (- (* (- (elem-get %0 2) fz) wx) (* (- (elem-get %0 0) fx) wz)))) ps))
						(and (< (reduce (const min) ss (first ss)) +double_0) (> (reduce (const max) ss (first ss)) +double_0)
							(< (reduce (const min) ls (first ls)) face_near)
							(setq hit (list ps ss wx wz fx fz i j)))))
				faces)
			hit)
		cut-at (lambda (a b sa sb wx wz)
			;where the face crosses from a to b, the point in front and the
			;point behind, each its side's height, (land-at), and brought to
			;the level up as it is
			(defq t (/ sa (- sa sb)) m (nums-add a (nums-scale (nums-sub b a) t))
				x (elem-get m 0) z (elem-get m 2)
				fy (doubles (side-at x z wx wz +double_-1)) by (doubles (side-at x z wx wz +double_1)))
			(list (cat (slice m 0 1) fy (slice m 2 ce) fy (slice m (inc ce) (+ ce 4)))
				(cat (slice m 0 1) by (slice m 2 ce) by (slice m (inc ce) (+ ce 4)))))
		cut (lambda ((ps ss wx wz fx fz ci cj))
			;the cell's front and back, each a fan of its corners and where
			;the face crosses its sides. Each of them brought to the level up
			;as it is, its own height and normal: the level up has the same
			;step along the same face, and a mean across it would hang into
			;the tunnel's mouth as the land is brought to it
			(defq front (list) back (list))
			(each (lambda (a)
					(elem-set a ce (elem-get a 1)) (elem-set a (+ ce 1) (elem-get a 4))
					(elem-set a (+ ce 2) (elem-get a 5)) (elem-set a (+ ce 3) (elem-get a 6)))
				ps)
			(defq crossed (list))
			(each (lambda (a sa b sb)
					(defq k (!))
					(if (<= sa +double_0) (push front a))
					(if (>= sa +double_0) (push back a))
					(when (< (* sa sb) +double_0)
						(bind '(fv bv) (cut-at a b sa sb wx wz))
						;welded, the one point, where its step is less than
						;+land_weld, or the cell over the side is not cut, the cut
						;ended there: that cell has the point as a corner more
						(bind '(di dj) (elem-get '((-1 0) (0 1) (1 0) (0 -1)) k))
						(defq ni (+ ci di) nj (+ cj dj) inside (and (< -1 ni cells) (< -1 nj cells))
							open (and inside (not (cut-of ni nj))))
						(when (and inside (or open (< (abs (- (elem-get bv 1) (elem-get fv 1))) +land_weld)))
							(setq bv fv)
							(if open (. sides :update (str ni " " nj) (# (push (ifn %0 (list)) (list (% (+ k 2) 4) fv))))))
						(push crossed (list fv bv))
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
			(defq walls (list) on_cut (flatten crossed)
				insert-on (lambda (poly u v x)
					;x into poly between u and v, next to each other in it
					(defq iu (find u poly) iv (find v poly) after (if (= iv (% (inc iu) (length poly))) iu iv))
					(cat (slice poly 0 (inc after)) (list x) (slice poly (inc after) -1)))
				between (lambda (a b t) (nums-add a (nums-scale (nums-sub b a) t)))
				wall-over (lambda (fa ba fc bc)
					;the wall of the cut from fa ba to fc bc, front and back
					(defq s1 (- (elem-get ba 1) (elem-get fa 1)) s2 (- (elem-get bc 1) (elem-get fc 1)))
					(cond
						((< (* s1 s2) +double_0)
							(defq mid (between fa fc (/ s1 (- s1 s2))))
							(setq front (insert-on front fa fc mid) back (insert-on back ba bc mid))
							(push on_cut mid)
							(push walls (list fa ba mid) (list mid bc fc)))
						((push walls (list fa ba bc) (list fa bc fc))))))
			(when (= (length crossed) 2)
				(bind '((f1 b1) (f2 b2)) crossed)
				;the way round the front's fan its edge along the cut goes
				(defq at1 (find f1 front) at2 (find f2 front))
				(unless (= at2 (% (inc at1) (length front)))
					(defq held f1 f1 f2 f2 held held b1 b1 b2 b2 held))
				;how far along the cut the mouth is, ta to tb of the way from f1
				;to f2, none if ta is not less than tb
				(defq lat (# (- (* (- (elem-get %0 2) fz) wx) (* (- (elem-get %0 0) fx) wz))) l1 (lat f1) l2 (lat f2))
				(bind '(ta tb) (cond
					((= l1 l2) (if (< (abs l1) side_reach) (list +double_0 +double_1) (list +double_1 +double_1)))
					(:t (defq ua (/ (- (neg side_reach) l1) (- l2 l1)) ub (/ (- side_reach l1) (- l2 l1)))
						(list (max +double_0 (min ua ub)) (min +double_1 (max ua ub))))))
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
						(if (< tb +double_1) (wall-over fb bb f2 b2)))))
			;each a fan from a corner of the cell, not one on the cut, so none
			;of its triangles lies flat along the cut
			(each (lambda (poly)
					(defq at 0)
					(while (and (< at (length poly)) (find (elem-get poly at) on_cut)) (setq at (inc at)))
					(if (< at (length poly)) (setq poly (cat (slice poly at -1) (slice poly 0 at))))
					(each! (lambda (corner) (push corners (first poly) corner (elem-get poly (inc (!)))))
						(list poly) 1 (dec (length poly))))
				(list front back))
			;each its normal its own, so it is lit as it faces
			(each (lambda ((p0 p1 p2))
					(defq e (nums-sub (slice p1 0 3) (slice p0 0 3)) g (nums-sub (slice p2 0 3) (slice p0 0 3))
						way_n (doubles (- (* (elem-get e 1) (elem-get g 2)) (* (elem-get e 2) (elem-get g 1)))
							(- (* (elem-get e 2) (elem-get g 0)) (* (elem-get e 0) (elem-get g 2)))
							(- (* (elem-get e 0) (elem-get g 1)) (* (elem-get e 1) (elem-get g 0))))
						way_n (if (> (nums-dot way_n way_n) +double_0) (vector-norm way_n) (doubles (neg wx) +double_0 (neg wz)))
						wall (lambda (v) (cat (slice v 0 4) way_n none (slice v 1 2) way_n)))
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
									(defq dp (nums-sub (slice p 0 3) (slice at 0 3)) dq (nums-sub (slice q 0 3) (slice at 0 3)))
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
					(each! (lambda (a b) (if (/= a b) (setq same :nil))) (list vp vq) 7 ce)
					(unless same (elem-set locked p :t) (elem-set locked q :t)))
				(list (list a b) (list b c) (list c a))))
		plain)
	(if (> flat +double_0) (setq plain (mesh-reduce verts plain locked flat '(0 2) (list 1 ce))))
	(each (lambda ((a b c)) (push corners (elem-get verts a) (elem-get verts b) (elem-get verts c))) plain)
	;the skirts, each edge of a cell at the chunk's edge hung down; one a
	;face crosses hung in two, each side's part from its own height, the
	;cell's cut, not across the step into the tunnel's mouth
	(defq vert-at (lambda (i j) (elem-get verts (+ (* j w) i)))
		skirt-at (lambda (i j) (elem-get skirts (+ (* j w) i)))
		hung (lambda (p h) (cat (slice p 0 1) (slice h 1 2) (slice p 2 ce) (slice h ce (inc ce)) (slice p (inc ce) (+ ce 4))))
		;from p to q and down, facing out of the chunk, back for an edge
		;walked the other way round it
		skirt-seg (lambda (p q hp hq back)
			(if back (push corners p hq q p hp hq) (push corners p q hq p hq hp))))
	(times cells (defq k (!))
		(each (lambda ((ai aj bi bj ci cj back))
				(defq a (vert-at ai aj) b (vert-at bi bj) ha (skirt-at ai aj) hb (skirt-at bi bj)
					hit (if (nempty? faces) (cut-cell ci cj)) sa +double_0 sb +double_0)
				(when hit
					(defq wx (elem-get hit 2) wz (elem-get hit 3) fx (elem-get hit 4) fz (elem-get hit 5)
						sa (- (+ (* (- (elem-get a 0) fx) wx) (* (- (elem-get a 2) fz) wz)) eps)
						sb (- (+ (* (- (elem-get b 0) fx) wx) (* (- (elem-get b 2) fz) wz)) eps)))
				(cond
					((< (* sa sb) +double_0)
						(bind '(fv bv) (cut-at a b sa sb wx wz))
						(defq pa (if (< sa +double_0) fv bv) pb (if (< sa +double_0) bv fv))
						(skirt-seg a pa ha (hung pa ha) back) (skirt-seg pb b (hung pb hb) hb back))
					((skirt-seg a b ha hb back))))
			(list (list k 0 (inc k) 0 k 0 :nil) (list k cells (inc k) cells k (dec cells) :t)
				(list 0 k 0 (inc k) 0 k :t) (list cells k cells (inc k) (dec cells) k :nil))))
	(task-slice)
	(defq out (apply (const cat) corners))
	;its box holds the land, fine and as it is brought to the level up
	(each! (lambda () (defq y (elem-get fine (* 4 (!)))) (setq lo (min lo y) hi (max hi y)))
		'() 0 (* (inc cells) (inc cells)))
	(if up (each! (lambda () (defq y (elem-get coarse (* 4 (!)))) (setq lo (min lo y) hi (max hi y)))
		'() 0 (* cw cw)))
	(list out lo hi))

;module
(export-symbols '(+land_no_lo +land_no_hi land-crease land-fit land-slabs land-nears land-near land-near-fit land-normals land-mesh))
(env-pop)
