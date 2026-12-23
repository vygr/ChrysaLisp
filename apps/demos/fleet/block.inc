;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a block of hull as what can be wrecked, lib/wreck/: what the
; station's ring and the ships are built of, each block a building of its
; own, a mass, made of its leaves and nothing else. Of any size, (block-make):
; its hull an octagon, its corners chamfered, along x, y up from its
; outer or lower face, z across, its middle at z 0; its storeys, the
; first's walls and the last's the chamfers, the sides of those between
; walls of ports or plain hull, a deck between each; its far end a
; bulkhead, its near end one in a collar. Each bay of a wall one section,
; each bay square of a floor one, boxes of the one mesh,
; (block-leaf-mesh), the chamfers plates turned; a floor's corner squares
; under a chamfer each a rod hidden in it, there to be held as the
; library has a floor.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/quaternion.inc")
(import "apps/demos/fleet/station.inc")
(import "lib/wreck/tree.inc")

;the kinds of a face inside, ./station_lit.shader's, all lit by the
;strips while the power is on: a screen and a strip, which shine, then
;gloss white, bare steel, the red of a seat and black; what an energy
;cell holds, that shines of itself, on or off its ship; and green, of
;what grows. And of a fighter, ./craft.inc, its squad's colour, gloss, and
;the glass of its canopy
(enums +face 10
	(enum screen strip white steel red dark cell green squad canopy))

;a block: its bays along and across, how many storeys, half its width and
;its depth, its chamfer and how long it is, how thick a wall and a floor,
;the top of each storey's
;floor and where its walls go from and to, its collar, how long and how
;much bigger, 0 none, the kind of its sides, and how many panels a bay of
;its sides and of its outer faces is cut into each way; and what
;furnishes it, :nil bare, (fit-rooms) of ./fittings.inc, (fit j i col ni nj
;lo hi id) the leaves stood on a bay of deck, (strip lo hi id) the light
;under one, and (deck lo hi id) a bay of deck as one leaf with its light,
;else panels; and what makes its storeys, (make block x0 id), if it is no
;building, (block-make-of), and the kind of its far end
(enums +block 0
	(enum ni nj floors wide deep cut long thick tops walls collar more sides wall_cuts hull_cuts fit strip deck make end))

;module
(env-push)

;the key of the leaves' mesh, and the leaves none of which is seen while
;the block is whole
(defq +block_key "panel" +block_inside ''(:deck :rod :fitting))

(defun block-leaf-mesh ()
	; (block-leaf-mesh) -> floats
	;a box a unit across from its corner, ./section_vertex.shader's: each
	;corner where it is, 1, and its face's normal
	(defq out (list) corners (list (doubles +double_0 +double_0) (doubles +double_1 +double_0) (doubles +double_1 +double_1) (doubles +double_0 +double_1)))
	(each (lambda ((n u v))
			;the face's middle, half out along n from the box's
			(defq mid (nums-add (const (doubles +double_1/2 +double_1/2 +double_1/2)) (nums-scale n +double_1/2))
				ps (map (lambda ((a b))
					(cat (nums-add mid (nums-add (nums-scale u (- a +double_1/2)) (nums-scale v (- b +double_1/2))))
						(const (doubles +double_1)) n)) corners))
			(each (lambda (i) (push out (elem-get ps i)))
				(if (> (vec-dot (vec-cross-3d u v) n) +double_0) '(0 1 2 0 2 3) '(0 2 1 0 3 2))))
		(list (list +station_z +station_x +station_y) (list (nums-scale +station_z +double_-1) +station_x +station_y)
			(list +station_x +station_z +station_y) (list (nums-scale +station_x +double_-1) +station_z +station_y)
			(list +station_y +station_x +station_z) (list (nums-scale +station_y +double_-1) +station_x +station_z)))
	(nums-convert (apply (const cat) out) (floats)))

(defun block-leaf (name lo hi kind id wide deep)
	; (block-leaf name lo hi kind id wide deep) -> node
	;a leaf of the tree, a box from lo to hi of the one shape, of a kind of
	;the station's pixel shader's, of the section numbered id; and the half
	;width and depth of the hull it is of, the block's or its collar's, and
	;its turn as it stood about x, (qx qw), as its vertex shader lays its
	;panels, ./section_vertex.shader for the ring's
	(list name '() 0 lo hi '() '() (list +block_key (wreck-inst lo (quat-unity) (nums-sub hi lo) kind id lo
		wide deep +double_0 +double_1))))

(defun block-plate (name x0 x1 p1 p2 thick kind id wide deep mid)
	; (block-plate name x0 x1 p1 p2 thick kind id wide deep mid) -> node
	;a leaf of the tree, a plate from x0 to x1 whose outer face goes from p1
	;to p2, each (y z), so thick in toward the hull's middle, mid up it,
	;turned about x: a chamfer
	(bind '(y1 z1) p1)
	(bind '(y2 z2) p2)
	(defq dy (- y2 y1) dz (- z2 z1) wide_p (sqrt (+ (* dy dy) (* dz dz))) uy (/ dy wide_p) uz (/ dz wide_p))
	;in toward the middle, the way the turn takes y, else the other way
	(when (< (+ (* uz (- mid y1)) (* uy z1)) +double_0)
		(setq y1 y2 z1 z2 uy (neg uy) uz (neg uz)))
	;its corners across, the turn taking z along it and y in
	(defq q (quat-axis-angle (const (doubles +double_1 +double_0 +double_0)) (atan2 (neg uy) uz))
		ys (list y1 (+ y1 (* uy wide_p)) (+ y1 (* uz thick)) (+ y1 (* uy wide_p) (* uz thick)))
		zs (list z1 (+ z1 (* uz wide_p)) (- z1 (* uy thick)) (- (+ z1 (* uz wide_p)) (* uy thick))))
	(list name '() 0 (doubles x0 (reduce min ys) (reduce min zs)) (doubles x1 (reduce max ys) (reduce max zs)) '() '()
		(list +block_key (wreck-inst (doubles x0 y1 z1) q (doubles (- x1 x0) thick wide_p) kind id (doubles x0 y1 z1)
			wide deep (second q) (first q)))))

(defun block-gusset (x0 x1 y z cut up right id wide deep)
	; (block-gusset x0 x1 y z cut up right id wide deep) -> node
	;a leaf of the tree, a three cornered plate from x0 to x1, its square
	;corner at (y z), as far as cut up from there, or down, and to its +z
	;side if right, or the other: what fills a corner of a bulkhead under a
	;chamfer
	(defq size (doubles (- x1 x0) cut cut) at (doubles x0 y z)
		q (quat-axis-angle +station_x (cond (up (if right +double_0 (neg +double_hpi))) (right +double_hpi) (+double_pi)))
		lo (doubles x0 (if up y (- y cut)) (if right z (- z cut))))
	(list :fill '() 0 lo (nums-add lo size) '() '()
		(list :gusset (wreck-inst at q size +kind_hull id at wide deep (second q) (first q)))))

(defun block-panels (name lo hi kind id cuts wide deep)
	; (block-panels name lo hi kind id (nx ny nz) wide deep) -> (node ...)
	;the leaves of a box from lo to hi cut into so many panels each way, of
	;the station's paint, (block-leaf)
	(bind '(nx ny nz) cuts)
	(defq size (nums-div (nums-sub hi lo) (doubles (n2d nx) (n2d ny) (n2d nz))))
	(map! (lambda ()
			(defq i (!) a (nums-add lo (nums-mul size (doubles (n2d (% i nx)) (n2d (% (/ i nx) ny)) (n2d (/ i (* nx ny)))))))
			(block-leaf name a (nums-add a size) kind id wide deep))
		'() 0 (* nx ny nz)))

(defun block-node (name &rest leaves)
	; (block-node name leaf ...) -> node
	;a section of the tree of its leaves, nothing hiding a face of it
	(defq lo (elem-get (first leaves) +built_lo) hi (elem-get (first leaves) +built_hi))
	(each (# (setq lo (nums-min lo (elem-get %0 +built_lo)) hi (nums-max hi (elem-get %0 +built_hi)))) leaves)
	(list name '() 0 lo hi leaves '() (map (lambda (&ignore) (nums -1 -1 -1 -1 -1 -1)) leaves)))

(defun block-chamfer (block j right)
	; (block-chamfer block j right) -> ((y z) (y z))
	;the chamfer a wall of storey j is, the outer's under the first, the
	;inner's over the last, its two ends, on the axis's +z side if right
	(enum-bind +block block wide deep cut)
	(defq c cut h (* deep +double_2) w (if right wide (neg wide))
		in (if right (neg c) c))
	(if (= j 0)
		(list (list +double_0 (+ w in)) (list c w))
		(list (list (- h c) w) (list h (+ w in)))))

(defun block-side (block j a right id)
	; (block-side block j a right id) -> node
	;storey j's bay of a side wall from a round, on the +z side if right: a
	;chamfer the first's and last's, else the wall, of ports or what the block's
	;sides are
	(enum-bind +block block floors wide deep long ni thick walls sides wall_cuts)
	(defq a1 (+ a (/ long (n2d ni))))
	(cond
		((or (= j 0) (= j (dec floors)))
			(bind '(p1 p2) (block-chamfer block j right))
			(defq am (* (+ a a1) +double_1/2))
			(block-node :wall (block-plate :chamfer a am p1 p2 thick +kind_hull id wide deep deep)
				(block-plate :chamfer am a1 p1 p2 thick +kind_hull id wide deep deep)))
		(:t (bind '(y0 y1) (elem-get walls j))
			(defq z (if right (- wide thick) (neg wide)))
			(apply (const block-node) (cat '(:wall)
				(block-panels :side (doubles a y0 z) (doubles a1 y1 (+ z thick)) sides id wall_cuts wide deep))))))

(defun block-end (block j col x0 x1 more kind id)
	; (block-end block j col x0 x1 more kind id) -> node
	;storey j's bay of a bulkhead from x0 to x1, its column col across, of
	;the block or its collar, so much more each way, of a kind: square, but the
	;corner of the first and last storeys under a chamfer, a gusset
	;filling it and a box over it
	(enum-bind +block block floors wide deep cut nj walls)
	(defq c cut mid deep wide (+ wide more) deep (+ deep more) ylo (- mid deep) yhi (+ mid deep)
		bay (/ (- (* wide +double_2) (* c +double_2)) (n2d (- nj 2)))
		z0 (if (= col 0) (neg wide) (+ (neg wide) c (* (n2d (dec col)) bay)))
		z1 (if (or (= col 0) (= col (dec nj))) (+ z0 c) (+ z0 bay))
		y0 (if (= j 0) ylo (first (elem-get walls j)))
		y1 (if (= j (dec floors)) yhi (second (elem-get walls j)))
		corner (and (or (= col 0) (= col (dec nj))) (or (= j 0) (= j (dec floors)))))
	(cond
		(corner
			(defq box (if (= j 0)
					(list (doubles x0 (+ ylo c) z0) (doubles x1 y1 z1))
					(list (doubles x0 y0 z0) (doubles x1 (- yhi c) z1))))
			(block-node :wall (block-gusset x0 x1 (if (= j 0) (+ ylo c) (- yhi c)) (if (= col 0) z1 z0) c (/= j 0) (/= col 0) id wide deep)
				(block-leaf :end (first box) (second box) +kind_hull id wide deep)))
		((block-node :wall (block-leaf :end (doubles x0 y0 z0) (doubles x1 y1 z1) kind id wide deep)))))

(defun block-walls (block j x0 x1 id)
	; (block-walls block j x0 x1 id) -> (node ...)
	;storey j's bays of wall of the section from x0 to x1 numbered id,
	;round it as the library has them: along the far side from x0, down
	;the far end, back along the near side and up the near end; the sides
	;(block-side), the far end a bulkhead, the near the collar,
	;(block-end)
	(task-slice)
	(enum-bind +block block long ni nj thick collar more end)
	(defq bay (/ long (n2d ni)))
	(map! (lambda ()
			(defq c (!))
			(cond
				((< c ni)
					(block-side block j (+ x0 (* (n2d c) bay)) :t id))
				((< c (+ ni nj))
					(block-end block j (- (+ ni nj -1) c) (- x1 thick) x1 +double_0 end id))
				((< c (+ ni ni nj))
					(block-side block j (- x1 (* (n2d (- c ni nj -1)) bay)) :nil id))
				(:t (block-end block j (- c ni ni nj) x0 (+ x0 collar) more +kind_hull id))))
		'() 0 (* 2 (+ ni nj))))

(defun block-bays (block j x0 id)
	; (block-bays block j x0 id) -> (node ...)
	;storey j's floor, a bay square each, x the faster, of the section from
	;x0 numbered id: the outer face the first's, the inner the last's, a
	;corner square of either under a chamfer a rod hidden in it; and if
	;the block is furnished what stands on it, up to the floor over it, and
	;the light under it
	(task-slice)
	(enum-bind +block block floors wide deep long ni nj thick tops collar hull_cuts fit strip deck)
	(defq bay_x (/ long (n2d ni)) bay_z (/ (* +double_2 wide) (n2d nj)) y1 (elem-get tops j) y0 (- y1 thick)
		under (or (= j 0) (= j (dec floors))))
	(map! (lambda ()
			(defq col (/ (!) ni) i (% (!) ni) a (+ x0 (* (n2d i) bay_x)) a1 (+ a bay_x)
				b (+ (neg wide) (* (n2d col) bay_z)) b1 (+ b bay_z))
			(cond
				((and under (or (= col 0) (= col (dec nj))))
					(bind '(p1 p2) (block-chamfer block j (/= col 0)))
					(defq y (* (+ (first p1) (first p2)) +double_1/2) z (* (+ (second p1) (second p2)) +double_1/2)
						in (* thick (const (n2d 0.35))) r (* thick (const (n2d 0.15))))
					(setq y (+ y (if (= j 0) in (neg in))) z (+ z (if (= col 0) in (neg in))))
					(block-node :floor (block-leaf :rod (doubles a (- y r) (- z r)) (doubles a1 (+ y r) (+ z r)) +kind_hull id wide deep)))
				(:t ;a deck short of the side walls
					(unless under
						(if (= col 0) (setq b (+ b thick)))
						(if (= col (dec nj)) (setq b1 (- b1 thick))))
					(apply (const block-node) (cat '(:floor)
						(if (and deck (not under)) (list (deck (doubles a y0 b) (doubles a1 y1 b1) id))
							(block-panels (if under :shell :deck) (doubles a y0 b) (doubles a1 y1 b1) (if (and fit (not under)) (n2d +face_white) +kind_hull) id (if under hull_cuts '(1 1 1)) wide deep))
						;the room over it, in from the ends' bulkheads; none over
						;the inner face, nor beside it under a chamfer
						(if (and fit (< j (dec floors)) (nand (= j (- floors 2)) (or (= col 0) (= col (dec nj)))))
							(fit j i col ni nj (doubles (if (= i 0) (+ a (max collar thick)) a) y1 b)
								(doubles (if (= i (dec ni)) (- a1 thick) a1) (- (elem-get tops (inc j)) thick) b1) id) '())
						(if (and strip (> j 0) (or under (not deck))) (list (strip (doubles a y0 b) (doubles a1 y1 b1) id)) '()))))))
		'() 0 (* ni nj)))

(defun block-make (ni nj wide deep long thick decks collar more sides wall_cuts hull_cuts &optional fit strip deck end)
	; (block-make ni nj wide deep long thick decks collar more sides wall_cuts hull_cuts [fit strip deck end]) -> block
	;a block of hull, +block, decks the tops of the decks between its
	;chamfers, up from its lower face, if any: a storey under each, one
	;over them and the chamfers' two. Its chamfer is a bay across, or its
	;floors' leaves and its chamfers' would not meet
	(defq high (* +double_2 deep) cut (/ (* +double_2 wide) (n2d nj)) tops (cat (list thick) decks (list (- high cut) high))
		ends (cat (list +double_0 cut) decks (list (- high cut) high)))
	(list ni nj (length tops) wide deep cut long thick tops (map (const list) (most ends) (rest ends))
		collar more sides wall_cuts hull_cuts fit strip deck :nil (ifn end +kind_hull)))

(defun block-make-of (make ni nj wide deep long thick)
	; (block-make-of make ni nj wide deep long thick) -> block
	;a block of one storey and of no decks, its bays' leaves and those of
	;the walls round them what (make block x0 id) says, a flat thing, a
	;floor so thick
	(list ni nj 1 wide deep (* thick +double_1/20) long thick (list thick) (list (list +double_0 (* deep +double_2)))
		+double_0 +double_0 +kind_hull :nil :nil :nil :nil :nil make +kind_hull))

(defun block-long (block)
	; (block-long block) -> double
	(elem-get block +block_long))

(defun block-box (block x0)
	; (block-box block x0) -> (lo hi)
	;the box of a block from x0 along, but for its collar
	(enum-bind +block block wide deep long)
	(list (doubles x0 +double_0 (neg wide)) (doubles (+ x0 long) (* +double_2 deep) wide)))

(defun block-building (block x0 id)
	; (block-building block x0 id) -> (node ...)
	;the storeys of a block as a building, from x0 along, of the number id
	(defq x1 (+ x0 (elem-get block +block_long)))
	(map! (# (list :storey '() 0 :nil :nil (cat (block-walls block (!) x0 x1 id) (block-bays block (!) x0 id)))) '() 0 (elem-get block +block_floors)))

(defun block-storeys (block x0 id)
	; (block-storeys block x0 id) -> (node ...)
	;a block's storeys, from x0 along, of the number id
	((ifn (elem-get block +block_make) block-building) block x0 id))

(defun block-cuts (block x0)
	; (block-cuts block x0) -> cuts
	;how a block from x0 along is cut into storeys and bays, for
	;(wreck-tree)
	(enum-bind +block block ni nj floors wide long thick tops)
	(defq bay_x (/ long (n2d ni)) bay_z (/ (* +double_2 wide) (n2d nj)) n (* ni nj))
	(list floors (* 2 (+ ni nj))
		(map! (lambda ()
				(defq c (% (!) n) a (+ x0 (* (n2d (% c ni)) bay_x)) b (+ (neg wide) (* (n2d (/ c ni)) bay_z)))
				(list (doubles (+ a (* bay_x +double_1/2)) (- (elem-get tops (/ (!) n)) (* thick +double_1/2)) (+ b (* bay_z +double_1/2)))
					(doubles bay_x thick bay_z) (doubles a b)))
			'() 0 (* floors n))
		ni nj))

(defun block-seen (storeys)
	; (block-seen storeys) -> ((key inst) ...)
	;the leaves of a block's storeys that are seen while it is whole, each
	;with its shape's key
	(defq insts (list))
	(each (lambda (storey)
			(each (lambda (sec)
					(task-slice)
					(each (lambda (leaf)
							(unless (find (elem-get leaf +built_name) +block_inside) (push insts (elem-get leaf +built_leaf_link))))
						(elem-get sec +built_parts)))
				(elem-get storey +built_parts)))
		storeys)
	insts)

(defun block-look (storeys ways)
	; (block-look storeys ways) -> ((key (inst ...)) ...)
	;how a block is drawn while it is whole, by the leaves of it that are
	;seen, (block-seen), those of each shape together, its panels joined
	;along ways, (wreck-join)
	(defq look (list))
	(each (lambda ((key inst))
			(unless (defq of (some (# (if (eql (first %0) key) %0)) look)) (push look (setq of (list key (list)))))
			(push (second of) inst))
		(block-seen storeys))
	(map (lambda ((key insts)) (list key (if (eql key +block_key) (wreck-join insts ways) insts))) look))

(defun look-floats (look)
	; (look-floats look) -> ((key floats) ...)
	;a block's look, (block-look), as a tree is given it
	(map (lambda ((key insts)) (list key (nums-convert (apply (const cat) insts) (floats)))) look))

;module
(export-symbols '(+block_key block-leaf block-node block-plate block-long block-box block-leaf-mesh block-make block-make-of block-building block-storeys block-cuts block-seen block-look look-floats))
(env-pop)
