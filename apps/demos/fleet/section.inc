;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the sections of the ring as what can be wrecked, lib/wreck/:
; each a building of its own, all in the one frame, the ring laid out
; flat, x the way round it at its outer face, metres, from where the
; first section starts, y up toward the hub from its outer face, z along
; the axis, its middle at z 0; section k from x k (section-long) to the
; next. Their vertex shader, ./section_vertex.shader, bends the frame
; back round onto the ring as it turns, so each piece is drawn on the
; curve, standing or thrown, and down in the frame is out from the axis,
; as the turn pulls.
;
; The ring is made of these and nothing else: whole or broken, seen, in
; the sun's maps or met, all is of its leaves' instances, so a section
; hit looks as it did but where it is gone. Whole it is drawn by fewer,
; (section-look), those that could be seen, joined where they are in line
; along the axis; and it is met by a hull of
; the same, (section-solids).
;
; Its hull an octagon, its corners chamfered, ports down its side walls, and its
; bulkhead collar where it starts. Its storeys: the outer face, its
; chamfers the walls, then two decks, the side walls theirs, then the
; inner face, its chamfers the walls; the ends of each the bulkheads, the
; collar at its start. Each bay of a wall one leaf, each bay square of a
; floor one, boxes of the one mesh, (section-leaf-mesh), the chamfers
; plates turned; a floor's corner squares under a chamfer each a rod
; hidden in it, there to be held as the library has a floor; lit as the
; station's hull is, ./station_lit.shader, its panels laid as there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/quaternion.inc")
(import "apps/demos/fleet/station.inc")
(import "lib/wreck/tree.inc")
(import "lib/wreck/wreck.inc")

;module
(env-push)

;its outer face's radius, its length round there and the ring's, half
;its width along the axis, its height; the bays round it and across it,
;how long and wide each is, a chamfer as wide as a bay across; how thick
;a wall and a floor, and a plate that fills a corner of a bulkhead; how
;many storeys and the top of each one's floor, and where its walls go
;from and to; how many panels a bay of a wall of ports and of the outer
;and inner faces is cut into each way, the station's paint's, a port
;panel half a storey high, a hull's +hull_round across; the collar, how much bigger and how long round the outer
;face, the station's at the ring's middle
(defq +section_out (+ +ring_radius +ring_half_deep)
	+section_long (/ (* +double_2pi +section_out) (n2d +ring_sections))
	+section_half_wide +ring_half_wide +section_high (* +double_2 +ring_half_deep)
	+section_ni 18 +section_nj 10 +section_bay_x (/ +section_long (n2d +section_ni))
	+section_bay_z (/ (* +double_2 +section_half_wide) (n2d +section_nj)) +section_thick (n2d 0.6) +section_fill +double_6
	+section_round (* +double_2pi +section_out) +section_z0 (neg +section_half_wide)
	+section_floors 4 +section_perim (* 2 (+ +section_ni +section_nj)) +section_n (* +section_ni +section_nj)
	+section_tops `'(,+section_thick ,(* +section_high +double_1/2) ,(- +section_high +ring_chamfer) ,+section_high)
	+section_walls `'((,+double_0 ,+ring_chamfer) (,+ring_chamfer ,(* +section_high +double_1/2))
		(,(* +section_high +double_1/2) ,(- +section_high +ring_chamfer)) (,(- +section_high +ring_chamfer) ,+section_high))
	+section_wall_cuts ''(3 2 1) +section_hull_cuts ''(2 1 2)
	+section_collar (* +collar_long (/ +section_out +ring_radius))
	;how far round what is near a place may be laid out from it, one near
	;the start of the ring's frame, one near its end, any other
	+section_ahead `'(,+double_0 ,+section_round) +section_behind `'(,+double_0 ,(neg +section_round)) +section_here `'(,+double_0)
;its kind, and what its leaves are of; how far out under its outer face
	;a thing goes before it is let go of, how long a piece a missile flies
	;past, and the turn's pull at its outer face
	+section_kind +double_1 +section_key "panel"
	;the leaves none of which is seen while it is whole; and how much of
	;it round is one solid of its hull, two bays, 9 cm off its curve
	+section_inside ''(:deck :rod) +section_solid (* +section_bay_x +double_2)
	+section_lost (n2d 600) +section_small +double_3
	+section_gravity (doubles +double_0 (neg (* +ring_turn +ring_turn +section_out)) +double_0))

;the bays of a section's inner face under its spoke, numbered as its
;cells are, (:anchors): those its width round, at the inner face, and its
;depth along the axis cover
(defun section-spoke-cells ()
	; (section-spoke-cells) -> (p ...)
	(defq half (/ (* +spoke_wide +double_1/2 +section_out) (- +section_out +section_high)) mid (* +section_long +double_1/2)
		deep (* +spoke_deep +double_1/2) base (+ (* +section_perim +section_floors) (* (dec +section_floors) +section_n))
		i0 (n2i (floor (/ (- mid half) +section_bay_x))) i1 (n2i (floor (/ (+ mid half) +section_bay_x)))
		l0 (n2i (floor (/ (- (neg deep) +section_z0) +section_bay_z))) l1 (n2i (floor (/ (- deep +section_z0) +section_bay_z)))
		out (list))
	(times (- (inc l1) l0)
		(defq l (+ l0 (!)))
		(times (- (inc i1) i0) (push out (+ base (* l +section_ni) i0 (!)))))
	out)
(defq +section_spoke `',(section-spoke-cells))

(defun section-leaf-mesh ()
	; (section-leaf-mesh) -> floats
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

(defun section-leaf (name lo hi kind id &optional wide deep)
	; (section-leaf name lo hi kind id [wide deep]) -> node
	;a leaf of the tree, a box from lo to hi of the one shape, of a kind of
	;the station's pixel shader's, of the section numbered id; and the half
	;width and depth of the hull it is of, the ring's or its collar's, and
	;its turn as it stood about x, (qx qw), as its vertex shader lays its
	;panels, ./section_vertex.shader
	(list name '() 0 lo hi '() '() (list +section_key (wreck-inst lo (quat-unity) (nums-sub hi lo) kind id lo
		(ifn wide +ring_half_wide) (ifn deep +ring_half_deep) +double_0 +double_1))))

(defun section-plate (name x0 x1 p1 p2 thick kind id &optional wide deep)
	; (section-plate name x0 x1 p1 p2 thick kind id [wide deep]) -> node
	;a leaf of the tree, a plate from x0 to x1 whose outer face goes from p1
	;to p2, each (y z), so thick in toward the hull's middle, turned about
	;x: a chamfer, or what fills a corner of a bulkhead under one
	(bind '(y1 z1) p1)
	(bind '(y2 z2) p2)
	(defq dy (- y2 y1) dz (- z2 z1) wide_p (sqrt (+ (* dy dy) (* dz dz))) uy (/ dy wide_p) uz (/ dz wide_p))
	;in toward the middle, the way the turn takes y, else the other way
	(when (< (+ (* uz (- +ring_half_deep y1)) (* uy z1)) +double_0)
		(setq y1 y2 z1 z2 uy (neg uy) uz (neg uz)))
	;its corners across, the turn taking z along it and y in
	(defq q (quat-axis-angle (const (doubles +double_1 +double_0 +double_0)) (atan2 (neg uy) uz))
		ys (list y1 (+ y1 (* uy wide_p)) (+ y1 (* uz thick)) (+ y1 (* uy wide_p) (* uz thick)))
		zs (list z1 (+ z1 (* uz wide_p)) (- z1 (* uy thick)) (- (+ z1 (* uz wide_p)) (* uy thick))))
	(list name '() 0 (doubles x0 (reduce min ys) (reduce min zs)) (doubles x1 (reduce max ys) (reduce max zs)) '() '()
		(list +section_key (wreck-inst (doubles x0 y1 z1) q (doubles (- x1 x0) thick wide_p) kind id (doubles x0 y1 z1)
			(ifn wide +ring_half_wide) (ifn deep +ring_half_deep) (second q) (first q)))))

(defun section-panels (name lo hi kind id cuts)
	; (section-panels name lo hi kind id (nx ny nz)) -> (node ...)
	;the leaves of a box from lo to hi cut into so many panels each way, of
	;the station's paint, (section-leaf)
	(bind '(nx ny nz) cuts)
	(defq size (nums-div (nums-sub hi lo) (doubles (n2d nx) (n2d ny) (n2d nz))))
	(map! (lambda ()
			(defq i (!) a (nums-add lo (nums-mul size (doubles (n2d (% i nx)) (n2d (% (/ i nx) ny)) (n2d (/ i (* nx ny)))))))
			(section-leaf name a (nums-add a size) kind id))
		'() 0 (* nx ny nz)))

(defun section-node (name &rest leaves)
	; (section-node name leaf ...) -> node
	;a section of the tree of its leaves, nothing hiding a face of it
	(defq lo (elem-get (first leaves) +built_lo) hi (elem-get (first leaves) +built_hi))
	(each (# (setq lo (nums-min lo (elem-get %0 +built_lo)) hi (nums-max hi (elem-get %0 +built_hi)))) leaves)
	(list name '() 0 lo hi leaves '() (map (lambda (&ignore) (nums -1 -1 -1 -1 -1 -1)) leaves)))

(defun section-chamfer (j right)
	; (section-chamfer j right) -> ((y z) (y z))
	;the chamfer a wall of storey j is, the outer's under the first, the
	;inner's over the last, its two ends, on the axis's +z side if right
	(defq c +ring_chamfer h +section_high w (if right +section_half_wide (neg +section_half_wide))
		in (if right (neg c) c))
	(if (= j 0)
		(list (list +double_0 (+ w in)) (list c w))
		(list (list (- h c) w) (list h (+ w in)))))

(defun section-side (j a right id)
	; (section-side j a right id) -> node
	;storey j's bay of a side wall from a round, on the +z side if right: a
	;chamfer the first's and last's, else the wall of ports
	(defq a1 (+ a +section_bay_x))
	(cond
		((or (= j 0) (= j (dec +section_floors)))
			(bind '(p1 p2) (section-chamfer j right))
			(defq am (* (+ a a1) +double_1/2))
			(section-node :wall (section-plate :chamfer a am p1 p2 +section_thick +kind_hull id)
				(section-plate :chamfer am a1 p1 p2 +section_thick +kind_hull id)))
		(:t (bind '(y0 y1) (elem-get +section_walls j))
			(defq z (if right (- +section_half_wide +section_thick) +section_z0))
			(apply (const section-node) (cat '(:wall)
				(section-panels :side (doubles a y0 z) (doubles a1 y1 (+ z +section_thick)) +kind_windows id +section_wall_cuts))))))

(defun section-end (j col x0 x1 wide deep id)
	; (section-end j col x0 x1 wide deep id) -> node
	;storey j's bay of a bulkhead from x0 to x1, its column col across, of
	;a hull so wide and deep, the ring's or its collar's: square, but the
	;corner of the first and last storeys under a chamfer, a plate filling
	;it and a box over it
	(defq c +ring_chamfer mid (* +section_high +double_1/2) ylo (- mid deep) yhi (+ mid deep)
		bay (/ (- (* wide +double_2) (* c +double_2)) (n2d (- +section_nj 2)))
		z0 (if (= col 0) (neg wide) (+ (neg wide) c (* (n2d (dec col)) bay)))
		z1 (if (or (= col 0) (= col (dec +section_nj))) (+ z0 c) (+ z0 bay))
		y0 (if (= j 0) ylo (first (elem-get +section_walls j)))
		y1 (if (= j (dec +section_floors)) yhi (second (elem-get +section_walls j)))
		corner (and (or (= col 0) (= col (dec +section_nj))) (or (= j 0) (= j (dec +section_floors)))))
	(cond
		(corner
			(defq out (if (= col 0) z0 z1) in (if (= col 0) z1 z0)
				p1 (if (= j 0) (list ylo in) (list (- yhi c) out)) p2 (if (= j 0) (list (+ ylo c) out) (list yhi in))
				box (if (= j 0)
					(list (doubles x0 (+ ylo c) z0) (doubles x1 y1 z1))
					(list (doubles x0 y0 z0) (doubles x1 (- yhi c) z1))))
			(section-node :wall (section-plate :fill x0 x1 p1 p2 +section_fill +kind_hull id wide deep)
				(section-leaf :end (first box) (second box) +kind_hull id wide deep)))
		((section-node :wall (section-leaf :end (doubles x0 y0 z0) (doubles x1 y1 z1) +kind_hull id wide deep)))))

(defun section-walls (j x0 x1 id)
	; (section-walls j x0 x1 id) -> (node ...)
	;storey j's bays of wall of the section from x0 to x1 numbered id,
	;round it as the library has them: along the far side from x0, down
	;the far end, back along the near side and up the near end; the sides
	;(section-side), the far end a bulkhead, the near the collar,
	;(section-end)
	(map! (lambda ()
			(defq c (!))
			(cond
				((< c +section_ni)
					(section-side j (+ x0 (* (n2d c) +section_bay_x)) :t id))
				((< c (const (+ +section_ni +section_nj)))
					(section-end j (- (const (+ +section_ni +section_nj -1)) c) (- x1 +section_thick) x1
						+ring_half_wide +ring_half_deep id))
				((< c (const (+ +section_ni +section_ni +section_nj)))
					(section-side j (- x1 (* (n2d (- c +section_ni +section_nj -1)) +section_bay_x)) :nil id))
				(:t (section-end j (- c +section_ni +section_ni +section_nj) x0 (+ x0 +section_collar)
					(+ +ring_half_wide +collar_more) (+ +ring_half_deep +collar_more) id))))
		'() 0 +section_perim))

(defun section-bays (j x0 id)
	; (section-bays j x0 id) -> (node ...)
	;storey j's floor, a bay square each, x the faster, of the section from
	;x0 numbered id: the outer face the first's, the inner the last's, a
	;corner square of either under a chamfer a rod hidden in it
	(defq y1 (elem-get +section_tops j) y0 (- y1 +section_thick)
		under (or (= j 0) (= j (dec +section_floors))))
	(map! (lambda ()
			(defq col (/ (!) +section_ni) a (+ x0 (* (n2d (% (!) +section_ni)) +section_bay_x)) a1 (+ a +section_bay_x)
				b (+ +section_z0 (* (n2d col) +section_bay_z)) b1 (+ b +section_bay_z))
			(cond
				((and under (or (= col 0) (= col (dec +section_nj))))
					(bind '(p1 p2) (section-chamfer j (/= col 0)))
					(defq y (* (+ (first p1) (first p2)) +double_1/2) z (* (+ (second p1) (second p2)) +double_1/2)
						in (* +section_thick (const (n2d 0.35))) r (* +section_thick (const (n2d 0.15))))
					(setq y (+ y (if (= j 0) in (neg in))) z (+ z (if (= col 0) in (neg in))))
					(section-node :floor (section-leaf :rod (doubles a (- y r) (- z r)) (doubles a1 (+ y r) (+ z r)) +kind_hull id)))
				(:t ;a deck short of the side walls
					(unless under
						(if (= col 0) (setq b (+ b +section_thick)))
						(if (= col (dec +section_nj)) (setq b1 (- b1 +section_thick))))
					(apply (const section-node) (cat '(:floor)
						(section-panels (if under :shell :deck) (doubles a y0 b) (doubles a1 y1 b1) +kind_hull id (if under +section_hull_cuts '(1 1 1))))))))
		'() 0 +section_n))

(defun section-storeys (k)
	; (section-storeys k) -> (node ...)
	;section k's storeys, its number one more than k, from x0 round to x1
	(defq id (n2d (inc k)) x0 (* (n2d k) +section_long) x1 (+ x0 +section_long))
	(map! (# (list :storey '() 0 :nil :nil (cat (section-walls (!) x0 x1 id) (section-bays (!) x0 id)))) '() 0 +section_floors))

(defun section-world (at frame angle)
	; (section-world at frame angle) -> doubles
	;a place in the ring's frame in the world, frame the station's, (x y
	;z), angle how far the ring has turned now
	(bind '(x y z) frame)
	(defq a (+ angle (/ (first at) +section_out)) r (- +section_out (second at)))
	(nums-add (nums-add (nums-scale x (* r (cos a))) (nums-scale y (* r (sin a)))) (nums-scale z (third at))))

(defun section-look ()
	; (section-look) -> (inst ...)
	;the first section of the ring as it is drawn while it is whole: its
	;leaves that are seen then, joined, (wreck-join), along the axis alone:
	;round it they bend, and up it a wall's narrow as they go in, so one as
	;tall as two would have its paint laid a hair off theirs
	(defq insts (list))
	(each (lambda (storey)
			(each (lambda (sec)
					(each (lambda (leaf)
							(unless (find (elem-get leaf +built_name) +section_inside) (push insts (second (elem-get leaf +built_leaf_link)))))
						(elem-get sec +built_parts)))
				(elem-get storey +built_parts)))
		(section-storeys 0))
	(wreck-join insts '(2)))

(defun section-solids (look)
	; (section-solids look) -> (doubles ...)
	;the first section as what may be met, for a hull, lib/physics/hull.inc:
	;the triangles of its look, (section-look), bent round as they are
	;drawn, in the station's frame with the ring not turned, those of each
	;+section_solid round together, and its collar's
	(defq solids (map! (const list) '() 0 (const (+ 1 (n2i (ceil (/ +section_long +section_solid)))))))
	(each (lambda (inst)
			(defq at (slice inst +inst_at_first (const (inc +inst_at_last))) dims (slice inst +inst_dims_first (const (inc +inst_dims_last))) spin (wreck-inst-turn inst)
				corners (map! (lambda ()
					(section-world (nums-add at (quat-vec3-rot spin (nums-mul dims (doubles (n2d (logand (!) 1)) (n2d (logand (>> (!) 1) 1)) (n2d (>> (!) 2))))))
						(const `'(,+station_x ,+station_y ,+station_z)) +double_0)) '() 0 8)
				k (if (> (elem-get inst +inst_u0) +ring_half_wide) 0
					(inc (n2i (floor (/ (+ (first at) (* (first dims) +double_1/2)) +section_solid))))))
			(each (# (push (elem-get solids k) (elem-get corners %0)))
				'(0 2 6 0 6 4 1 3 7 1 7 5 0 1 5 0 5 4 2 3 7 2 7 6 0 1 3 0 3 2 4 5 7 4 7 6)))
		look)
	(map (# (apply (const cat) %0)) (filter (const nempty?) solids)))

(defun section-tree (k look)
	; (section-tree k look) -> (mass (keys names sheets masses snames))
	;section k's mass and its tree made flat, (wreck-tree), how it is cut
	;into storeys and bays, nothing of it seen far off as its own, and as
	;it is drawn while whole: look, the first's, so far round
	(defq id (n2d (inc k)) x0 (* (n2d k) +section_long) x1 (+ x0 +section_long) on (fill (doubles) +inst_size +double_0))
	(elem-set on +inst_x x0) (elem-set on +inst_ux x0) (elem-set on +inst_id (n2d k))
	(bind '(keys names masses snames) (wreck-tree
		(list (list :mass '() 0 :nil :nil (section-storeys k)))
		(list (list +section_floors +section_perim
			(map! (lambda ()
					(defq c (% (!) +section_n) j (/ (!) +section_n)
						a (+ x0 (* (n2d (% c +section_ni)) +section_bay_x)) b (+ +section_z0 (* (n2d (/ c +section_ni)) +section_bay_z)))
					(list (doubles (+ a (* +section_bay_x +double_1/2)) (- (elem-get +section_tops j) (* +section_thick +double_1/2))
							(+ b (* +section_bay_z +double_1/2)))
						(doubles +section_bay_x +section_thick +section_bay_z) (doubles a b)))
				'() 0 (* +section_floors +section_n))
			+section_ni +section_nj))))
	(each (# (push %0 (floats) (list (list +section_key (nums-convert (apply (const cat) (map (# (nums-add %0 on)) look)) (floats)))))) masses)
	(list (list x0 +section_z0 x1 +section_half_wide +double_0 +section_high +section_kind id)
		(list keys names '() masses snames)))

(defun section-pull (p v)
	; (section-pull p v) -> acceleration
	;what the ring's turn pulls a thing in the frame with: out from the
	;axis, the turn's speed squared and as far out, and across the way it
	;moves, Coriolis, twice the turn's speed; the frame's x round with the
	;turn, y in toward the axis
	(doubles (* (const (* +double_2 +ring_turn)) (second v))
		(neg (+ (* (const (* +ring_turn +ring_turn)) (- +section_out (second p))) (* (const (* +double_2 +ring_turn)) (first v))))
		+double_0))

(defclass Section-wreck (render files ids mesh look) (Wreck render ids (first files) (exec `(lambda (key) ,mesh)))
	; (Section-wreck render files ids mesh look) -> wreck
	;the sections of the ring, their leaves all of the one mesh, made live
	;by (:build), each while whole drawn as look, (section-look)
	(def this :look look)

	(defmethod :aim_small () +section_small)

	(defmethod :anchors (mass)
		; (. ring :anchors mass) -> (p ...)
		;the cells of a section held from outside it, by the joined rule as
		;in space: its inner face's bays under its spoke, +section_spoke,
		;and each wall cell of its ends whose fellow across the joint, the
		;next section's the same way round, stands
		(bind '(perim floors wcells & ni nj d &ignore) mass)
		(defq masses (get :masses this) out (cat +section_spoke)
			prev (third (elem-get masses (% (+ d +ring_sections -1) +ring_sections)))
			next (third (elem-get masses (% (inc d) +ring_sections))))
		(times floors
			(defq row (* (!) perim))
			(times nj
				;the far end's column col from z1 down, the near end's up
				(defq far (+ row ni nj -1 (neg (!))) near (+ row ni ni nj (!)))
				(if (/= (elem-get prev far) -1) (push out near))
				(if (/= (elem-get next near) -1) (push out far))))
		out)

	(defmethod :stands (p r hit)
		; (. ring :stands p r hit) -> ((depth way loose) ...)
		;what is there of the sections hit, by their numbers, within r of a
		;place in the ring's frame, how deep and which way from the place,
		;and is it loose, both ways round the ring: their parts standing, and
		;wherever they are the pieces broken off, but one flying
		(defq world (get :world this) recs (get :recs this) x (first p) out (list))
		(each (lambda (dx)
				(each (lambda ((thing depth way))
						(cond
							((defq mass (elem-get (elem-get recs thing) +rec_mass))
								(if (find (elem-get mass +mass_det) hit) (push out (list depth way :nil))))
							((. world :asleep? thing) (push out (list depth way :t)))))
					(. world :near (nums-add p (doubles dx +double_0 +double_0)) r (get :loose_types this))))
			(cond
				((< x r) +section_ahead)
				((> x (- +section_round r)) +section_behind)
				(+section_here)))
		out)

	(defmethod :meets (from way far in)
		; (. ring :meets from way far in) -> :nil | along
		;how far along a way in the ring's frame a shot first meets a piece
		;broken off, or a part standing, but one of those only from in on,
		;where it comes into what was the hull of a section hit, :nil if it
		;does not: a part is met as its box, fuller at a chamfer than it is
		(defq world (get :world this) types (get :loose_types this) hit (. world :cast from way far +double_0 types))
		(cond
			((not hit) :nil)
			((not (elem-get (elem-get (get :recs this) (first hit)) +rec_mass)) (second hit))
			((not in) :nil)
			((>= (second hit) in) (second hit))
			((defq hit (. world :cast (nums-add from (nums-scale way in)) way (- far in) +double_0 types)) (+ in (second hit)))))

	(defmethod :build ()
		; (. ring :build) -> ring
		;each section's tree made live, (section-tree): no floor, its ground
		;its outer face, nothing made of it, each thing let go of
		;+section_lost out past it, pulled as the turn pulls, (section-pull)
		(. this :floor :nil +section_lost)
		(. this :gravity +section_gravity (const section-pull))
		(times +ring_sections
			(bind '(mass tree) (section-tree (!) (get :look this)))
			(. this :make-tree (list mass) tree))
		;to be drawn before the first step
		(. this :batches))
	)

(defun section-way (way at frame angle)
	; (section-way way at frame angle) -> doubles
	;a way in the ring's frame, at a place in it, in the world: round, in
	;toward the axis and along it there, (section-world)
	(bind '(x y z) frame)
	(bind '(wx wy wz) way)
	(defq a (+ angle (/ (first at) +section_out)) c (cos a) s (sin a))
	(nums-add (nums-add (nums-scale x (neg (+ (* wx s) (* wy c)))) (nums-scale y (- (* wx c) (* wy s)))) (nums-scale z wz)))

(defun section-frame (at frame angle &optional near)
	; (section-frame at frame angle [near]) -> doubles
	;a place in the world in the ring's frame, (section-world) undone, its
	;x once round from 0, or if near is given the x nearest it
	(bind '(x y z) frame)
	(defq px (nums-dot at x) py (nums-dot at y) a (- (atan2 py px) angle))
	(while (< a +double_0) (setq a (+ a +double_2pi)))
	(while (>= a +double_2pi) (setq a (- a +double_2pi)))
	(defq round (* a +section_out))
	(when near
		(while (> (- round near) (* +section_round +double_1/2)) (setq round (- round +section_round)))
		(while (< (- round near) (* +section_round +double_-1/2)) (setq round (+ round +section_round))))
	(doubles round (- +section_out (sqrt (+ (* px px) (* py py)))) (nums-dot at z)))

;module
(export-symbols '(section-leaf-mesh section-look section-solids section-world section-way section-frame +section_out +section_long +section_round +section_high))
(export-classes '(Section-wreck))
(env-pop)
