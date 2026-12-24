;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a vessel: a ship of any class, or a craft, as the list of its
; sections, each a block of hull, ./block.inc, furnished, ./fittings.inc,
; somewhere in the one frame, tapered or not along it, and with what
; stands on the outside of it, its extras: all of it leaves, so that a
; ship is made of its parts and of nothing else, and what is drawn of it,
; met of it, in the sun's maps and thrown out of it are the same parts.
;
; Its frame: x aft from its nose, y up, z across. A section is a mass of
; its own of lib/wreck/, held to those it touches by the parts of each
; that touch, (section-joints), and comes apart from them there: under a
; red collar, (vessel-collar), where two run on end to end, along a
; pylon, or where a tower stands.
;
; A leaf is a shape a unit across. Where it is and how it is tapered is
; in its instance, ./vessel.shader, in the numbers lib/wreck/ leaves to
; an app.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/fittings.inc")
(import "lib/math/vector.inc")
(import "apps/demos/fleet/frame.inc")

;a section: its block, where the middle of its front end is, its scales
;up and across at each of its bays' ends, :nil if it does not taper, and
;its extras, leaves about its own axis from its front end
(enums +sect 0
	(enum block at scales extras))
;a vessel's tree, (vessel-tree): its masses, one a section, the tree of
;them made flat, +wreck_tree, and what holds each to the next
(enums +vessel_tree 0
	(enum masses tree joints))

;module
(env-push)

;the way a section's place is told from its leaves', ./vessel.shader; the
;scales' steps and how many to a number, (vessel-pack); how near two
;parts are that touch; the shapes that taper with their section, the rest
;stood in it as they are, and those whose panels are laid by how they are
;turned; and the red collar at a joint, half of it on
;each side, how long that is, how far proud of the hull it is and how much
;further in it goes
(defq +way_check (doubles +double_1 (n2d 1.7) (n2d 2.3)) +scale_steps (n2d 2048) +scale_pack (n2d 4096)
	;a section as boxes, (section-parts): how many times as long as it is wide a
	;pole is, how much of a box may be waste, how short a length is no
	;length, metres, and how many at most
	+part_pole +double_8 +part_waste +double_1/5 +part_least +double_1/2 +parts_most 8
	+join_reach (n2d 0.3) +taper_keys `'(,+block_key :gusset :doorway :decking) +turned_keys `'(,+block_key :gusset)
	+vessel_kind +double_1
	+collar_half (n2d 1.5) +collar_proud (n2d 1.5) +collar_in +double_1/5
	;an octagon's chamfer, of its half width
	+octagon_cut (- +double_2 (sqrt +double_2)))

(defun vessel-pack ((up across))
	; (vessel-pack (up across)) -> double
	;two scales as one number, exact in a float
	(+ (* (floor (+ (* up +scale_steps) +double_1/2)) +scale_pack) (floor (+ (* across +scale_steps) +double_1/2))))

(defun vessel-section (block at &optional knots extras)
	; (vessel-section block at [knots extras]) -> section
	;a section, +sect, tapered by knots, ((x up across) ...), its scales up
	;and across there and straight between, or not
	(enum-bind +block block ni long)
	(list block at
		(if knots (map! (lambda ()
				(defq x (* long (/ (n2d (!)) (n2d ni))) to (ifn (some (# (if (<= x (first %0)) (!))) knots) (dec (length knots))) from (max 0 (dec to)))
				(defq x0 (first (elem-get knots from)) x1 (first (elem-get knots to)))
				(defq t (if (= from to) +double_0 (max +double_0 (min +double_1 (/ (- x x0) (- x1 x0))))))
				(map! (# (+ %0 (* t (- %1 %0)))) (list (elem-get knots from) (elem-get knots to)) 1 -1))
			'() 0 (inc ni)))
		(ifn extras '())))

(defun section-scales (section x)
	; (section-scales section x) -> (up across)
	;a section's scales so far along it, straight between its bays' ends
	(enum-bind +sect section block scales)
	(cond
		(scales
			(enum-bind +block block ni long)
			(defq f (max +double_0 (min (n2d ni) (/ (* x (n2d ni)) long))) i (min (dec ni) (n2i (floor (+ f (const (n2d 0.0001)))))) t (max +double_0 (- f (n2d i))))
			(map (# (+ %0 (* t (- %1 %0)))) (elem-get scales i) (elem-get scales (inc i))))
		(`(,+double_1 ,+double_1))))

(defun section-taper (section p)
	; (section-taper section p) -> doubles
	;a place in a section, from its axis, tapered
	(bind '(up across) (section-scales section (first p)))
	(doubles (first p) (* (second p) up) (* (third p) across)))

(defun leaf-corners (at turn size)
	; (leaf-corners at turn size) -> (doubles ...)
	;the corners of a box, its own first corner at at, x the fastest
	(map! (lambda ()
			(nums-add at (quat-vec3-rot turn (nums-mul size (doubles (n2d (logand (!) 1)) (n2d (logand (>> (!) 1) 1)) (n2d (>> (!) 2)))))))
		'() 0 8))

(defun corners-box (corners)
	; (corners-box corners) -> (lo hi)
	(list (reduce (const nums-min) corners) (reduce (const nums-max) corners)))

(defun section-leaf (section leaf mid id)
	; (section-leaf section leaf mid id) -> leaf
	;a leaf of a section's block, or an extra, its axis mid up the frame it
	;was made in, where it is in the vessel's frame, of the section
	;numbered id: the hull, its decks and its walls inside tapered, a
	;fitting only stood where that leaves its foot
	(enum-bind +sect section at scales)
	(enum-bind +built leaf name lo hi)
	(bind '(key inst) (elem-get leaf +built_leaf_link))
	(defq down (doubles +double_0 (neg mid) +double_0) stood (nums-add (slice inst +inst_at_first (const (inc +inst_at_last))) down)
		turn (wreck-inst-turn inst) size (slice inst +inst_dims_first (const (inc +inst_dims_last))) check (nums-dot at +way_check)
		own (doubles +double_0 check (const (vessel-pack (list +double_1 +double_1))) (const (vessel-pack (list +double_1 +double_1))))
		lo (nums-add lo down) hi (nums-add hi down) place stood)
	(cond
		;what stands on the outside of it is as it was made
		((or (eql name :extra) (not scales))
			(if (find key +turned_keys) (elem-set own 0 (* +double_2 (atan2 (second turn) (first turn))))))
		((find key +taper_keys)
			;as it stood not tapered, and the scales at its ends
			(defq x0 (first stood) s0 (section-scales section x0) s1 (section-scales section (+ x0 (first size)))
				corners (map (# (section-taper section %0)) (leaf-corners stood turn size)) mean (* (reduce (const +) (cat s0 s1)) +double_1/4))
			(bind '(lo_now hi_now) (corners-box corners))
			(setq lo lo_now hi hi_now place (section-taper section stood) size (nums-mul size (doubles +double_1 mean mean))
				own (doubles (* +double_2 (atan2 (second turn) (first turn))) check (vessel-pack s0) (vessel-pack s1))))
		(:t (defq foot (nums-scale (nums-add lo hi) +double_1/2))
			(elem-set foot 1 (second lo))
			(defq by (nums-sub (section-taper section foot) foot))
			(setq lo (nums-add lo by) hi (nums-add hi by) stood (nums-add stood by) place stood)))
	;as it was but for those, its fields in their order, +inst
	(list name '() 0 (nums-add lo at) (nums-add hi at) '() '() (list key
		(cat (nums-add place at) (doubles id) (slice inst +inst_turn_first (const (inc +inst_turn_last))) size
			(slice inst +inst_kind (const (inc +inst_kind))) stood (slice inst +inst_hide (const (inc +inst_hide))) own))))

(defun box-far (p lo hi)
	; (box-far p lo hi) -> double
	;how far a place is from a box, 0 in it
	(vec-dist p (nums-max lo (nums-min hi p))))

(defun section-nodes (section id)
	; (section-nodes section id) -> (storey ...)
	;the storeys of a section, of the number id, as (wreck-tree) takes
	;them, each extra a leaf of the bay it is nearest
	(enum-bind +sect section block extras)
	(defq mid (elem-get block +block_deep) cells (list)
		storeys (map (lambda (storey)
				(map (lambda (sec)
						(task-slice)
						(defq parts (map (# (section-leaf section %0 mid id)) (elem-get sec +built_parts)))
						(push cells (defq cell (list (elem-get sec +built_name) parts :nil :nil)))
						cell)
					(elem-get storey +built_parts)))
			(block-storeys block +double_0 id))
		box (lambda (cell)
			(defq parts (second cell))
			(elem-set cell 2 (reduce (# (nums-min %0 (elem-get %1 +built_lo))) parts (elem-get (first parts) +built_lo)))
			(elem-set cell 3 (reduce (# (nums-max %0 (elem-get %1 +built_hi))) parts (elem-get (first parts) +built_hi)))))
	(each (# (box %0)) cells)
	;by where the bays are, none of the extras in them yet
	(each (lambda ((cell leaf)) (push (second cell) leaf) (box cell))
		(map (lambda (extra)
				(task-slice)
				(defq leaf (section-leaf section extra +double_0 id) lo (elem-get leaf +built_lo) hi (elem-get leaf +built_hi)
					at (nums-scale (nums-add lo hi) +double_1/2) best :nil least +double_0)
				(each (lambda (cell)
						(bind '(name parts lo hi) cell)
						;the wider of two as near it, the hull's, not a rod in it
						(defq far (- (box-far at lo hi) (* (vec-dist lo hi) (const (n2d 0.01)))))
						(if (or (not best) (< far least)) (setq best cell least far)))
					cells)
				(list best leaf))
			extras))
	(map (lambda (storey)
			(list :storey '() 0 :nil :nil (map (lambda ((name parts lo hi))
				(list name '() 0 lo hi parts '() (map (const (lambda (&ignore) (nums -1 -1 -1 -1 -1 -1))) parts))) storey)))
		storeys))

(defun section-cuts (section)
	; (section-cuts section) -> cuts
	;how a section is cut into storeys and bays, (block-cuts), where it is
	(enum-bind +sect section block at)
	(bind '(floors perim bays ni nj) (block-cuts block +double_0))
	(defq down (doubles +double_0 (neg (elem-get block +block_deep)) +double_0))
	(list floors perim (map (lambda ((mid dims start))
			(defq half (nums-scale dims +double_1/2) mid (nums-add mid down))
			(bind '(lo hi) (corners-box (map (# (section-taper section %0)) (leaf-corners (nums-sub mid half) (const `',(quat-unity)) dims))))
			(list (nums-add at (nums-scale (nums-add lo hi) +double_1/2)) (nums-sub hi lo)
				(doubles (+ (first at) (first start)) (+ (third at) (second start)))))
		bays) ni nj))

(defun section-box (section)
	; (section-box section) -> (lo hi)
	;the box of a section's hull, but for its extras
	(enum-bind +sect section block at)
	(bind '(lo hi) (block-box block +double_0))
	(defq mid (doubles +double_0 (elem-get block +block_deep) +double_0))
	(list (nums-add at (nums-sub lo mid)) (nums-add at (nums-sub hi mid))))

(defun hull-solid (rings)
	; (hull-solid (ring ring)) -> doubles
	;a closed solid between two rings of as many places, its triangles, 3
	;numbers a corner, each faced out from its middle
	(bind '(a b) rings)
	(defq n (length a) mid (nums-scale (reduce (const nums-add) (cat a b)) (/ +double_1 (n2d (* 2 n)))) out (list)
		put (lambda (p q r)
			(if (< (nums-dot (vec-cross-3d (nums-sub q p) (nums-sub r p)) (nums-sub p mid)) +double_0)
				(push out p r q) (push out p q r))))
	(times n
		(defq i (!) j (% (inc i) n))
		(put (elem-get a i) (elem-get a j) (elem-get b j))
		(put (elem-get a i) (elem-get b j) (elem-get b i))
		(when (< 0 i (dec n))
			(put (first a) (elem-get a i) (elem-get a j))
			(put (first b) (elem-get b i) (elem-get b j))))
	(apply (const cat) out))

(defun section-solids-of (section)
	; (section-solids-of section) -> (runs extras)
	;a section as what may be met, closed solids, (hull-solid): its hull,
	;a run of it wherever its taper changes, and each of its extras' boxes
	(enum-bind +sect section block at scales extras)
	(enum-bind +block block ni wide deep cut long)
	(defq bay (/ long (n2d ni)) h (- deep cut) w (- wide cut) ends (list 0)
		around (list (list deep w) (list h wide) (list (neg h) wide) (list (neg deep) w) (list (neg deep) (neg w)) (list (neg h) (neg wide)) (list h (neg wide)) (list deep (neg w)))
		ring (lambda (i) (map (lambda ((y z)) (nums-add at (section-taper section (doubles (* bay (n2d i)) y z)))) around)))
	(if scales
		(each! (lambda ()
				(defq i (!))
				(if (some (# (> (abs (- (+ (elem-get (elem-get scales (dec i)) %0) (elem-get (elem-get scales (inc i)) %0)) (* +double_2 (elem-get (elem-get scales i) %0)))) (const (n2d 0.001)))) '(0 1))
					(push ends i)))
			'() 1 ni))
	(push ends ni)
	(list (map (# (hull-solid (list (ring %0) (ring %1)))) (most ends) (rest ends))
		(map (lambda (leaf)
				(defq inst (second (elem-get leaf +built_leaf_link)) c (leaf-corners (nums-add at (slice inst +inst_at_first (const (inc +inst_at_last)))) (wreck-inst-turn inst)
					(slice inst +inst_dims_first (const (inc +inst_dims_last)))))
				(hull-solid (list (map (# (elem-get c %0)) '(0 2 6 4)) (map (# (elem-get c %0)) '(1 3 7 5)))))
			extras)))

(defun vessel-solids (sections)
	; (vessel-solids sections) -> ((runs extras) ...)
	;each section's, (section-solids-of)
	(map (const section-solids-of) sections))

(defun boxes-slabs (all)
	; (boxes-slabs (box ...)) -> (box ...)
	;boxes, (lo hi), as as few along x as are not too empty, +part_waste, one
	;if that is about as full as they are, or one for each length that is
	;wider or narrower than the next
	(defq ends (list) volume (lambda ((lo hi &ignore)) (bind '(x y z) (nums-sub hi lo)) (* x y z))
		both (lambda ((alo ahi &ignore) (blo bhi &ignore)) (list (nums-min alo blo) (nums-max ahi bhi))))
	;what there is between each place along x one starts or ends and the next
	(each (# (push ends (first (first %0)) (first (second %0)))) all)
	(setq ends (reduce (# (if (or (empty? %0) (> (- %1 (last %0)) +part_least)) (push %0 %1) %0)) (sort ends (const -)) (list)))
	(defq slabs (list))
	(each (lambda (x0 x1)
			(defq mid (* (+ x0 x1) +double_1/2) in (filter (# (< (first (first %0)) mid (first (second %0)))) all))
			(when (nempty? in)
				(bind '((lx ly lz) (hx hy hz)) (reduce both in))
				(push slabs (list (defq lo (doubles x0 ly lz)) (defq hi (doubles x1 hy hz)) (volume (list lo hi))))))
		(most ends) (rest ends))
	;all of it no longer than +part_least, a wall across: the one of it all
	(if (empty? slabs) (push slabs (reduce both all)))
	;the two by each other that would be the fullest as one made so, each
	;with how much of it there really is, till that is too empty, or there
	;are few enough
	(while (and (> (length slabs) 1)
			(progn
				(defq ones (map (lambda (a b) (push (both a b) (+ (third a) (third b)))) (most slabs) (rest slabs))
					full (map (# (/ (third %0) (volume %0))) ones) most_full (reduce (const max) full) i (find most_full full))
				(or (> (length slabs) +parts_most) (> most_full (const (- +double_1 +part_waste))))))
		(setq slabs (cat (slice slabs 0 i) (list (elem-get ones i)) (slice slabs (+ i 2) -1))))
	(map (# (slice %0 0 2)) slabs))

(defun section-parts (section)
	; (section-parts section) -> ((lo hi) ...)
	;a section as boxes to be knocked, its hull and what stands on it: one,
	;if that is about as full as it, or one for each length of it that is
	;wider or narrower than the next, a bow's steps, an engine and its
	;bell. A pole, +part_pole times as long as it is wide, is no wall
	(enum-bind +sect section block at scales)
	(enum-bind +block block ni wide deep long)
	(bind '(runs extras) (section-solids-of section))
	(bind '(ax ay az) at)
	(defq bay (/ long (n2d ni)) all (list)
		wall (lambda (x0 x1 up across) (push all (list (doubles (+ ax x0) (- ay (* deep up)) (- az (* wide across))) (doubles (+ ax x1) (+ ay (* deep up)) (+ az (* wide across)))))))
	(if scales
		;a bay as wide as it is half way along
		(each (lambda (s0 s1)
				(bind '(up across) (nums-scale (nums-add (apply (const doubles) s0) (apply (const doubles) s1)) +double_1/2))
				(wall (* bay (n2d (!))) (* bay (n2d (inc (!)))) up across))
			(most scales) (rest scales))
		(wall +double_0 long +double_1 +double_1))
	(each (lambda (solid)
			(defq box (vec-bounds-box solid 3) dims (sort (map (const identity) (nums-sub (second box) (first box))) (const -)))
			(if (< (third dims) (* (second dims) +part_pole)) (push all box)))
		extras)
	(boxes-slabs all))

(defun section-walls (section)
	; (section-walls section) -> ((centre :nil bound) ...)
	;a section's hull as boxes to be walls to what is loose, (. hull
	;:shapes): one, or if it tapers one a bay, as big as its smaller end,
	;so none stands out past it into what is beside it
	(enum-bind +sect section block at scales)
	(enum-bind +block block ni wide deep long)
	(defq bay (/ long (n2d ni)) wall (lambda (x half up across)
			(list (nums-add at (doubles x +double_0 +double_0)) :nil (list :box half (* deep up) (* wide across)))))
	(if scales
		(map (lambda (s0 s1)
				(bind '(up across) (nums-min (apply (const doubles) s0) (apply (const doubles) s1)))
				(wall (* bay (+ (n2d (!)) +double_1/2)) (* bay +double_1/2) up across))
			(most scales) (rest scales))
		(list (wall (* long +double_1/2) (* long +double_1/2) +double_1 +double_1))))

(defun vessel-skins (sections)
	; (vessel-skins sections) -> ((runs extras walls) ...)
	;each section as it is met, (section-solids-of), and as a wall,
	;(section-walls)
	(map (# (push (section-solids-of %0) (section-walls %0))) sections))

(defun vessel-corners (sections)
	; (vessel-corners sections) -> doubles
	;every corner of a vessel's triangles, (vessel-solids), 3 numbers each
	(apply (const cat) (map (lambda ((runs extras)) (cat (apply (const cat) runs) (if (nempty? extras) (apply (const cat) extras) (doubles))))
		(vessel-solids sections))))

(defun section-alike? (a b)
	; (section-alike? a b) -> :t | :nil
	;are two sections the one thing in two places, their block, their
	;taper and their extras the very same
	(every (# (eql (elem-get a %0) (elem-get b %0))) (const `'(,+sect_block ,+sect_scales ,+sect_extras))))

(defun section-moved (flat by id)
	; (section-moved flat by id) -> flat
	;a section's tree so far over and so many sections on: each leaf where
	;it is, its section's number and place, where it stood in it the same
	(defq step (fill (floats) +inst_size +float_0))
	(each (lambda (at v) (elem-set step at (n2f v))) (list +inst_x +inst_y +inst_z +inst_id +inst_v0)
		(cat by (doubles id (nums-dot by +way_check))))
	(wreck-tree-moved flat by id step))

(defun section-joints (flat)
	; (section-joints flat) -> (Fmap ...)
	;of each section of a vessel, its tree made flat, the parts that touch another
	;section's, each with those it touches, p -> ((d p) ...), walls then
	;bays: what holds one section to the next, whatever they are
	(defq cells (map (lambda (mass)
				(enum-bind +wreck_mass mass secs lohi)
				(defq out (list))
				(times (/ (length secs) +sec_size)
					(task-slice)
					(defq p (!) o (* p +lohi_size))
					(if (/= (elem-get secs (+ (* p +sec_size) +sec_leaves)) 0)
						(push out (list p (slice lohi o (+ o +lohi_hi_first)) (slice lohi (+ o +lohi_hi_first) (+ o +lohi_size))))))
				out)
			flat)
		boxes (map (lambda (cells)
			(task-slice)
			(list (nums-sub (reduce (# (nums-min %0 (second %1))) cells (second (first cells))) (const (doubles +join_reach +join_reach +join_reach)))
				(nums-add (reduce (# (nums-max %0 (third %1))) cells (third (first cells))) (const (doubles +join_reach +join_reach +join_reach))))) cells)
		meets (lambda (lo0 hi0 lo1 hi1) (and (every (const <=) lo0 hi1) (every (const <=) lo1 hi0)))
		joints (map (lambda (&ignore) (Fmap 31)) cells)
		tie_to (lambda (d p e q)
			(defq on (. (elem-get joints d) :find p))
			(unless on (. (elem-get joints d) :insert p (setq on (list))))
			(push on (list e q))))
	(times (length cells)
		(defq d (!))
		(bind '(lo0 hi0) (elem-get boxes d))
		(each! (lambda ()
				(defq e (!))
				(bind '(lo1 hi1) (elem-get boxes e))
				(when (meets lo0 hi0 lo1 hi1)
					(defq near (filter (# (meets (second %0) (third %0) lo0 hi0)) (elem-get cells e)))
					(each (lambda ((p lo hi))
							(task-slice)
							(when (meets lo hi lo1 hi1)
								(defq lo (nums-sub lo (const (doubles +join_reach +join_reach +join_reach))) hi (nums-add hi (const (doubles +join_reach +join_reach +join_reach))))
								(each (lambda ((q a b)) (when (meets lo hi a b) (tie_to d p e q) (tie_to e q d p))) near)))
						(elem-get cells d))))
			'() (inc d) (length cells)))
	joints)

(defun vessel-tree (sections)
	; (vessel-tree sections) -> (masses tree joints)
	;a vessel's sections, each a mass, its tree made flat, (wreck-tree),
	;and as each is drawn while it is whole, its leaves that are seen,
	;joined; of sections alike, (section-alike?), one made and the rest it
	;moved. And its joints, (section-joints), which no hit changes, so all
	;of a design share them
	(defq masses (list) nodes (list) cuts (list) looks (list) firsts (list) of (list))
	(each (lambda (section)
			(task-slice)
			(defq k (!) id (n2d (inc k)))
			(bind '(lo hi) (section-box section))
			(push masses (list (first lo) (third lo) (first hi) (third hi) (second lo) (second hi) +vessel_kind id))
			(defq m (some (# (if (section-alike? (elem-get sections %0) section) (!))) firsts))
			(unless m
				(defq storeys (section-nodes section id))
				(push nodes (list :mass '() 0 :nil :nil storeys))
				(task-slice)
				(push cuts (section-cuts section))
				(task-slice)
				(push looks (look-floats (block-look storeys '(0 2))))
				(setq m (length firsts))
				(push firsts k))
			(push of m))
		sections)
	(bind '(keys names made snames) (wreck-tree nodes cuts))
	(each (# (push %0 (floats) %1)) made looks)
	(defq flat (map (lambda (m)
			(task-slice)
			(defq k (!) n (elem-get firsts m))
			(if (= k n) (elem-get made m)
				(section-moved (elem-get made m) (nums-sub (elem-get (elem-get sections k) +sect_at) (elem-get (elem-get sections n) +sect_at)) (n2d (- k n))))) of))
	(list masses (list keys names '() flat snames) (section-joints flat)))

(defun vessel-held (tree (lo hi))
	; (vessel-held tree (lo hi)) -> ((p ...) ...)
	;of each section of a vessel's tree the parts that are in a box, as
	;(section-joints) numbers them: what is held by something else there
	(map (lambda (mass)
			(enum-bind +wreck_mass mass secs lohi)
			(defq out (list))
			(times (/ (length secs) +sec_size)
				(defq p (!) o (* p +lohi_size))
				(and (/= (elem-get secs (+ (* p +sec_size) +sec_leaves)) 0)
					(every (const <=) (slice lohi o (+ o +lohi_hi_first)) hi) (every (const <=) lo (slice lohi (+ o +lohi_hi_first) (+ o +lohi_size)))
					(push out p)))
			out)
		(elem-get (elem-get tree +vessel_tree_tree) +wreck_tree_masses)))

(defun vessel-copy (tree)
	; (vessel-copy tree) -> tree
	;a vessel's tree, (vessel-tree), for another alike, what neither
	;changes shared, (wreck-tree-moved)
	(bind '(masses (keys names sheets flat snames) joints) tree)
	(list masses (list keys names sheets (map (# (wreck-tree-moved %0 (const (doubles +double_0 +double_0 +double_0)) +double_0)) flat) snames) joints))

(defun vessel-frame (place)
	; (vessel-frame place) -> (at turn)
	;the frame of a vessel's sections, as it is at its place, (at turn), in
	;which z is aft and x across
	(frame-on place (const `'(,(doubles +double_0 +double_0 +double_0) ,(quat-axis-angle (doubles +double_0 +double_1 +double_0) (neg +double_hpi))))))

;that of one where its own frame starts, not turned
(defq *vessel_own* (vessel-frame (list (doubles +double_0 +double_0 +double_0) (quat-unity))))

;what stands on the outside of a section, its extras, each about the
;section's axis from its front end

(defun vessel-box (x0 x1 y0 y1 z0 z1 kind)
	; (vessel-box x0 x1 y0 y1 z0 z1 kind) -> leaf
	;a box of a kind of the station's pixel shader's
	(block-leaf :extra (doubles x0 y0 z0) (doubles x1 y1 z1) kind +double_0 +double_0 +double_0))

(defun vessel-ring (x0 x1 half deep cut thick kind)
	; (vessel-ring x0 x1 half deep cut thick kind) -> (leaf ...)
	;a ring of plates round the hull from x0 to x1, an octagon so wide and
	;deep outside and so chamfered, so thick in from there
	(defq h (- deep cut) w (- half cut)
		around (list (list deep (neg w)) (list deep w) (list h half) (list (neg h) half) (list (neg deep) w) (list (neg deep) (neg w)) (list (neg h) (neg half)) (list h (neg half)) (list deep (neg w))))
	(map (# (block-plate :extra x0 x1 %0 %1 thick kind +double_0 +double_0 +double_0 +double_0)) (most around) (rest around)))

(defun vessel-tube (x0 x1 radius thick kind)
	; (vessel-tube x0 x1 radius thick kind) -> (leaf ...)
	;a ring as near round as eight plates are, its corners radius out
	(defq half (* radius (cos (const (/ +double_pi (n2d 8))))))
	(vessel-ring x0 x1 half half (* half +octagon_cut) thick kind))

(defun vessel-collar (x half deep cut thick)
	; (vessel-collar x half deep cut thick) -> (leaf ...)
	;half of the red collar of a joint, from x on, round a hull so wide,
	;deep and chamfered, thick the hull there or more, where two sections
	;come apart
	(vessel-ring x (+ x +collar_half) (+ half +collar_proud) (+ deep +collar_proud) (+ cut (* +collar_proud +octagon_cut)) (+ thick +collar_proud +collar_in) +kind_red))

(defun vessel-piece (key at size &optional angle)
	; (vessel-piece key at size [angle]) -> leaf
	;a shape of ./fittings.inc of a size, its first corner at at, turned so
	;far about x
	(defq turn (quat-axis-angle (const (doubles +double_1 +double_0 +double_0)) (ifn angle +double_0)))
	(bind '(lo hi) (corners-box (leaf-corners at turn size)))
	(list :extra '() 0 lo hi '() '() (list key (wreck-inst at turn size +double_0 +double_0 at +double_0 +double_0 +double_0 +double_0))))

(defun vessel-plate (x0 x1 p1 p2 thick n kind)
	; (vessel-plate x0 x1 p1 p2 thick n kind) -> (leaf ...)
	;a wing or a pylon from p1 to p2, each (y z), n pieces along it
	(bind '(y1 z1) p1)
	(bind '(y2 z2) p2)
	(defq dy (- y2 y1) dz (- z2 z1) wide (sqrt (+ (* dy dy) (* dz dz))) half (* thick +double_1/2)
		angle (atan2 (neg dy) dz) at (doubles x0 (+ y1 (* (/ dz wide) (neg half))) (- z1 (* (/ dy wide) (neg half)))) long (/ (- x1 x0) (n2d n))
		turn (quat-axis-angle (const (doubles +double_1 +double_0 +double_0)) angle))
	(map! (lambda ()
			(defq at (nums-add at (doubles (* long (n2d (!))) +double_0 +double_0)) size (doubles long thick wide))
			(bind '(lo hi) (corners-box (leaf-corners at turn size)))
			(list :extra '() 0 lo hi '() '() (list +block_key (wreck-inst at turn size kind +double_0 at +double_0 +double_0 +double_0 +double_0))))
		'() 0 n))

;module
(export-symbols '(vessel-pack vessel-frame *vessel_own* box-far section-nodes section-scales vessel-section section-box boxes-slabs section-parts section-solids-of vessel-solids vessel-skins vessel-corners vessel-tree vessel-held vessel-copy
	vessel-box vessel-ring vessel-tube vessel-collar vessel-piece vessel-plate))
(env-pop)
