;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour's buildings, of the city's plan, city.inc.
;
; A block's lot, inside its pavement, is cut into parcels by the seed,
; (city-parcels), smaller the further out its district, and each parcel
; given a building of its district, (city-masses): in the core a tower on
; a podium, offices and shops a block to the pavement, flats a slab set
; back, depots a shed in its yard, and the ruins a stub. A park or a
; square has none. A building is one box or two, each its base, its top,
; its facade's kind and a hash of its own.
;
; A tile's buildings are one mesh, (city-buildings): each box's walls and
; roof, the walls marked by bays and storeys, so many a side, so the
; pixel shader draws each window in its place; building_lit.shader. Its
; storeys and bays are the grid its pieces are of, for what is shot down.
; Near, a tile's buildings have their details as well, (box-details), each
; kind its own: a parapet round a roof, its plant and lift room; offices'
; plinth, a band at each floor and a cornice; brick's plinth, string
; course and deeper cornice; a glass tower's fins on its mullions, its
; plant room and mast; flats' balconies and their railings; a shed's
; gabled roof and eaves; a ruin's columns broken off and its rubble.
; And the furniture of their walls, (wall-furniture): a shop front's
; fascia and its sign, a shop's awning, the step of each doorway; a sill
; under each window and a lintel over a brick one; gutters along the
; roof's edge and downpipes down to the ground. Each is a piece of its
; own, to be blown off.
;
; A corner's marks: its kind, then on a wall how many bays along it and
; storeys up, on a roof where it is, x and z, then the building's hash.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./city.inc")
(import "lib/collections/tree.inc")
(import "lib/math/quaternion.inc")

;the facades' kinds, as building_lit.shader knows them, and the roofs';
;each kind's storey and the width of its bays it is cut to near, in
;tenths of a metre; the tallest a building is and how far into the
;ground one is sunk
(defq +kind_glass (n2d 10) +kind_office (n2d 11) +kind_brick (n2d 12) +kind_flats (n2d 13)
	+kind_shed (n2d 14) +kind_ruin (n2d 15) +kind_roof (n2d 16)
	+kind_trim (n2d 17) +kind_metal (n2d 18) +kind_rail (n2d 19) +kind_sign (n2d 20) +kind_canvas (n2d 21)
	;a sign's and an awning's colour, 0 to 1, in its kind's fraction so, below
	;the half building_lit.shader tells kinds apart by
	+hue_in_kind (n2d 0.4)
	+storeys ''((10 40 30) (11 38 36) (12 35 40) (13 29 32) (14 70 60) (15 32 40))
	+tallest (n2d 240) +sunk (n2d 0.3) +seven_twentieths (n2d 0.35) +two_fifths (n2d 0.4)
	;a roof's slab, how deep, and its edges how far in from the walls
	+roof_slab (n2d 0.3) +slab_in (n2d 0.05)
	;a live building's details cut: a way along no axis if less than this,
	;a line cut at only so far in from an end, and a piece square if its
	;corners are this near
	+cut_tiny (n2d 0.0001) +cut_near (n2d 0.01) +cut_square (n2d 0.001))

;the plan whose buildings are being made, and the last mark of what is
;made, 1 seen far off, to be let go where the near objects are, 2 a
;building's parts, let go of nowhere, else 0; and as one is made of its
;parts, the lines its details are cut at, x y and z, the solid of the
;part a place is on and its shops' signs and awnings, :nil but then
;*leaf_box*, if set, takes each box (trim-box) makes in its place, a
;building's tree of parts, parts.inc; as one is made, what its
;(parts-detail) needs, the lines it is cut at, its frame and the leaves of
;each section, and the solid that takes any face of a detail not of a box;
;*leaf_face*, if set, takes each face of a detail not of a box, (trim-face)
(defq *plan_making* :nil *far_mark* +double_0 *live_cut* :nil *leaf_box* :nil *leaf_face* :nil *parts_making* :nil *parts_loose* :nil)
;the library of leaves, leaves.inc: its shapes made, by their keys, a
;wall's face of unit size it makes them on, (face-of), and if set each
;leaf made checked against its instance, (count most) off; the
;numbers of an instance; of a tree sent, (parts-tree), how many names a
;leaf may have, its key's step past them, where an instance is in its
;key's buffer, its key's step past it, and the numbers of a section
(defq *leaf_shapes* (Fmap 101) *leaf_proof* :nil +leaf_inst 20 +parts_names 256 +parts_at 0x100000000 +parts_sec 5
	*leaf_frame* (list +double_0 +double_0 +double_1 +double_0 +double_0 +double_1 +double_1))

;module
(env-push)

(defun storey-of (kind)
	; (storey-of kind) -> (storey bay)
	;a kind's storey and the width of bay its walls are cut to near
	(defq k (n2i kind))
	(bind '(_ s b) (some (lambda (e) (if (= (first e) k) e)) +storeys))
	(list (/ (n2d s) +double_10) (/ (n2d b) +double_10)))

(defun city-parcels (plan bi bj)
	; (city-parcels plan bi bj) -> ((x0 z0 x1 z1) ...)
	;block bi bj's lot cut into parcels: each cut across its longer side,
	;somewhere in its middle part, so long as both halves are at least the
	;district's least; none in a park or a square
	(bind '(lanes_x lanes_z districts grounds _ seed) plan)
	(bind '(x0 z0) (city-block-at bi bj))
	(defq at (+ bi (* bj +blocks)) district (elem-get districts at) ground (elem-get grounds at)
		least (n2d (elem-get '(34 24 20 30 16) district))
		lx0 (+ x0 (city-half-road (elem-get lanes_x bi)) +pavement) lx1 (- (+ x0 +block) (city-half-road (elem-get lanes_x (inc bi))) +pavement)
		lz0 (+ z0 (city-half-road (elem-get lanes_z bj)) +pavement) lz1 (- (+ z0 +block) (city-half-road (elem-get lanes_z (inc bj))) +pavement)
		h (rnd-hash seed (+ bi 977) (+ bj 1013)) todo (list (list lx0 lz0 lx1 lz1)) out (list))
	(unless (or (and (= ground +kind_grass) (/= district +district_flats))
			(and (= district +district_core) (< (rnd-hash-unit h) (const (n2d 0.06)))))
		(while (defq p (pop todo))
			(bind '(a0 c0 a1 c1) p)
			(defq wide (- a1 a0) deep (- c1 c0) long (max wide deep)
				h (rnd-hash-next h) cut (+ +seven_twentieths (* +three_tenths (rnd-hash-unit h))))
			(cond
				((< (* long cut) least) (push out p))
				((< (* long (- +double_1 cut)) least) (push out p))
				((>= wide deep)
					(defq m (+ a0 (* wide cut)))
					(push todo (list a0 c0 m c1) (list m c0 a1 c1)))
				(:t (defq m (+ c0 (* deep cut)))
					(push todo (list a0 c0 a1 m) (list a0 m a1 c1))))))
	out)

(defun base-of (plan x0 z0 x1 z1)
	; (base-of plan x0 z0 x1 z1) -> double
	;where a building on that footprint stands from: the highest of the
	;ground at its corners, at the pavement's height, so none of its ground
	;floor is under the ground; its plinth goes down to the lowest,
	;(foot-of)
	(+ (max (city-height plan x0 z0) (city-height plan x1 z0) (city-height plan x1 z1) (city-height plan x0 z1)) +kerb))

(defun foot-of (plan x0 z0 x1 z1)
	; (foot-of plan x0 z0 x1 z1) -> double
	;where a building's plinth goes down to: the lowest of the ground at
	;its corners, at the pavement's height, sunk a little
	(- (+ (min (city-height plan x0 z0) (city-height plan x1 z0) (city-height plan x1 z1) (city-height plan x0 z1)) +kerb) +sunk))

(defun mass (x0 z0 x1 z1 y0 storeys kind h)
	; (mass x0 z0 x1 z1 y0 storeys kind h) -> (x0 z0 x1 z1 y0 y1 kind h)
	(list x0 z0 x1 z1 y0 (+ y0 (* (n2d storeys) (first (storey-of kind)))) kind h))

(defun city-masses (plan bi bj)
	; (city-masses plan bi bj) -> ((x0 z0 x1 z1 y0 y1 kind h) ...)
	;the boxes of block bi bj's buildings, a parcel's one or two
	(bind '(_ _ districts _ _ seed) plan)
	(defq district (elem-get districts (+ bi (* bj +blocks))) out (list)
		;how far out, the middle 0 and the edge 1, the core's towers the
		;taller the nearer the middle
		in (- +double_1 (/ (n2d (max (abs (- (* bi 2) (dec +blocks))) (abs (- (* bj 2) (dec +blocks))))) (const (n2d +blocks)))))
	(each (lambda ((x0 z0 x1 z1))
			(defq h (rnd-hash seed (n2i x0) (n2i z0)) r0 (rnd-hash-unit h) h (rnd-hash-next h) r1 (rnd-hash-unit h)
				h (rnd-hash-next h) r2 (rnd-hash-unit h) h (rnd-hash-next h) r3 (rnd-hash-unit h) id (rnd-hash-next h)
				tint (rnd-hash-unit id))
			(case district
				(0 ;the core: a podium to the pavement, a tower set back on it
					(defq kind (if (< r0 (const (n2d 0.6))) +kind_glass +kind_office)
						y0 (base-of plan x0 z0 x1 z1) podium (+ 2 (n2i (* r1 +double_3)))
						inset (+ +double_4 (* r2 +double_5))
						floors (+ 12 (n2i (* (+ +three_tenths (* in in)) r3 (const (n2d 40))))))
					(push out (mass x0 z0 x1 z1 y0 podium +kind_office tint))
					(defq tx0 (+ x0 inset) tz0 (+ z0 inset) tx1 (- x1 inset) tz1 (- z1 inset))
					(and (> (- tx1 tx0) (const (n2d 12))) (> (- tz1 tz0) (const (n2d 12)))
						(push out (mass tx0 tz0 tx1 tz1 (elem-get (last out) 5) floors kind tint))))
				(1 ;offices and shops: to the pavement, now and then a storey or
					;two set back on top
					(defq kind (if (< r0 +double_1/2) +kind_office +kind_brick) y0 (base-of plan x0 z0 x1 z1)
						floors (+ 4 (n2i (* r1 +double_8))))
					(push out (mass x0 z0 x1 z1 y0 floors kind tint))
					(when (< r2 +three_tenths)
						(defq inset +double_3)
						(push out (mass (+ x0 inset) (+ z0 inset) (- x1 inset) (- z1 inset) (elem-get (last out) 5) (+ 1 (n2i (* r3 +double_2))) kind tint))))
				(2 ;flats: a slab set back from the pavement in its grounds
					(defq kind (if (< r0 (const (n2d 0.65))) +kind_flats +kind_brick)
						inset (+ +double_3 (* r1 +double_3)) floors (+ 3 (n2i (* r2 +double_7))))
					(defq a0 (+ x0 inset) c0 (+ z0 inset) a1 (- x1 inset) c1 (- z1 inset))
					(push out (mass a0 c0 a1 c1 (base-of plan a0 c0 a1 c1) floors kind tint)))
				(3 ;depots: a shed in its yard, or the yard alone
					(when (> r0 +double_1/5)
						(defq inset (+ +double_4 (* r1 +double_6)) a0 (+ x0 inset) c0 (+ z0 inset) a1 (- x1 inset) c1 (- z1 inset))
						(push out (mass a0 c0 a1 c1 (base-of plan a0 c0 a1 c1) 1 +kind_shed tint))))
				(:t ;the ruins: a stub of what stood, or nothing
					(when (> r0 +seven_twentieths)
						(defq inset (+ +double_2 (* r1 +double_3)) a0 (+ x0 inset) c0 (+ z0 inset) a1 (- x1 inset) c1 (- z1 inset))
						(push out (mass a0 c0 a1 c1 (base-of plan a0 c0 a1 c1) (+ 1 (n2i (* r2 +double_4))) +kind_ruin tint))))))
		(city-parcels plan bi bj))
	;none too small to stand
	(filter (lambda ((x0 z0 x1 z1 &rest _)) (and (> (- x1 x0) +double_6) (> (- z1 z0) +double_6))) out))

(defun trim-quad (s ps n plane kind id)
	; (trim-quad s ps n plane kind id)
	;a face of a detail, its four corners in turn, facing n, each marked
	;where it is in its plane, 0 x and z, 1 z and y, 2 x and y
	(city-quad s ps (list n n n n)
		(map (lambda (p) (case plane
				(0 (doubles kind (first p) (third p) id *far_mark*))
				(1 (doubles kind (third p) (second p) id *far_mark*))
				(:t (doubles kind (first p) (second p) id *far_mark*)))) ps)
		n))

(defun cut-along (p e cuts)
	; (cut-along p e cuts) -> :nil | (0 ... 1)
	;how far along an edge from p, e, each of the lines it crosses is, of
	;the axis e is along, from 0 to 1; :nil if e is along none
	(defq a (some (# (if (> (abs %0) +cut_tiny) (!))) e))
	(when (and a (every (# (or (= (!) a) (<= (abs %0) +cut_tiny))) e))
		(defq from (elem-get p a) to (+ from (elem-get e a)) lo (min from to) hi (max from to))
		(cat (list +double_0)
			(sort (map (# (/ (- %0 from) (elem-get e a)))
					(filter (# (< (+ lo +cut_near) %0 (- hi +cut_near))) (elem-get cuts a)))
				(lambda (x y) (cond ((< x y) -1) ((> x y) 1) (0))))
			(list +double_1))))

(defun trim-face (s ps n plane kind id)
	; (trim-face s ps n plane kind id)
	;a face of a detail, as (trim-quad); of a building made live, cut at
	;the lines of its bays and storeys if square to them, each piece into
	;the solid of the part it is on, *live_cut*; given to *leaf_face* if it
	;is set, a leaf of a tree of parts
	(cond
		(*leaf_face* (*leaf_face* ps n plane kind id))
		(*live_cut*
			(bind '(cuts part-of &ignore) *live_cut*)
			(bind '(p0 p1 p2 p3) ps)
			(defq e1 (nums-sub p1 p0) e2 (nums-sub p3 p0)
				ss (cut-along p0 e1 cuts) ts (cut-along p0 e2 cuts))
			(cond
				((and ss ts (< (vec-dist (nums-add p1 e2) p2) +cut_square))
					(defq at (lambda (a b) (nums-add p0 (nums-add (nums-scale e1 a) (nums-scale e2 b)))))
					(each! (lambda (b0 b1)
							(each! (lambda (a0 a1)
									(defq q (list (at a0 b0) (at a1 b0) (at a1 b1) (at a0 b1)))
									(trim-quad (part-of (nums-scale (nums-add (first q) (third q)) +double_1/2)) q n plane kind id))
								(list ss (slice ss 1 -1))))
						(list ts (slice ts 1 -1))))
				((trim-quad (part-of (nums-scale (reduce nums-add ps) +double_1/4)) ps n plane kind id))))
		((trim-quad s ps n plane kind id))))

(defun box-roof (s m far)
	; (box-roof s m far)
	;a building's box's roof, far its last mark; near, 1 not, a slab, its
	;underside and its edges, these just in from the walls, so no face of
	;them is in a wall's
	(bind '(x0 z0 x1 z1 _ y1 _ h) m)
	(defq up (const (doubles +double_0 +double_1 +double_0)))
	(city-quad s (list (doubles x0 y1 z0) (doubles x1 y1 z0) (doubles x1 y1 z1) (doubles x0 y1 z1))
		(list up up up up)
		(list (doubles +kind_roof x0 z0 h far) (doubles +kind_roof x1 z0 h far)
			(doubles +kind_roof x1 z1 h far) (doubles +kind_roof x0 z1 h far))
		up)
	(when (= far +double_0)
		(defq yb (- y1 +roof_slab) a0 (+ x0 +slab_in) a1 (- x1 +slab_in) c0 (+ z0 +slab_in) c1 (- z1 +slab_in))
		(trim-face s (list (doubles x0 yb z0) (doubles x0 yb z1) (doubles x1 yb z1) (doubles x1 yb z0))
			(const (doubles +double_0 +double_-1 +double_0)) 0 +kind_trim h)
		(trim-face s (list (doubles a1 yb c0) (doubles a1 yb c1) (doubles a1 y1 c1) (doubles a1 y1 c0))
			(const (doubles +double_1 +double_0 +double_0)) 1 +kind_trim h)
		(trim-face s (list (doubles a0 yb c1) (doubles a0 yb c0) (doubles a0 y1 c0) (doubles a0 y1 c1))
			(const (doubles +double_-1 +double_0 +double_0)) 1 +kind_trim h)
		(trim-face s (list (doubles a1 yb c1) (doubles a0 yb c1) (doubles a0 y1 c1) (doubles a1 y1 c1))
			(const (doubles +double_0 +double_0 +double_1)) 2 +kind_trim h)
		(trim-face s (list (doubles a0 yb c0) (doubles a1 yb c0) (doubles a1 y1 c0) (doubles a0 y1 c0))
			(const (doubles +double_0 +double_0 +double_-1)) 2 +kind_trim h)))

(defun trim-box (s x0 y0 z0 x1 y1 z1 kind id &optional under)
	; (trim-box s x0 y0 z0 x1 y1 z1 kind id [under])
	;a box of a detail: its top and four sides, and its underside if under;
	;given to *leaf_box* if it is set, a leaf of a tree of parts
	(cond
		(*leaf_box* (*leaf_box* x0 y0 z0 x1 y1 z1 kind id under))
		(:t (defq a (doubles x0 y0 z0) b (doubles x1 y0 z0) c (doubles x1 y0 z1) d (doubles x0 y0 z1)
				e (doubles x0 y1 z0) f (doubles x1 y1 z0) g (doubles x1 y1 z1) h (doubles x0 y1 z1))
			(trim-face s (list e f g h) (const (doubles +double_0 +double_1 +double_0)) 0 kind id)
			(if under (trim-face s (list a d c b) (const (doubles +double_0 +double_-1 +double_0)) 0 kind id))
			(trim-face s (list b c g f) (const (doubles +double_1 +double_0 +double_0)) 1 kind id)
			(trim-face s (list d a e h) (const (doubles +double_-1 +double_0 +double_0)) 1 kind id)
			(trim-face s (list c d h g) (const (doubles +double_0 +double_0 +double_1)) 2 kind id)
			(trim-face s (list a b f e) (const (doubles +double_0 +double_0 +double_-1)) 2 kind id))))

(defun box-plinth (s m)
	; (box-plinth s m)
	;a building's plinth, if it stands on the ground: stone from its
	;ground floor down to the lowest of the ground under it
	(bind '(x0 z0 x1 z1 y0 _ _ h) m)
	(defq plan *plan_making* foot (foot-of plan x0 z0 x1 z1))
	(if (< (abs (- y0 (base-of plan x0 z0 x1 z1))) +double_1/10)
		(trim-box s x0 foot z0 x1 y0 z1 +kind_trim h)))

(defun box-faces (s m)
	; (box-faces s m)
	;a building's box into the solid s, as it is seen far off: its four
	;walls, each cut into a whole number of bays near its kind's width,
	;marked by bays along and storeys up, and its roof; each corner marked
	;1 last, to be let go where its block's near objects are drawn; and its
	;plinth
	(box-roof s m +double_1)
	(box-plinth s m)
	(bind '(x0 z0 x1 z1 y0 y1 kind h) m)
	(bind '(storey bay) (storey-of kind))
	(defq top (/ (- y1 y0) storey))
	(each (lambda ((ax az bx bz nx nz))
			(defq wide (sqrt (+ (* (- bx ax) (- bx ax)) (* (- bz az) (- bz az))))
				bays (max +double_1 (floor (+ (/ wide bay) +double_1/2)))
				out (doubles nx +double_0 nz))
			(city-quad s (list (doubles ax y0 az) (doubles bx y0 bz) (doubles bx y1 bz) (doubles ax y1 az))
				(list out out out out)
				(list (doubles kind +double_0 +double_0 h +double_1) (doubles kind bays +double_0 h +double_1)
					(doubles kind bays top h +double_1) (doubles kind +double_0 top h +double_1))
				out))
		(list (list x0 z1 x1 z1 +double_0 +double_1) (list x1 z1 x1 z0 +double_1 +double_0)
			(list x1 z0 x0 z0 +double_0 +double_-1) (list x0 z0 x0 z1 +double_-1 +double_0))))

;the details: the slab line's band, how far it stands out, a cornice's
;and a plinth's height and how far out, a parapet's thickness, a fin's
;width and depth, a balcony's depth, slab and railing, a shed's eaves and
;its roof's pitch; a ruin's column, half its side, and how far it stands
;out of its wall and past a corner, so no face of it is in a wall's
(defq +band (n2d 0.15) +band_out (n2d 0.12) +cornice_high (n2d 0.7) +cornice_out (n2d 0.4)
	+plinth_high (n2d 1.2) +plinth_out (n2d 0.15) +parapet (n2d 0.3) +fin (n2d 0.15) +fin_out (n2d 0.5)
	+balcony_out (n2d 1.3) +balcony_slab (n2d 0.15) +railing (n2d 1.0) +eaves (n2d 0.5) +pitch (n2d 0.18)
	+post (n2d 0.4) +lift_high (n2d 3.5) +plant_room (n2d 10) +mast_least (n2d 12) +mast_more (n2d 24)
	+parapet_tower (n2d 1.5) +parapet_wall (n2d 0.9) +parapet_flats (n2d 0.6) +brick_cornice (n2d 0.9)
	+stub (n2d 0.35) +stub_proud (n2d 0.05)
	;what an id is scaled by to be hashed, for a building's own rolls
	+hash_scale (n2d 1000000)
	;a ruin's top storey, a half bay of it gone at a roll under this, else
	;broken off at that roll of this much of the storey
	+ruin_gone (n2d 0.25) +ruin_most (n2d 0.9)
	;a shop front: its fascia, how high, how far under the floor's band
	;and how far out; an awning's top, how far down the fascia and how far
	;into it, its foot, of a storey, how far out and thick, and half the
	;width of its stripes, building_lit.shader; the step of a door; a sill
	;and a lintel, how far out and thick; a gutter and a downpipe, and how
	;far in from a corner the pipe is
	+fascia_high (n2d 0.55) +fascia_gap (n2d 0.02) +fascia_out (n2d 0.1) +awning_hang (n2d 0.1) +awning_in (n2d 0.08)
	+awning_out (n2d 1.4) +awning_foot (n2d 0.68) +awning_thick (n2d 0.06) +stripe_half (n2d 0.3) +step_high (n2d 0.18) +step_out (n2d 0.45)
	+sill_out (n2d 0.16) +sill_thick (n2d 0.1) +lintel_out (n2d 0.06) +lintel_thick (n2d 0.22)
	+gutter (n2d 0.16) +pipe (n2d 0.12) +pipe_in (n2d 0.5))

(defun trim-ring (s x0 z0 x1 z1 ya yb out kind id)
	; (trim-ring s x0 z0 x1 z1 ya yb out kind id)
	;a band round a footprint from ya to yb, standing out so far
	(trim-box s (- x0 out) ya (- z0 out) (+ x1 out) yb z0 kind id :t)
	(trim-box s (- x0 out) ya z1 (+ x1 out) yb (+ z1 out) kind id :t)
	(trim-box s (- x0 out) ya z0 x0 yb z1 kind id :t)
	(trim-box s x1 ya z0 (+ x1 out) yb z1 kind id :t))

(defun trim-parapet (s x0 z0 x1 z1 y high id)
	; (trim-parapet s x0 z0 x1 z1 y high id)
	;a parapet round a roof at y, so high, inside its edge
	(defq yb (+ y high) t +parapet)
	(trim-box s x0 y z0 x1 yb (+ z0 t) +kind_trim id)
	(trim-box s x0 y (- z1 t) x1 yb z1 +kind_trim id)
	(trim-box s x0 y (+ z0 t) (+ x0 t) yb (- z1 t) +kind_trim id)
	(trim-box s (- x1 t) y (+ z0 t) x1 yb (- z1 t) +kind_trim id))

(defun trim-gable (s x0 z0 x1 z1 y id)
	; (trim-gable s x0 z0 x1 z1 y id)
	;a gabled roof on a box at y, its ridge along its longer way, its eaves
	;out past the walls, its two ends closed, each in halves either side
	;of the ridge, a corner of each twice at its eave, so a half is cut
	;upright as a wall is, (parts-sheet)
	(defq along_x (>= (- x1 x0) (- z1 z0))
		a0 (if along_x x0 z0) a1 (if along_x x1 z1) b0 (if along_x z0 x0) b1 (if along_x z1 x1)
		half (* (- b1 b0) +double_1/2) bm (+ b0 half) rise (* (- b1 b0) +pitch) ridge (+ y rise)
		at (lambda (a yy b) (if along_x (doubles a yy b) (doubles b yy a)))
		way (lambda (a yy b) (if along_x (vec-norm (doubles a yy b)) (vec-norm (doubles b yy a))))
		e +eaves)
	(trim-face s (list (at (- a0 e) y (- b0 e)) (at (+ a1 e) y (- b0 e)) (at (+ a1 e) ridge bm) (at (- a0 e) ridge bm))
		(way +double_0 half (neg rise)) 0 +kind_metal id)
	(trim-face s (list (at (+ a1 e) y (+ b1 e)) (at (- a0 e) y (+ b1 e)) (at (- a0 e) ridge bm) (at (+ a1 e) ridge bm))
		(way +double_0 half rise) 0 +kind_metal id)
	(each (lambda ((a o b c))
			(defq n (way o +double_0 +double_0))
			(trim-face s (list (at a y b) (at a y bm) (at a ridge bm) (at a y b)) n (if along_x 1 2) +kind_shed id)
			(trim-face s (list (at a y bm) (at a y c) (at a y c) (at a ridge bm)) n (if along_x 1 2) +kind_shed id))
		(list (list a0 +double_-1 b1 b0) (list a1 +double_1 b0 b1))))

(defun mass-top (m)
	; (mass-top m) -> double
	;how high a building's mass is, to a shed's ridge, (trim-gable)
	(bind '(x0 z0 x1 z1 _ y1 kind &ignore) m)
	(if (= kind +kind_shed) (+ y1 (* (min (- x1 x0) (- z1 z0)) +pitch)) y1))

(defun on-face (s face f0 f1 ya yb o0 o1 kind id &optional under)
	; (on-face s face f0 f1 ya yb o0 o1 kind id [under])
	;a box on a face, (ax az bx bz nx nz), from f0 to f1 of the way along
	;it, from ya to yb up and from o0 to o1 out from it
	(bind '(ax az bx bz nx nz) face)
	(defq px0 (+ ax (* (- bx ax) f0)) pz0 (+ az (* (- bz az) f0)) px1 (+ ax (* (- bx ax) f1)) pz1 (+ az (* (- bz az) f1)))
	(if (= nz +double_0)
		(trim-box s (min (+ ax (* nx o0)) (+ ax (* nx o1))) ya (min pz0 pz1)
			(max (+ ax (* nx o0)) (+ ax (* nx o1))) yb (max pz0 pz1) kind id under)
		(trim-box s (min px0 px1) ya (min (+ az (* nz o0)) (+ az (* nz o1)))
			(max px0 px1) yb (max (+ az (* nz o0)) (+ az (* nz o1))) kind id under)))

(defun door? (i id)
	; (door? i id) -> :t | :nil
	;is bay i of a shop front a doorway: one in three, from where the
	;building's hash says, as building_lit.shader has it
	(= (% (+ i (n2i (floor (* id +double_7)))) 3) 0))

(defun face-at (face f y o)
	; (face-at face f y o) -> doubles
	;the place f of the way along a face, at y, o out from it
	(bind '(ax az bx bz nx nz) face)
	(doubles (+ ax (* (- bx ax) f) (* nx o)) y (+ az (* (- bz az) f) (* nz o))))

(defun city-height-near (x z)
	; (city-height-near x z) -> double
	;the ground's height at x z of the plan being made
	(city-height *plan_making* x z))

(defun awning-part (face fi i f0 f1 top foot kind)
	; (awning-part face fi i f0 f1 top foot kind) -> (fi i mid dims turn kind off)
	;an awning as a part of a building made live: a thin box of its width
	;and slope, its middle, size, turn, (w x y z), its face's turned
	;about the way along it as it slopes, and where its stripes begin; of
	;face fi's bays the i'th. Its stripes are where a whole building's are:
	;one marks it by x or z, the part from its f0 end along the face, so where a
	;face runs back along its axis the part's begin half a stripe on, the
	;stripes mirrored
	(bind '(ax az bx bz _ nz) face)
	(defq a (face-at face f0 top +awning_in) b (face-at face f1 top +awning_in)
		c (face-at face f1 foot +awning_out) d (face-at face f0 foot +awning_out)
		out (- +awning_out +awning_in) high (- top foot)
		u (if (= nz +double_0) (third a) (first a))
		u (if (> (+ (- bx ax) (- bz az)) +double_0) u (- +stripe_half u)))
	(list fi i (nums-scale (nums-add (nums-add a b) (nums-add c d)) +double_1/4)
		(doubles (vec-dist a b) (sqrt (+ (* out out) (* high high))) +awning_thick)
		(quat-mul (quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (* (n2d fi) +double_hpi))
			(quat-axis-angle (const (doubles +double_1 +double_0 +double_0)) (atan2 (neg out) high)))
		kind (doubles u +double_0 +double_0 +double_0)))

(defun sign-part (face fi i f0 f1 ya yb kind)
	; (sign-part face fi i f0 f1 ya yb kind) -> (fi i mid dims turn kind off)
	;a shop's sign as a part of a building made live: a box of the board,
	;as (awning-part), turned as its face
	(defq a (face-at face f0 ya +double_0) b (face-at face f1 yb +fascia_out))
	(list fi i (nums-scale (nums-add a b) +double_1/2)
		(doubles (vec-dist (face-at face f0 ya +double_0) (face-at face f1 ya +double_0)) (- yb ya) +fascia_out)
		(quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (* (n2d fi) +double_hpi))
		kind (const (doubles +double_0 +double_0 +double_0 +double_0))))

(defun wall-furniture (s m capped)
	; (wall-furniture s m capped)
	;a building's box's wall furniture into the solid s, by its kind: shop
	;fronts, sills and lintels, gutters and downpipes, each its own piece
	(bind '(x0 z0 x1 z1 y0 y1 kind id) m)
	(bind '(storey bay) (storey-of kind))
	(defq k (n2i kind) floors (n2i (floor (+ (/ (- y1 y0) storey) +double_1/2)))
		hh (rnd-hash (n2i (* id +hash_scale)) (n2i z0) (n2i x0))
		roll (lambda () (setq hh (rnd-hash-next hh)) (rnd-hash-unit hh)))
	(each (lambda (face)
			(bind '(ax az bx bz nx nz) face)
			(defq wide (+ (abs (- bx ax)) (abs (- bz az))) bays (max 1 (n2i (floor (+ (/ wide bay) +double_1/2))))
				part (/ +double_1 (n2d bays)) pipe_f (/ +pipe_in wide) pipe_w (/ +pipe wide) fi (!))
			;a shop front on the ground floor of offices and brick, if it
			;stands on the ground: each bay's fascia and sign, now and then
			;an awning, and the step of a doorway
			(and (or (= k 11) (= k 12)) (< y0 (+ (city-height-near ax az) +double_1))
				;the fascia under the floor's band, less far out, so no face of
				;the one is in a face of the other
				(defq fascia_top (- (+ y0 storey) +band +fascia_gap) fascia_foot (- fascia_top +fascia_high)
					awning_top (+ fascia_foot +awning_hang))
				(each! (lambda ()
						;each sign's colour its own, of its hash, in its kind, so it is
						;marked as of its building, let go with it, wreck.inc
						(defq f0 (* (n2d (!)) part) f1 (+ f0 part) sign (+ id (* (n2d (!)) (const (n2d 0.618))))
							hue (* (- sign (floor sign)) +hue_in_kind))
						(if *live_cut*
							(push (third *live_cut*) (sign-part face fi (!) f0 f1 fascia_foot fascia_top (+ +kind_sign hue)))
							(on-face s face f0 f1 fascia_foot fascia_top +double_0 +fascia_out
								(+ +kind_sign hue) id :t))
						;an awning, of a building made of its parts a part of its
						;own, (parts-building)
						(when (< (roll) +seven_twentieths)
							(defq foot (+ y0 (* storey +awning_foot)))
							(if *live_cut*
								(push (third *live_cut*) (awning-part face fi (!) f0 f1 awning_top foot (+ +kind_canvas hue)))
								(trim-face s (list (face-at face f0 awning_top +awning_in)
										(face-at face f1 awning_top +awning_in)
										(face-at face f1 foot +awning_out)
										(face-at face f0 foot +awning_out))
									(vec-norm (doubles (* nx +awning_out) (- awning_top foot) (* nz +awning_out)))
									;marked along the front, so its stripes run down
									;the cloth on every face, as its part's do
									(if (= nz +double_0) 1 2) (+ +kind_canvas hue) id)))
						(if (door? (!) id)
							(on-face s face (+ f0 (* part +three_tenths)) (- f1 (* part +three_tenths))
								(- y0 +sunk) (+ y0 +sunk +step_high) +double_0 +step_out +kind_trim id)))
					'() 0 bays))
			;sills under the windows, and lintels over brick's, from the first
			;floor up
			(case k
				(12 (each! (lambda ()
							(defq j (inc (/ (!) bays)) f0 (* (n2d (% (!) bays)) part) yb (+ y0 (* (n2d j) storey)))
							(on-face s face (+ f0 (* part (const (n2d 0.27)))) (+ f0 (* part (const (n2d 0.73))))
								(- (+ yb (* storey +three_tenths)) +sill_thick) (+ yb (* storey +three_tenths)) +double_0 +sill_out +kind_trim id :t)
							(on-face s face (+ f0 (* part (const (n2d 0.28)))) (+ f0 (* part (const (n2d 0.72))))
								(+ yb (* storey (const (n2d 0.85)))) (+ yb (* storey (const (n2d 0.85))) +lintel_thick) +double_0 +lintel_out +kind_trim id :t))
						'() 0 (* bays (dec floors))))
				(13 (each! (lambda ()
							(defq j (/ (!) bays) f0 (* (n2d (% (!) bays)) part) yb (+ y0 (* (n2d j) storey) (* storey +seven_twentieths)))
							(on-face s face (+ f0 (* part (const (n2d 0.08)))) (+ f0 (* part (const (n2d 0.47))))
								(- yb +sill_thick) yb +double_0 +sill_out +kind_trim id :t))
						'() 0 (* bays floors))))
			;a downpipe near the start of each face, down to the ground, and a
			;gutter along the top of flats
			(when (or (= k 12) (= k 13))
				(on-face s face pipe_f (+ pipe_f pipe_w) (- y0 +sunk) y1 +double_0 +pipe +kind_metal id)
				(if (= k 13) (on-face s face +double_0 +double_1 (- y1 +gutter) y1 +double_0 +gutter +kind_metal id :t))))
		(list (list x0 z1 x1 z1 +double_0 +double_1) (list x1 z1 x1 z0 +double_1 +double_0)
			(list x1 z0 x0 z0 +double_0 +double_-1) (list x0 z0 x0 z1 +double_-1 +double_0)))
	;a shed's gutters under its eaves, the long sides, and a downpipe at
	;each of their ends
	(when (= k 14)
		(defq along_x (>= (- x1 x0) (- z1 z0)) e +eaves g +gutter)
		(each (lambda (side)
				(cond
					(along_x
						(defq zz (if (< side 0) (- z0 e g) (+ z1 e)))
						(trim-box s (- x0 e) (- y1 g) zz (+ x1 e) y1 (+ zz g) +kind_metal id :t)
						(each (lambda (xx) (trim-box s xx (- y0 +sunk) zz (+ xx g) (- y1 g) (+ zz g) +kind_metal id))
							(list (- x0 e) (- (+ x1 e) g))))
					(:t (defq xx (if (< side 0) (- x0 e g) (+ x1 e)))
						(trim-box s xx (- y1 g) (- z0 e) (+ xx g) y1 (+ z1 e) +kind_metal id :t)
						(each (lambda (zz) (trim-box s xx (- y0 +sunk) zz (+ xx g) (- y1 g) (+ zz g) +kind_metal id))
							(list (- z0 e) (- (+ z1 e) g))))))
			'(-1 1))))

(defun box-details (s m capped)
	; (box-details s m capped)
	;a building's box's details into the solid s, by its kind, its roof's
	;only if nothing stands on it
	(bind '(x0 z0 x1 z1 y0 y1 kind id) m)
	(bind '(storey bay) (storey-of kind))
	(defq k (n2i kind) w (- x1 x0) d (- z1 z0) floors (n2i (floor (+ (/ (- y1 y0) storey) +double_1/2)))
		hh (rnd-hash (n2i (* id +hash_scale)) (n2i x0) (n2i z0))
		;the faces, each its two ends and the way out
		faces (list (list x0 z1 x1 z1 +double_0 +double_1) (list x1 z1 x1 z0 +double_1 +double_0)
			(list x1 z0 x0 z0 +double_0 +double_-1) (list x0 z0 x0 z1 +double_-1 +double_0)))
	(defq roll (lambda () (setq hh (rnd-hash-next hh)) (rnd-hash-unit hh)))
	(case k
		(10 ;a glass tower: a fin on each mullion
			(each (lambda ((ax az bx bz nx nz))
					(defq wide (+ (abs (- bx ax)) (abs (- bz az))) bays (max 1 (n2i (floor (+ (/ wide bay) +double_1/2)))))
					(each! (lambda ()
							(defq f (/ (n2d (!)) (n2d bays)) cx (+ ax (* (- bx ax) f)) cz (+ az (* (- bz az) f)))
							(if (= nz +double_0)
								(trim-box s (min cx (+ cx (* nx +fin_out))) y0 (- cz +fin) (max cx (+ cx (* nx +fin_out))) y1 (+ cz +fin) +kind_metal id)
								(trim-box s (- cx +fin) y0 (min cz (+ cz (* nz +fin_out))) (+ cx +fin) y1 (max cz (+ cz (* nz +fin_out))) +kind_metal id)))
						'() 1 bays))
				faces)
			(unless capped
				(trim-parapet s x0 z0 x1 z1 y1 +parapet_tower id)
				(defq iw (* w +double_1/4) id_ (* d +double_1/4))
				(trim-box s (+ x0 iw) y1 (+ z0 id_) (- x1 iw) (+ y1 storey) (- z1 id_) +kind_metal id)
				(when (>= floors 25)
					(defq mx (* (+ x0 x1) +double_1/2) mz (* (+ z0 z1) +double_1/2) mast (+ +mast_least (* (roll) +mast_more)))
					(trim-box s (- mx +post) (+ y1 storey) (- mz +post) (+ mx +post) (+ y1 storey mast) (+ mz +post) +kind_metal id))))
		(11 ;offices: a plinth, a band at each floor, a cornice
			(trim-ring s x0 z0 x1 z1 (- y0 +sunk) (+ y0 +plinth_high) +plinth_out +kind_trim id)
			(each! (lambda ()
					(defq y (+ y0 (* (n2d (!)) storey)))
					(trim-ring s x0 z0 x1 z1 (- y +band) (+ y +band) +band_out +kind_trim id))
				'() 1 floors)
			(trim-ring s x0 z0 x1 z1 (- y1 +cornice_high) y1 +cornice_out +kind_trim id)
			(unless capped (trim-parapet s x0 z0 x1 z1 y1 +parapet_wall id)))
		(12 ;brick: a plinth, a string course over the ground floor, a deep
			;cornice
			(trim-ring s x0 z0 x1 z1 (- y0 +sunk) (+ y0 +plinth_high) +plinth_out +kind_trim id)
			(trim-ring s x0 z0 x1 z1 (- (+ y0 storey) +band) (+ y0 storey +band) +band_out +kind_trim id)
			(trim-ring s x0 z0 x1 z1 (- y1 +brick_cornice) y1 +double_1/2 +kind_trim id)
			(unless capped (trim-parapet s x0 z0 x1 z1 y1 +parapet_wall id)))
		(13 ;flats: balconies on every other bay of the long faces, from the
			;first floor up, each its slab and railing
			(each (lambda ((ax az bx bz nx nz))
					(defq wide (+ (abs (- bx ax)) (abs (- bz az))) bays (max 1 (n2i (floor (+ (/ wide bay) +double_1/2)))))
					(when (if (>= w d) (/= nz +double_0) (/= nx +double_0))
						(each! (lambda ()
								(defq j (inc (/ (!) bays)) i (% (!) bays) y (+ y0 (* (n2d j) storey))
									f0 (/ (+ (n2d i) +double_1/10) (n2d bays)) f1 (/ (- (+ (n2d i) +double_1) +double_1/10) (n2d bays))
									px0 (+ ax (* (- bx ax) f0)) pz0 (+ az (* (- bz az) f0)) px1 (+ ax (* (- bx ax) f1)) pz1 (+ az (* (- bz az) f1))
									ox (* nx +balcony_out) oz (* nz +balcony_out) yt (+ y +balcony_slab))
								(when (= (% i 2) (% j 2))
									(trim-box s (min px0 px1 (+ px0 ox)) (- y +balcony_slab) (min pz0 pz1 (+ pz0 oz))
										(max px0 px1 (+ px1 ox)) yt (max pz0 pz1 (+ pz1 oz)) +kind_trim id :t)
									(trim-face s (list (doubles (+ px0 ox) yt (+ pz0 oz)) (doubles (+ px1 ox) yt (+ pz1 oz))
											(doubles (+ px1 ox) (+ yt +railing) (+ pz1 oz)) (doubles (+ px0 ox) (+ yt +railing) (+ pz0 oz)))
										(doubles nx +double_0 nz) (if (= nz +double_0) 1 2) +kind_rail id)
									;its two sides, from the wall out to its front, seen
									;from without and within
									(defq along (vec-norm (doubles (- px1 px0) +double_0 (- pz1 pz0))) back (doubles (neg (first along)) +double_0 (neg (third along))))
									(each (lambda ((qx qz))
											(defq w0 (doubles qx yt qz) w1 (doubles (+ qx ox) yt (+ qz oz))
												w2 (doubles (+ qx ox) (+ yt +railing) (+ qz oz)) w3 (doubles qx (+ yt +railing) qz))
											(trim-face s (list w0 w1 w2 w3) along (if (= nz +double_0) 2 1) +kind_rail id)
											(trim-face s (list w0 w1 w2 w3) back (if (= nz +double_0) 2 1) +kind_rail id))
										(list (list px0 pz0) (list px1 pz1)))))
							'() 0 (* bays (dec floors)))))
				faces)
			(unless capped (trim-parapet s x0 z0 x1 z1 y1 +parapet_flats id)))
		(14 ;a shed: its gabled roof
			(trim-gable s x0 z0 x1 z1 y1 id))
		(15 ;a ruin: columns broken off at its corners and here and there
			;along its walls, from its top storey's floor, rubble about it
			;and on that floor
			(each (lambda ((ax az bx bz nx nz))
					(defq wide (+ (abs (- bx ax)) (abs (- bz az))) bays (max 1 (n2i (floor (+ (/ wide bay) +double_1/2)))))
					(each! (lambda ()
							;in the wall, standing out of it, those at the corners past
							;them, +stub_proud, so no face of it fights the wall's
							(defq t (max (- +stub +stub_proud) (min (+ (- wide +stub) +stub_proud) (/ (* wide (n2d (!))) (n2d bays))))
								in (- +stub +stub_proud)
								cx (- (+ ax (* (- bx ax) (/ t wide))) (* nx in)) cz (- (+ az (* (- bz az) (/ t wide))) (* nz in)))
							(if (or (= (!) 0) (< (roll) +two_fifths))
								(trim-box s (- cx +stub) (- y1 storey) (- cz +stub) (+ cx +stub) (+ y1 (* storey (- (roll) +double_1/2))) (+ cz +stub) +kind_trim id)))
						'() 0 bays))
				faces)
			(times 5
				(defq along (roll) side (roll) size (+ +double_1 (* (roll) +double_2)) high (+ +double_1/2 (* (roll) +double_1))
					cx (+ x0 (* w along)) cz (if (< side +double_1/2) (- z0 (* size (roll))) (+ z1 (* size (roll)))))
				(trim-box s (- cx size) (- y0 +sunk) (- cz size) (+ cx size) (+ y0 high) (+ cz size) +kind_trim id))
			(times 4
				(defq size (+ +double_1/2 (* (roll) +double_1)) high (* (roll) +double_1)
					cx (+ x0 size (* (- w size size) (roll))) cz (+ z0 size (* (- (- z1 z0) size size) (roll))))
				(trim-box s (- cx size) (- y1 storey) (- cz size) (+ cx size) (+ (- y1 storey) high) (+ cz size) +kind_trim id))))
	;a roof's plant and lift room, but on a shed, a ruin, or a roof under
	;more of it
	(unless (or capped (>= k 14))
		(when (>= floors 5)
			(defq lx (+ x0 +double_2 (* (roll) (- w +double_8))) lz (+ z0 +double_2 (* (roll) (- d +double_9))))
			(trim-box s lx y1 lz (+ lx +double_4) (+ y1 +lift_high) (+ lz +double_5) +kind_trim id))
		(times (inc (n2i (* (roll) +double_3)))
			(defq size (+ +double_1 (* (roll) +double_2)) px (+ x0 +double_2 size (* (roll) (- w (* size +double_2) +double_4)))
				pz (+ z0 +double_2 size (* (roll) (- d (* size +double_2) +double_4))) high (+ +double_1 (* (roll) +double_2)))
			(and (> w +plant_room) (> d +plant_room)
				(trim-box s (- px size) y1 (- pz size) (+ px size) (+ y1 high) (+ pz size) +kind_metal id)))))

;the near buildings' own kinds, as building_lit.shader knows them: a pane of
;glass, a door, the dark behind an empty opening, a light frame and a
;dark one, and each wall's: brick, an office's panels, flats' render, a
;shed's cladding, a ruin's concrete
(defq +kind_pane (n2d 22) +kind_door (n2d 23) +kind_dark (n2d 24) +kind_frame_light (n2d 26)
	+kind_frame_dark (n2d 27) +wall_brick (n2d 30) +wall_panel (n2d 31) +wall_render (n2d 32)
	+wall_clad (n2d 33) +wall_ruin (n2d 34)
	;how deep an opening is in brick and in the rest, and a ruin's; a
	;frame's width and depth, a glazing bar's, a door's frame and how far
	;its leaf is in front of the back; a tower's transom
	+reveal_brick (n2d 0.25) +reveal (n2d 0.2) +reveal_ruin (n2d 0.3) +frame_w (n2d 0.07)
	+frame_d (n2d 0.08) +glazing (n2d 0.035) +door_frame (n2d 0.1) +leaf (n2d 0.03) +transom (n2d 0.15)
	+transom_out (n2d 0.25) +roller_wide (n2d 5) +roller_high (n2d 4.5) +hundredth (n2d 0.01)
	;a window's kinds, plain, a sash's bar across, a mullion up, and how
	;far over a window its marks go
	+pane_plain (n2d 22) +pane_sash (n2d 25) +pane_mullion (n2d 29) +pane_most (n2d 0.999))

(defun face-of (face)
	; (face-of face) -> (ax az tx tz nx nz wide)
	;a wall's face, from its two ends and the way out, as the near
	;buildings are made on it: its start, the way along it, the way out and how wide
	(bind '(ax az bx bz nx nz) face)
	(defq wide (+ (abs (- bx ax)) (abs (- bz az))))
	(list ax az (/ (- bx ax) wide) (/ (- bz az) wide) nx nz wide))

(defun fp (fc s y o)
	; (fp fc s y o) -> doubles
	;the place s along a face, at y, o out from it, in from it if less
	;than 0
	(bind '(ax az tx tz nx nz _) fc)
	(doubles (+ ax (* tx s) (* nx o)) y (+ az (* tz s) (* nz o))))

(defun f-quad (sv fc s0 s1 y0 y1 o kind id)
	; (f-quad sv fc s0 s1 y0 y1 o kind id)
	;a piece of wall facing out, from s0 to s1 along and y0 to y1 up, o
	;out, each corner marked where it is along and up
	(bind '(_ _ _ _ nx nz _) fc)
	(defq n (doubles nx +double_0 nz))
	(city-quad sv (list (fp fc s0 y0 o) (fp fc s1 y0 o) (fp fc s1 y1 o) (fp fc s0 y1 o)) (list n n n n)
		(list (doubles kind s0 y0 id +double_0) (doubles kind s1 y0 id +double_0)
			(doubles kind s1 y1 id +double_0) (doubles kind s0 y1 id +double_0)) n))

(defun f-pane (sv fc s0 s1 y0 y1 o kind ci cj id)
	; (f-pane sv fc s0 s1 y0 y1 o kind ci cj id)
	;a window facing out, of a kind, its frame and bars drawn on it:
	;marked by which bay and storey it is of, for its light by night, and
	;where on it each corner is, 0 to all but 1, over them
	(bind '(_ _ _ _ nx nz _) fc)
	(defq n (doubles nx +double_0 nz) u1 (+ ci +pane_most) v1 (+ cj +pane_most))
	(city-quad sv (list (fp fc s0 y0 o) (fp fc s1 y0 o) (fp fc s1 y1 o) (fp fc s0 y1 o)) (list n n n n)
		(list (doubles kind ci cj id +double_0) (doubles kind u1 cj id +double_0)
			(doubles kind u1 v1 id +double_0) (doubles kind ci v1 id +double_0)) n))

(defun f-reveal (sv fc a0 a1 b0 b1 r kind id)
	; (f-reveal sv fc a0 a1 b0 b1 r kind id)
	;the four sides of an opening from a0 to a1 along and b0 to b1 up, r
	;deep, each facing into it
	(bind '(_ _ tx tz _ _ _) fc)
	(defq t (doubles tx +double_0 tz) mt (doubles (neg tx) +double_0 (neg tz)) ir (neg r)
		up (const (doubles +double_0 +double_1 +double_0)) down (const (doubles +double_0 +double_-1 +double_0)))
	(each (lambda ((ps n ms))
			(city-quad sv ps (list n n n n) ms n))
		(list
			(list (list (fp fc a0 b0 +double_0) (fp fc a0 b0 ir) (fp fc a0 b1 ir) (fp fc a0 b1 +double_0)) t
				(list (doubles kind a0 b0 id +double_0) (doubles kind (+ a0 r) b0 id +double_0) (doubles kind (+ a0 r) b1 id +double_0) (doubles kind a0 b1 id +double_0)))
			(list (list (fp fc a1 b1 +double_0) (fp fc a1 b1 ir) (fp fc a1 b0 ir) (fp fc a1 b0 +double_0)) mt
				(list (doubles kind a1 b1 id +double_0) (doubles kind (+ a1 r) b1 id +double_0) (doubles kind (+ a1 r) b0 id +double_0) (doubles kind a1 b0 id +double_0)))
			(list (list (fp fc a0 b0 +double_0) (fp fc a1 b0 +double_0) (fp fc a1 b0 ir) (fp fc a0 b0 ir)) up
				(list (doubles kind a0 b0 id +double_0) (doubles kind a1 b0 id +double_0) (doubles kind a1 (+ b0 r) id +double_0) (doubles kind a0 (+ b0 r) id +double_0)))
			(list (list (fp fc a0 b1 ir) (fp fc a1 b1 ir) (fp fc a1 b1 +double_0) (fp fc a0 b1 +double_0)) down
				(list (doubles kind a0 b1 id +double_0) (doubles kind a1 b1 id +double_0) (doubles kind a1 (+ b1 r) id +double_0) (doubles kind a0 (+ b1 r) id +double_0))))))

(defun f-box (sv fc s0 s1 y0 y1 o0 o1 kind id &optional under)
	; (f-box sv fc s0 s1 y0 y1 o0 o1 kind id [under])
	;a box on a face, from s0 to s1 along, y0 to y1 up and o0 to o1 out
	(defq p (fp fc s0 y0 o0) q (fp fc s1 y1 o1))
	(trim-box sv (min (first p) (first q)) y0 (min (third p) (third q))
		(max (first p) (first q)) y1 (max (third p) (third q)) kind id under))

(defun f-part (sv fc s0 s1 y0 y1 o0 o1 kind id sides)
	; (f-part sv fc s0 s1 y0 y1 o0 o1 kind id sides)
	;a box on a face, as (f-box), of only the sides of it that are seen:
	;any of :front, out, :back, in, :left at s0, :right at s1, :top and
	;:bottom
	(bind '(_ _ tx tz nx nz _) fc)
	(defq c (lambda (s y o m) (list (fp fc s y o) m)))
	(each (lambda (side)
			(bind '(ps n ms) (case side
				(:front (list (list (fp fc s0 y0 o1) (fp fc s1 y0 o1) (fp fc s1 y1 o1) (fp fc s0 y1 o1)) (doubles nx +double_0 nz)
					(list (doubles kind s0 y0 id +double_0) (doubles kind s1 y0 id +double_0) (doubles kind s1 y1 id +double_0) (doubles kind s0 y1 id +double_0))))
				(:back (list (list (fp fc s1 y0 o0) (fp fc s0 y0 o0) (fp fc s0 y1 o0) (fp fc s1 y1 o0)) (doubles (neg nx) +double_0 (neg nz))
					(list (doubles kind s1 y0 id +double_0) (doubles kind s0 y0 id +double_0) (doubles kind s0 y1 id +double_0) (doubles kind s1 y1 id +double_0))))
				(:left (list (list (fp fc s0 y0 o0) (fp fc s0 y0 o1) (fp fc s0 y1 o1) (fp fc s0 y1 o0)) (doubles (neg tx) +double_0 (neg tz))
					(list (doubles kind o0 y0 id +double_0) (doubles kind o1 y0 id +double_0) (doubles kind o1 y1 id +double_0) (doubles kind o0 y1 id +double_0))))
				(:right (list (list (fp fc s1 y0 o1) (fp fc s1 y0 o0) (fp fc s1 y1 o0) (fp fc s1 y1 o1)) (doubles tx +double_0 tz)
					(list (doubles kind o1 y0 id +double_0) (doubles kind o0 y0 id +double_0) (doubles kind o0 y1 id +double_0) (doubles kind o1 y1 id +double_0))))
				(:top (list (list (fp fc s0 y1 o1) (fp fc s1 y1 o1) (fp fc s1 y1 o0) (fp fc s0 y1 o0)) (const (doubles +double_0 +double_1 +double_0))
					(list (doubles kind s0 o1 id +double_0) (doubles kind s1 o1 id +double_0) (doubles kind s1 o0 id +double_0) (doubles kind s0 o0 id +double_0))))
				(:t (list (list (fp fc s0 y0 o0) (fp fc s1 y0 o0) (fp fc s1 y0 o1) (fp fc s0 y0 o1)) (const (doubles +double_0 +double_-1 +double_0))
					(list (doubles kind s0 o0 id +double_0) (doubles kind s1 o0 id +double_0) (doubles kind s1 o1 id +double_0) (doubles kind s0 o1 id +double_0))))))
			(city-quad sv ps (list n n n n) ms n))
		sides))

(defun f-opening (sv fc op r wall frame ci cj id)
	; (f-opening sv fc op r wall frame ci cj id)
	;an opening, (a0 a1 b0 b1 back bars), r deep in a wall of its kind:
	;its reveal, and at its back the glass in a frame of frame's kind, with
	;its glazing bars, :sash across or :mullion up, or a door in its
	;frame, a shutter, or the dark
	(bind '(a0 a1 b0 b1 back bars) op)
	(defq ir (neg r) fw +frame_w fd (+ ir +frame_d))
	(f-reveal sv fc a0 a1 b0 b1 r wall id)
	(case back
		(:glass
			(f-pane sv fc a0 a1 b0 b1 ir (case bars (:sash +pane_sash) (:mullion +pane_mullion) (:t +pane_plain)) ci cj id))
		(:door
			(f-pane sv fc a0 a1 b0 b1 (+ ir +leaf) +kind_door ci cj id))
		(:shutter (f-quad sv fc a0 a1 b0 b1 ir +kind_metal id))
		(:t (f-quad sv fc a0 a1 b0 b1 ir +kind_dark id))))

(defun f-wall (sv fc cs0 cs1 cy0 cy1 ops wall id)
	; (f-wall sv fc cs0 cs1 cy0 cy1 ops wall id)
	;a cell of wall, from cs0 to cs1 along and cy0 to cy1 up, round its
	;openings, side by side from the start, each (a0 a1 b0 b1 ...): the
	;piers between them and the wall under and over each
	(defq at cs0)
	(each (lambda ((a0 a1 b0 b1 &rest _))
			(if (> a0 at) (f-quad sv fc at a0 cy0 cy1 +double_0 wall id))
			(if (> b0 cy0) (f-quad sv fc a0 a1 cy0 b0 +double_0 wall id))
			(if (< b1 cy1) (f-quad sv fc a0 a1 b1 cy1 +double_0 wall id))
			(setq at a1))
		ops)
	(if (< at cs1) (f-quad sv fc at cs1 cy0 cy1 +double_0 wall id)))

(defun cell-openings (k cs0 cs1 cy0 cy1 shop door)
	; (cell-openings k cs0 cs1 cy0 cy1 shop door) -> ((a0 a1 b0 b1 back bars) ...)
	;the openings of a cell of a wall of kind k, a shop front's if shop,
	;its doorway if door, each by its part of the cell, in hundredths
	(defq w (- cs1 cs0) h (- cy1 cy0)
		op (lambda (f0 f1 g0 g1 back bars)
			(list (+ cs0 (* w +hundredth (n2d f0))) (+ cs0 (* w +hundredth (n2d f1)))
				(+ cy0 (* h +hundredth (n2d g0))) (+ cy0 (* h +hundredth (n2d g1))) back bars)))
	(cond
		((and shop door) (list (op 5 27 12 85 :glass :nil) (op 30 70 0 78 :door :nil) (op 73 95 12 85 :glass :nil)))
		(shop (list (op 5 95 12 85 :glass :mullion)))
		((= k 11) (list (op 2 98 35 90 :glass :mullion)))
		((= k 12) (list (op 30 70 30 85 :glass :sash)))
		((= k 13) (list (op 10 45 35 85 :glass :mullion) (op 55 90 20 85 :glass :nil)))
		((list (op 25 75 30 80 :dark :nil)))))

(defun facade (sv m)
	; (facade sv m)
	;a building's box's walls as it is made near: cell by cell, each bay of each
	;storey its wall round its openings, their reveals, glass, frames and
	;doors; a glass tower's panes and transoms; a shed's cladding and its
	;roller door
	(bind '(x0 z0 x1 z1 y0 y1 kind id) m)
	(bind '(storey bay) (storey-of kind))
	(defq k (n2i kind) floors (n2i (floor (+ (/ (- y1 y0) storey) +double_1/2)))
		shop_floor (and (or (= k 11) (= k 12)) (< y0 (+ (city-height-near x0 z0) +double_1)))
		wall (case k (11 +wall_panel) (12 +wall_brick) (13 +wall_render) (14 +wall_clad) (:t +wall_ruin))
		r (case k (12 +reveal_brick) (15 +reveal_ruin) (:t +reveal))
		frame (if (= k 11) +kind_frame_dark +kind_frame_light)
		long_x (>= (- x1 x0) (- z1 z0)))
	(each (lambda (face)
			(defq fc (face-of face) wide (elem-get fc 6) bays (max 1 (n2i (floor (+ (/ wide bay) +double_1/2))))
				part (/ wide (n2d bays)))
			(case k
				(10 ;glass: a pane a cell, a transom at each floor
					(each! (lambda ()
							(defq i (% (!) bays) j (/ (!) bays) cs0 (* (n2d i) part) cy0 (+ y0 (* (n2d j) storey)))
							(f-pane sv fc cs0 (+ cs0 part) cy0 (+ cy0 storey) +double_0 +pane_plain (n2d i) (n2d j) id)
							(if (> j 0) (f-part sv fc cs0 (+ cs0 part) (- cy0 +transom) (+ cy0 +transom) +double_0 +transom_out +kind_metal id '(:front :top :bottom))))
						'() 0 (* bays floors)))
				(14 ;a shed: its cladding, a roller door in the middle of one long
					;face
					(cond
						((and (= (!) 0) long_x)
							(defq dw (min +roller_wide (* wide +two_fifths)) dh (min +roller_high (* (- y1 y0) (const (n2d 0.75))))
								a0 (* (- wide dw) +double_1/2) op (list a0 (+ a0 dw) y0 (+ y0 dh) :shutter :nil))
							(f-wall sv fc +double_0 wide y0 y1 (list op) wall id)
							(f-opening sv fc op r wall frame +double_0 +double_0 id))
						((and (= (!) 1) (not long_x))
							(defq dw (min +roller_wide (* wide +two_fifths)) dh (min +roller_high (* (- y1 y0) (const (n2d 0.75))))
								a0 (* (- wide dw) +double_1/2) op (list a0 (+ a0 dw) y0 (+ y0 dh) :shutter :nil))
							(f-wall sv fc +double_0 wide y0 y1 (list op) wall id)
							(f-opening sv fc op r wall frame +double_0 +double_0 id))
						(:t (f-quad sv fc +double_0 wide y0 y1 +double_0 wall id))))
				(:t ;the rest: each cell round its openings
					(each! (lambda ()
							(defq i (% (!) bays) j (/ (!) bays) cs0 (* (n2d i) part) cy0 (+ y0 (* (n2d j) storey))
								ops (cell-openings k cs0 (+ cs0 part) cy0 (+ cy0 storey) (and shop_floor (= j 0)) (door? i id)))
							(f-wall sv fc cs0 (+ cs0 part) cy0 (+ cy0 storey) ops wall id)
							(each (lambda (op) (f-opening sv fc op r wall frame (n2d i) (n2d j) id)) ops))
						'() 0 (* bays floors)))))
		(list (list x0 z1 x1 z1 +double_0 +double_1) (list x1 z1 x1 z0 +double_1 +double_0)
			(list x1 z0 x0 z0 +double_0 +double_-1) (list x0 z0 x0 z1 +double_-1 +double_0))))

(defun ruin-top (sv m)
	; (ruin-top sv m)
	;a ruin's top storey, its roof gone: each bay of each wall broken off,
	;each half of it at a height of its own, some to nothing, seen from
	;without and within, its top and its broken ends
	(bind '(x0 z0 x1 z1 _ y1 kind id) m)
	(bind '(storey bay) (storey-of kind))
	(defq yb (- y1 storey) hh (rnd-hash (n2i (* id +hash_scale)) (n2i x0) (n2i z1))
		roll (lambda () (setq hh (rnd-hash-next hh)) (rnd-hash-unit hh)))
	(each (lambda (face)
			(defq fc (face-of face) wide (elem-get fc 6) bays (max 1 (n2i (floor (+ (/ wide bay) +double_1/2)))))
			(each! (lambda ()
					(defq a (/ (* wide (n2d (!))) (n2d (* bays 2))) b (/ (* wide (n2d (inc (!)))) (n2d (* bays 2))) r (roll))
					(if (> r +ruin_gone)
						(f-part sv fc a b yb (+ yb (* storey r +ruin_most)) (neg +reveal_ruin) +double_0 +wall_ruin id
							'(:front :back :top :left :right))))
				'() 0 (* bays 2)))
		(list (list x0 z1 x1 z1 +double_0 +double_1) (list x1 z1 x1 z0 +double_1 +double_0)
			(list x1 z0 x0 z0 +double_0 +double_-1) (list x0 z0 x0 z1 +double_-1 +double_0))))

(defun city-buildings (plan tile gone)
	; (city-buildings plan tile gone) -> floats
	;a tile's buildings by its number, as they are seen far off, the
	;corners of their triangles; but those gone, a doubles of their numbers,
	;broken into their sub-objects
	(defq s (solid-make) ti (% tile +tiles) tj (/ tile +tiles))
	(setq *plan_making* plan *far_mark* +double_1)
	(each! (lambda ()
			(each (# (unless (some (lambda (id) (= id (elem-get %0 7))) gone) (box-faces s %0)))
				(city-masses plan (+ (* ti +tile_blocks) (% (!) +tile_blocks)) (+ (* tj +tile_blocks) (/ (!) +tile_blocks)))))
		'() 0 (* +tile_blocks +tile_blocks))
	(nums-convert (solid-verts s) (floats)))

(defun city-buildings-box (tile)
	; (city-buildings-box tile) -> (lo hi)
	;the box a tile's buildings are in, up to the tallest
	(bind '(lo hi) (city-tile-box tile))
	(list lo (doubles (first hi) +tallest (third hi))))

;a building made of its parts, parts.inc: its walls' cells and its
;floors' bay squares, (city-live), and how the lines of its details are
;cut, (live-frame)

(defun live-depth (k)
	; (live-depth k) -> (r hz)
	;how deep a wall of kind k is, its reveal, and where its middle is, out
	;from its face: a glass tower's out to its transom, the rest in
	(defq r (case k (12 +reveal_brick) (15 +reveal_ruin) (10 +transom_out) (:t +reveal)))
	(list r (if (= k 10) (* r +double_1/2) (* r +double_-1/2))))

(defun city-live (plan m)
	; (city-live plan m) -> (floors perim cells slabs)
	;a building's box as it is made live: how many storeys, how many bays
	;round it, each cell of its walls, (k part storey shop door middle turn
	;at), along the walls a storey at a time from the foot, its middle,
	;the turn of its face, a quaternion, and where it starts along its
	;face and up, which bay and storey; and its floors, each
	;(middle dims at), a storey at a time, the roof last
	(bind '(x0 z0 x1 z1 y0 y1 kind id) m)
	(bind '(storey bay) (storey-of kind))
	(setq *plan_making* plan)
	(defq k (n2i kind) floors (max 1 (n2i (floor (+ (/ (- y1 y0) storey) +double_1/2))))
		shop_floor (and (or (= k 11) (= k 12)) (< y0 (+ (city-height-near x0 z0) +double_1)))
		faces (map (lambda (face) (face-of face))
			(list (list x0 z1 x1 z1 +double_0 +double_1) (list x1 z1 x1 z0 +double_1 +double_0)
				(list x1 z0 x0 z0 +double_0 +double_-1) (list x0 z0 x0 z1 +double_-1 +double_0)))
		splits (map (lambda (fc) (max 1 (n2i (floor (+ (/ (elem-get fc 6) bay) +double_1/2))))) faces)
		perim (reduce + splits 0) cells (list) slabs (list) up (const (doubles +double_0 +double_1 +double_0)))
	(bind '(_ hz) (live-depth k))
	(times floors
		(defq j (!))
		(each (lambda (fc bays)
				(defq part (/ (elem-get fc 6) (n2d bays)) turn (quat-axis-angle up (* (n2d (!)) +double_hpi)))
				(times bays
					(defq i (!) cs0 (* (n2d i) part) cy0 (+ y0 (* (n2d j) storey)))
					(push cells (list k part storey (and shop_floor (= j 0)) (door? i id)
						(fp fc (+ cs0 (* part +double_1/2)) (+ cy0 (* storey +double_1/2)) hz) turn
						(doubles cs0 cy0 (n2d i) (n2d j))))))
			faces splits))
	;the floors, a slab a bay square, inside the walls
	(bind '(r _) (live-depth k))
	(defq ni (first splits) nj (second splits) ax (+ x0 r) az (+ z0 r)
		dx (/ (- x1 x0 r r) (n2d ni)) dz (/ (- z1 z0 r r) (n2d nj)))
	(times floors
		(defq top (+ y0 (* (n2d (inc (!))) storey)))
		(times (* ni nj)
			(defq c (!) sx (+ ax (* (n2d (% c ni)) dx)) sz (+ az (* (n2d (/ c ni)) dz)))
			(push slabs (list (doubles (+ sx (* dx +double_1/2)) (- top (* +roof_slab +double_1/2)) (+ sz (* dz +double_1/2)))
				(doubles dx +roof_slab dz) (doubles sx sz)))))
	(list floors perim cells slabs ni nj))

(defun counted (n f)
	; (counted n f) -> list
	;(f 0) to (f (dec n)), a list
	(defq out (list))
	(times n (push out (f (!))))
	out)

(defun live-frame (m)
	; (live-frame m) -> (cuts frame)
	;a building's box made live, how it is cut: the lines of its bays and
	;storeys, x y and z, and its own numbers, (x0 z0 x1 z1 y0 y1 r dx dz ni
	;nj floors storey splits lens offs perim), for (live-part)
	(bind '(x0 z0 x1 z1 y0 y1 kind id) m)
	(bind '(storey bay) (storey-of kind))
	(defq k (n2i kind) floors (max 1 (n2i (floor (+ (/ (- y1 y0) storey) +double_1/2))))
		w (- x1 x0) d (- z1 z0) lens (list w d w d)
		splits (map (# (max 1 (n2i (floor (+ (/ %0 bay) +double_1/2))))) lens)
		offs (list 0 (first splits) (+ (first splits) (second splits)) (+ (first splits) (second splits) (third splits)))
		perim (reduce + splits 0) ni (first splits) nj (second splits))
	(bind '(r _) (live-depth k))
	(list (list (counted (dec ni) (# (+ x0 (/ (* w (n2d (inc %0))) (n2d ni)))))
			(cat (counted (dec floors) (# (+ y0 (* storey (n2d (inc %0)))))) (list y1))
			(counted (dec nj) (# (+ z0 (/ (* d (n2d (inc %0))) (n2d nj))))))
		(list x0 z0 x1 z1 y0 y1 r (/ (- w r r) (n2d ni)) (/ (- d r r) (n2d nj)) ni nj floors storey splits lens offs perim)))

(defun live-part (p frame)
	; (live-part p frame) -> (0 c) | (1 c)
	;the part a place is on, of a building's frame, (live-frame): a cell of
	;its walls, (city-live), the nearest face's bay at its storey, or on the
	;roof a slab of its top floor
	(bind '(px py pz) p)
	(bind '(x0 z0 x1 z1 y0 y1 r dx dz ni nj floors storey splits lens offs perim) frame)
	(defq outs (list (- pz z1) (- px x1) (- z0 pz) (- x0 px)) most (reduce max outs) f (find most outs))
	(cond
		((>= py (- y1 +cut_near))
			(list 1 (+ (* (dec floors) ni nj)
				(max 0 (min (dec ni) (n2i (floor (/ (- px x0 r) dx)))))
				(* ni (max 0 (min (dec nj) (n2i (floor (/ (- pz z0 r) dz)))))))))
		(:t (defq along (elem-get (list (- px x0) (- z1 pz) (- x1 px) (- pz z0)) f) bays (elem-get splits f))
			(list 0 (+ (* (max 0 (min (dec floors) (n2i (floor (/ (- py y0) storey))))) perim) (elem-get offs f)
				(max 0 (min (dec bays) (n2i (floor (/ (* along (n2d bays)) (elem-get lens f)))))))))))

;a building as a tree of parts
(import "./parts.inc")

;module
(export-symbols '(city-parcels city-masses city-buildings city-buildings-box box-plinth
	facade box-roof box-details wall-furniture storey-of base-of foot-of mass-top city-live
	parts-building parts-node parts-meet live-frame parts-ids parts-tree parts-tree-str
	parts-kept leaf-shape leaf-expand leaf-inst leaf-key leaf-base))
(env-pop)
