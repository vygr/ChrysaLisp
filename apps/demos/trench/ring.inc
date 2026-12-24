;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The ring of Trench: a battle station, a ring fixed in space, its axis the
; world's z, and round its inner face, along its middle, the trench.
;
; A place on the ring is how far along its middle it is, along, metres, 0
; to +ring_round and round again. The trench runs straight round the
; ring's middle and meets itself after a lap. Its frame there,
; (ring-frame): the middle of
; the trench's mouth, its way along, its up, in toward the axis, and its
; across, to the left. The trench is a section swept along that frame,
; lib/mesh/sweep.inc along lib/mesh/path.inc: the station's face a strip
; each side, the walls and the floor, and the slab under it closed off, a
; solid, each face of its own normal, so the metal's edges are sharp.
;
; A chunk is +chunk_long metres of it, +chunk_steps samples, 192 of them
; round, made from the seed and its number alone, (ring-chunk), so any
; child of a farm makes any chunk the same.
;
; Each corner of a chunk is its place, 1, its normal, and its marks: how
; far along the ring it is, how far round the section, and its kind, the
; face, a wall, the floor or under, as the shaders want them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/math/random.inc")
(import "lib/mesh/path.inc")
(import "lib/mesh/solid.inc")
(import "lib/mesh/sweep.inc")
(import "lib/mesh/member.inc")

;the records of the ring, each a list, its fields by name: a section of
;the trench, (ring-shape)
(enums +shape 0
	(enum set_l ledge_l bevel_l set_r ledge_r bevel_r gutter rib))
;a beacon, (ring-beacon)
(enums +beacon 0
	(enum at way up across side along))
;a building, (ring-buildings)
(enums +building 0
	(enum along across wide long high target green))
;what crosses the trench, (ring-crossings)
(enums +crossing 0
	(enum along top bottom from to))

;module
(env-push)

;the chunks round, how long each is and its samples, the ring round its
;middle and its radius; the trench's width and depth, the face each side
;of it and the slab under the floor
(defq +ring_chunks 192 +chunk_long (n2d 128) +chunk_steps 64
	+chunk_step (/ (n2d 128) (n2d 64))
	+ring_round (* (n2d 192) (n2d 128))
	+ring_radius (/ (* (n2d 192) (n2d 128)) +double_2pi)
	+trench_wide (n2d 37.5) +trench_deep (n2d 35) +face_wide (n2d 250) +slab_deep (n2d 60)
	;the kinds of face, as the shaders know them, a target building's last
	+kind_face +double_0 +kind_wall +double_1 +kind_floor +double_2 +kind_under +double_3 +kind_target +double_4 +kind_green (n2d 20)
	;how the section varies along: a stretch, how long its start eases from
	;the last, how deep a gutter is and half its width, a rib's depth and
	;how many samples apart, and the shares of stretches with a set back
	;wall, a gutter and ribs
	+stretch_long (n2d 96) +stretch_ease (n2d 8) +gutter_deep (n2d 1.2) +gutter_half (n2d 1.5)
	+rib_deep (n2d 0.8) +rib_every 8 +setback_share (n2d 0.35) +gutter_share +double_1/2 +rib_share +double_1/2
	;the spokes: how many, every so many chunks, the chunk of each's foot of
	;those; how high the knot its legs meet at, how far out on the face its
	;legs stand and how far apart along, how thick a leg; the slot through
	;its braces, how tall, its middle the seed's between two depths, and how
	;far apart along its two braces are and how thick; the shaft's width,
	;and the hub's radius and length
	+spokes 16 +spoke_every 12 +spoke_foot 6 +knot_high (n2d 240) +leg_out (n2d 10) +leg_apart (n2d 18)
	+leg_wide (n2d 6) +slot_tall (n2d 11) +slot_least (n2d 12) +slot_most (n2d 24) +brace_apart (n2d 14)
	+brace_thick +double_3 +shaft_wide (n2d 34) +hub_radius (n2d 320) +hub_long (n2d 300)
	;how far in its legs lean to the knot, the beam across the lip's height
	;over it, width and depth, how far braces stay off the lip and floor and
	;reach past the walls, how far the shaft sinks into the knot and the hub
	+knot_lean (n2d 0.3) +beam_over +double_-3 +beam_wide +double_8 +beam_deep +double_6
	+brace_margin +double_2 +brace_reach +double_4 +shaft_sink (n2d 20)
	;the stretches' set backs, ledges and bevels, least and how much more
	+setback_least +double_2 +setback_more +double_4 +ledge_least +double_10 +ledge_more (n2d 12)
	+bevel_step (n2d 1.5) +bevel_steps +double_3
	;the furniture of a chunk: the shares of chunks with a bridge and with a
	;catwalk, none within so many chunks of a spoke's foot; a bridge's width
	;along, how far over the lip, its least and most depth under; a
	;catwalk's width, thickness, least and most depth, its rails' height and
	;thickness; how far either way of the chunk's middle it may be
	+bridge_share (n2d 0.22) +catwalk_share (n2d 0.2) +clear_of_spoke 2
	+bridge_wide (n2d 10) +bridge_over +double_2 +bridge_least +double_6 +bridge_most (n2d 18)
	+catwalk_wide +double_3 +catwalk_thick (n2d 0.8) +catwalk_least +double_10 +catwalk_most (n2d 28)
	+rail_high (n2d 1.1) +rail_thick (n2d 0.08) +furniture_spread (n2d 40)
	;a jut out from one wall, to go round: the share of chunks with one,
	;how far along it is, the least and most of the trench's width it
	;reaches across, the share of them from over the lip to the floor, a
	;lesser one's least and most height and how deep its top may be at
	;most, and how far into the wall it is set, past a set back's
	+jut_share (n2d 0.14) +jut_long +double_8 +jut_least (n2d 0.4) +jut_most (n2d 0.65)
	+jut_tall_share +double_1/2 +jut_high_least +double_8 +jut_high_most (n2d 16) +jut_top_most (n2d 20)
	+jut_in +double_8
	;how far over the lip a tall jut, a chicane's and a pillar stand, higher
	;than the craft flies, so they are gone round, not over
	+stand_over (n2d 18)
	;a chicane, two juts from over the lip to the floor out of either wall,
	;each just past the middle, to weave round: the share of chunks with one,
	;how far apart along its juts are, least and more, how far across
	;each reaches, least and most, and how far either way of the chunk's
	;middle it may be; and how far apart along what stands of two chunks
	;must be, (ring-furniture)
	+chicane_share (n2d 0.07) +chicane_apart (n2d 140) +chicane_more (n2d 50) +stand_apart (n2d 220)
	+chicane_least (n2d 0.5) +chicane_most (n2d 0.58) +chicane_spread +double_10
	;a pillar from over the lip to the floor, to pass either side: the share
	;of chunks with one, its width across, least and more, its thickness
	;along, and how far either way of the middle it may stand
	+pillar_share (n2d 0.09) +pillar_wide +double_4 +pillar_more +double_3 +pillar_long +double_5
	+pillar_off +double_8
	;the buildings on the face either side: so many a chunk a side, how
	;near the trench's lip and how far out, the share that are towers, a
	;block's least and most footprint and height, a tower's, how far from a
	;spoke's foot they keep, the share that are marked, and of those the
	;part green, the rest targets, marked red, the only ones that can be
	;blown up, the hits one takes, so many and one more
	;each so high, and how high what is left of one that is
	+marked_share (n2d 0.2) +green_part +double_1/2 +green_paint 2 +target_hits_least 1 +target_hits_high (n2d 12) +stump_high +double_3 +buildings 5 +build_near (n2d 14) +build_far (- +face_wide (n2d 40)) +tower_share (n2d 0.08)
	+block_least +double_8 +block_more (n2d 34) +block_low +double_5 +block_high (n2d 28)
	+tower_least +double_6 +tower_more +double_8 +tower_low (n2d 40) +tower_high (n2d 60) +build_clear (n2d 70)
	;the wall turrets: of each level, easy, normal and hard, the shares of
	;chunks with one or more, two or more, and three; the least and most
	;depth they are mounted at, all up the wall but over a ledge, and how
	;far under a ledge they keep
	+turret_share_easy (n2d 0.3) +turrets_share_easy (n2d 0.08)
	+turret_share (n2d 0.4) +turrets_share (n2d 0.15)
	+turret_share_hard (n2d 0.8) +turrets_share_hard +double_1/2 +turret_cluster_hard +double_1/4
	+turret_least +double_5 +turret_most (n2d 30) +turret_clear +double_3
	;the share of turrets that stand on the floor, not a wall, and how far
	;out from the middle, least and most, clear of the gutter and the bevels
	+turret_floor_share +double_1/4 +turret_floor_least +double_5 +turret_floor_most (n2d 12)
	;a battery of guns in place of a chunk's turrets, (ring-turrets): a
	;line of four across the floor, or a block of four on a wall, two along
	;and two down, so far apart each way
	+battery_apart +double_10
	;the port: how far before the lap's end it is, its hatch's radius and
	;its rim's, how high the rim stands, and the chunks round it kept clear
	+port_before (n2d 250) +port_radius +double_5 +rim_radius +double_7 +rim_high (n2d 1.2) +port_clear 3)

(defun ring-sun (seed)
	; (ring-sun seed) -> doubles
	;the way to the sun of a seed in the trench's own frame, across, up and
	;along, fixed for its run, as if the ring turned with the run: every
	;stretch of the trench lit the same way, so what is baked of a chunk is
	;of its shape alone. Never high over the trench nor along it, so a wall
	;always throws its shadow in: 25 to 55 degrees up, and seen from above
	;within 60 of square across it, from the left or the right, so ahead
	;and lighting what faces the craft, or behind and lighting it from the
	;back
	(bind '(u v w) (rnd-picks (logxor seed 0x5a5a5a5) 3))
	(defq high (+ (const (n2d 0.436)) (* (const (n2d 0.524)) u))
		round (* (- (* +double_2 v) +double_1) (const (n2d 1.047)))
		side (if (< w +double_1/2) +double_1 +double_-1) flat (cos high))
	(doubles (* side flat (cos round)) (sin high) (* flat (sin round))))

(defun ring-sun-at (sun frame)
	; (ring-sun-at sun frame) -> doubles
	;the way to the sun in the world at a frame of the trench, (ring-frame)
	(bind '(& way up across) frame)
	(nums-add (nums-add (nums-scale across (first sun)) (nums-scale up (second sun))) (nums-scale way (third sun))))

;the warning beacons, as ./trench.shader has them: how far apart along
;each lip, the right wall's row half way between the left's, how many a
;row, how far in from the wall and down from the lip a lamp is; how fast a
;beam turns, a second, and how much its start moves a metre along
(defq +beacon_apart (n2d 192) +beacon_count 128 +beacon_in (n2d 2.2) +beacon_deep (n2d 2.5)
	+beacon_turn (n2d 7.5) +beacon_phase (n2d 0.37))

(defun ring-frame (along)
	; (ring-frame along) -> (origin way up across)
	;the trench at along: the middle of its mouth, the way along it, in
	;toward the ring's axis, and to the left, of length 1
	(defq a (/ along +ring_radius) c (cos a) s (sin a)
		way (doubles (neg s) c +double_0) up (doubles (neg c) (neg s) +double_0))
	(list (doubles (* +ring_radius c) (* +ring_radius s) +double_0) way up (vec-cross-3d way up)))

(defun ring-beacon (row n)
	; (ring-beacon row n) -> (at way up across side along)
	;beacon n of a row, 0 the left wall's, 1 the right's: where its lamp
	;is, the trench's frame there, its side, 1 the left and -1 the right,
	;and how far along it is
	(defq along (+ (* (n2d n) +beacon_apart) (if (= row 0) +double_0 (* +beacon_apart +double_1/2)))
		side (if (= row 0) +double_1 +double_-1))
	(bind '(o way up across) (ring-frame along))
	(list (nums-add o (nums-add (nums-scale across (* side (- (* +trench_wide +double_1/2) +beacon_in)))
			(nums-scale up (neg +beacon_deep))))
		way up across side along))

(defun ring-beam (beacon seconds)
	; (ring-beam beacon seconds) -> doubles
	;the way a beacon's beam points at a time: turning about its up, swung
	;out over the trench and along it, a little down
	(enum-bind +beacon beacon way up across side along)
	(defq a (+ (* seconds +beacon_turn) (* along +beacon_phase)))
	(vec-norm (nums-add (nums-scale way (cos a))
		(nums-add (nums-scale across (* (neg side) (abs (sin a)))) (nums-scale up +double_-1/4)))))

(defun ring-beacon-near (row along)
	; (ring-beacon-near row along) -> num
	;the number of the beacon of a row nearest a place so far along
	(% (+ (n2i (+ (/ (- along (if (= row 0) +double_0 (* +beacon_apart +double_1/2))) +beacon_apart) +double_1/2))
		+beacon_count) +beacon_count))

(defun ring-place (p)
	; (ring-place p) -> (along across depth)
	;where a place in the world is in the trench's terms: how far along the
	;ring, how far to the left of the trench's middle and how deep under
	;its mouth
	(bind '(x y z) p)
	(defq a (atan2 y x) along (* (if (< a +double_0) (+ a +double_2pi) a) +ring_radius))
	(list along z (- (sqrt (+ (* x x) (* y y))) +ring_radius)))

(defun ring-solid? (p)
	; (ring-solid? p) -> :t | :nil
	;is a place in the station: under the trench's floor, or under the face
	;beside the trench; over the trench and over the face is open
	(bind '(& across depth) (ring-place p))
	(or (> depth +trench_deep) (and (> depth +double_0) (> (abs across) (* +trench_wide +double_1/2)))))

;the nearest a line from a place meets the ring, worked out, not looked
;for: the floor and the face are round the ring's axis, so where the line
;is so far from it is a quadratic of how far along it, and the walls are
;flat, the trench running straight round its middle; how near a meeting
;may be, so a line from a place on a face does not meet that face again
(defq +hit_least (n2d 0.001))

(defun ring-hit-round (p d far radius ok)
	; (ring-hit-round p d far radius ok) -> num
	;how far along the line from p of way d it first meets the round so far
	;from the axis, where ok says a place on it is solid, else far
	(defq a (+ (* (first d) (first d)) (* (second d) (second d)))
		b (* +double_2 (+ (* (first p) (first d)) (* (second p) (second d))))
		c (- (+ (* (first p) (first p)) (* (second p) (second p))) (* radius radius))
		disc (- (* b b) (* +double_4 a c)) best far)
	(when (and (> a +double_0) (>= disc +double_0))
		(defq root (sqrt disc))
		(each (lambda (t)
				(and (> t +hit_least) (< t best) (ok (+ (third p) (* (third d) t))) (setq best t)))
			(list (/ (- (neg b) root) (* +double_2 a)) (/ (+ (neg b) root) (* +double_2 a)))))
	best)

(defun ring-hit (p d far)
	; (ring-hit p d far) -> num
	;how far along the line from p of way d, of length 1, it first meets the
	;ring: the trench's floor or walls, or the face beside it; far if it
	;meets none of them before
	(defq hw (* +trench_wide +double_1/2) deep (+ +ring_radius +trench_deep)
		best (ring-hit-round p d far deep (# (< (abs %0) hw))))
	(setq best (ring-hit-round p d best +ring_radius (# (< hw (abs %0) +face_wide))))
	(when (> (abs (third d)) +hit_least)
		(each (lambda (side)
				(defq t (/ (- (* side hw) (third p)) (third d)))
				(when (and (> t +hit_least) (< t best))
					(defq x (+ (first p) (* (first d) t)) y (+ (second p) (* (second d) t)) r (sqrt (+ (* x x) (* y y))))
					(if (< +ring_radius r deep) (setq best t))))
			(list +double_1 +double_-1)))
	best)

(defun ring-sight? (a b)
	; (ring-sight? a b) -> :t | :nil
	;can a be seen from b, the line between them clear of the station at a
	;quarter, half and three quarters of the way
	(notany (lambda (t) (ring-solid? (nums-add a (nums-scale (nums-sub b a) t))))
		(const (doubles +double_1/4 +double_1/2 (n2d 0.75)))))

(defun ring-spine (k)
	; (ring-spine k) -> spine
	;the path of chunk k, its samples, lib/mesh/path.inc
	(defq origins (list) acrosses (list) unders (list) ways (list) ups (list) alongs (doubles))
	(each! (lambda ()
			(defq along (+ (* (n2d k) +chunk_long) (* (n2d (!)) +chunk_step)))
			(bind '(o w u x) (ring-frame along))
			(push origins o) (push acrosses x) (push unders (nums-scale u +double_-1))
			(push ways w) (push ups u) (push alongs along))
		'() 0 (inc +chunk_steps))
	(path-frames origins acrosses unders ways ups (fill (doubles) (inc +chunk_steps) +double_0)
		+double_0 alongs))

;how the section is at a stretch of the trench: the set back of the upper
;wall each side and the depth of its ledge, the bevel where the wall meets
;the floor each side, the gutter's depth, and if it has ribs, each a number
;of the seed and the stretch, so the same every time
(defun ring-stretch (seed n)
	; (ring-stretch seed n) -> (set_l ledge_l bevel_l set_r ledge_r bevel_r gutter ribs)
	(defq u (# (rnd-hash-unit (rnd-hash seed n %0)))
		bevel (# (* (n2d (n2i (* %0 +bevel_steps))) +bevel_step)))
	(list (if (< (u 0) +setback_share) (+ +setback_least (* +setback_more (u 1))) +double_0) (+ +ledge_least (* +ledge_more (u 2)))
		(bevel (u 3))
		(if (< (u 4) +setback_share) (+ +setback_least (* +setback_more (u 5))) +double_0) (+ +ledge_least (* +ledge_more (u 6)))
		(bevel (u 7))
		(if (< (u 8) +gutter_share) +gutter_deep +double_0)
		(if (< (u 9) +rib_share) +double_1 +double_0)))

(defun ring-shape (seed g)
	; (ring-shape seed g) -> (set_l ledge_l bevel_l set_r ledge_r bevel_r gutter rib)
	;the section at sample g round the ring: its stretch's, eased at its start
	;from the last's, and a rib if the stretch has them and g is on one
	(defq along (* (n2d g) +chunk_step) n (n2i (/ along +stretch_long))
		t (max +double_0 (min +double_1 (/ (- along (* (n2d n) +stretch_long)) +stretch_ease)))
		t (* t t (- +double_3 (* +double_2 t)))
		now (ring-stretch seed n) was (ring-stretch seed (dec n))
		shape (map (# (+ (* %0 t) (* %1 (- +double_1 t)))) now was))
	(elem-set shape +shape_rib (if (and (> (elem-get now +shape_rib) +double_0) (= (% g +rib_every) 0)) +rib_deep +double_0))
	shape)

;the section at sample g, across to the left and under, counter clockwise
;looking back along, across to the left and up: the face to the left, its
;lip, the left wall set back and its ledge, the wall on down and its bevel,
;the floor and its gutter, the same up the right, the face to the right,
;and the slab under it all, each point its kind and where its edge's
;marks go from and to: an edge more up and down than across from its
;depth, one more across from how far across it is, each counted the way
;the edge goes, so a mark is at the same place in the world whatever the
;shape of the rest of the section, and the panels of one sample meet those
;of the next where a setback, ledge, bevel, gutter or rib eases in or out;
;an edge of nothing where a part is not there. A function, not a list kept, as a list's value prebound in a body
;is a form, and called
(defun ring-section (seed g)
	; (ring-section seed g) -> ((d drop kind from to) ...)
	(bind '(sl ll bl sr lr br gd rib) (ring-shape seed g))
	(defq hw (* +trench_wide +double_1/2) w (- hw rib) floor (- +trench_deep rib) gh +gutter_half
		pts (list
			(list +face_wide +double_0 +kind_face) (list (+ hw sl) +double_0 +kind_wall)
			(list (+ hw sl) ll +kind_floor) (list w ll +kind_wall)
			(list w (- floor bl) +kind_wall) (list (- w bl) floor +kind_floor)
			(list gh floor +kind_wall) (list gh (+ floor gd) +kind_floor)
			(list (neg gh) (+ floor gd) +kind_wall) (list (neg gh) floor +kind_floor)
			(list (- br w) floor +kind_wall) (list (neg w) (- floor br) +kind_wall)
			(list (neg w) lr +kind_floor) (list (neg (+ hw sr)) lr +kind_wall)
			(list (neg (+ hw sr)) +double_0 +kind_face) (list (neg +face_wide) +double_0 +kind_under)
			(list (neg +face_wide) +slab_deep +kind_under) (list +face_wide +slab_deep +kind_under))
		n (length pts))
	(map (lambda ((d drop kind))
			(bind '(d1 drop1 &ignore) (elem-get pts (% (inc (!)) n)))
			(defq dd (- d1 d) dy (- drop1 drop)
				from (if (>= (abs dy) (abs dd))
					(if (> dy +double_0) drop (neg drop))
					(if (< dd +double_0) (neg d) d)))
			(list d drop kind from (+ from (sqrt (+ (* dd dd) (* dy dy))))))
		pts))

(defun ring-marks (along d kind)
	; (ring-marks along d kind) -> doubles
	;what a corner is drawn with: how far along the ring, round the section
	;and its kind
	(doubles along d kind))

(defun ring-spoke-along (i)
	; (ring-spoke-along i) -> double
	;how far along the ring spoke i stands, the middle of its foot's chunk
	(* (+ (n2d (+ (* i +spoke_every) +spoke_foot)) +double_1/2) +chunk_long))

(defun ring-slot (seed i)
	; (ring-slot seed i) -> double
	;how deep the middle of the slot through spoke i's braces is
	(+ +slot_least (* (- +slot_most +slot_least) (rnd-hash-unit (rnd-hash seed i 77)))))

(defun ring-wall-span ()
	; (ring-wall-span) -> (from to)
	;how far across what spans the trench reaches, past either wall
	(defq out (+ (* +trench_wide +double_1/2) +bridge_over))
	(list (neg out) out))

(defun ring-braces (seed)
	; (ring-braces seed) -> ((along top bottom from to) ...)
	;what crosses the trench, each how far along its middle, the depths of
	;its top and its bottom, and from and to how far across, wall to wall
	;and past: a spoke's two braces, the slot between, and the beam over
	;the lip
	(defq out (list) half (* +slot_tall +double_1/2) bt (* +brace_thick +double_1/2) wide (ring-wall-span))
	(each! (lambda ()
			(defq at (ring-spoke-along (!)) g (ring-slot seed (!)))
			(push out (cat (list (- at +brace_apart) +brace_margin (- g half)) wide))
			(push out (cat (list (+ at +brace_apart) (+ g half) (- +trench_deep +brace_margin)) wide))
			(push out (cat (list at (- +beam_over (* +beam_deep +double_1/2)) (+ +beam_over (* +beam_deep +double_1/2))) wide)))
		'() 0 +spokes)
	out)

(defun ring-port ()
	; (ring-port) -> along
	;how far along the port is, in the trench's floor just before the lap's
	;end, where the run began
	(- +ring_round +port_before))

(defun ring-near-port? (k)
	; (ring-near-port? k) -> :t | :nil
	;is chunk k within so many of the port's, kept clear of furniture
	(< (abs (- k (n2i (/ (ring-port) +chunk_long)))) +port_clear))

(defun ring-furniture-of (seed k)
	; (ring-furniture-of seed k) -> ((kind along top bottom from to) ...)
	;what chunk k is dealt, before (ring-furniture) keeps what stands
	;apart from the chunk before's: a bridge, its deck from over the
	;lip to its depth, a catwalk at its depth, a jut out from a wall part
	;way across, from over the lip to the floor or between, a chicane of two
	;juts, or a pillar, each where along it is, the depths of its top and
	;bottom, and from and to how far across; none near a spoke's foot
	(defq u (# (rnd-hash-unit (rnd-hash seed k (+ 500 %0))))
		from_foot (abs (- (% k +spoke_every) +spoke_foot))
		at (+ (* (+ (n2d k) +double_1/2) +chunk_long) (* +furniture_spread (- (* +double_2 (u 1)) +double_1)))
		pick (u 0))
	(cond
		((or (<= from_foot +clear_of_spoke) (ring-near-port? k)) '())
		((< pick +bridge_share)
			(list (cat (list :bridge at (neg +bridge_over) (+ +bridge_least (* (- +bridge_most +bridge_least) (u 2))))
				(ring-wall-span))))
		((< pick (+ +bridge_share +catwalk_share))
			(defq c (+ +catwalk_least (* (- +catwalk_most +catwalk_least) (u 2))))
			(list (cat (list :catwalk at (- c +rail_high) (+ c (* +catwalk_thick +double_1/2))) (ring-wall-span))))
		((< pick (+ +bridge_share +catwalk_share +jut_share))
			;from the left wall or the right, so far across, and from the lip
			;to the floor or a block between
			(defq hw (* +trench_wide +double_1/2) wall (+ hw +setback_least +setback_more +jut_in)
				tip (- hw (* +trench_wide (+ +jut_least (* (- +jut_most +jut_least) (u 3))))))
			(if (< (u 4) +jut_tall_share)
				(defq top (neg +stand_over) bottom +trench_deep)
				(defq top (* +jut_top_most (u 5))
					bottom (min +trench_deep (+ top +jut_high_least (* (- +jut_high_most +jut_high_least) (u 6))))))
			(list (cat (list :jut at top bottom) (if (< (u 2) +double_1/2) (list tip wall) (list (neg wall) (neg tip))))))
		((< pick (+ +bridge_share +catwalk_share +jut_share +chicane_share))
			;out of the left wall first or the right, the second the other
			(defq hw (* +trench_wide +double_1/2) wall (+ hw +setback_least +setback_more +jut_in)
				mid (+ (* (+ (n2d k) +double_1/2) +chunk_long) (* +chicane_spread (- (* +double_2 (u 1)) +double_1)))
				half (* (+ +chicane_apart (* +chicane_more (u 2))) +double_1/2)
				tip1 (- hw (* +trench_wide (+ +chicane_least (* (- +chicane_most +chicane_least) (u 3)))))
				tip2 (- hw (* +trench_wide (+ +chicane_least (* (- +chicane_most +chicane_least) (u 4)))))
				side (if (< (u 5) +double_1/2) +double_1 +double_-1))
			(map (lambda (at s tip)
					(list :jut at (neg +stand_over) +trench_deep
						(if (> s +double_0) tip (neg wall)) (if (> s +double_0) wall (neg tip))))
				(list (- mid half) (+ mid half)) (list side (neg side)) (list tip1 tip2)))
		((< pick (+ +bridge_share +catwalk_share +jut_share +chicane_share +pillar_share))
			(defq c (* +pillar_off (- (* +double_2 (u 2)) +double_1)) w (* (+ +pillar_wide (* +pillar_more (u 3))) +double_1/2))
			(list (list :pillar at (neg +stand_over) +trench_deep (- c w) (+ c w))))
		('())))

(defun ring-furniture (seed k)
	; (ring-furniture seed k) -> ((kind along top bottom from to) ...)
	;what crosses the trench in chunk k, (ring-furniture-of): what stands,
	;a jut, a chicane's two or a pillar, is not there if any that stands
	;of the chunk before is nearer than +stand_apart, so there is room to
	;weave from the one side to the other between them
	(defq here (ring-furniture-of seed k))
	(if (some (lambda ((kind &ignore)) (find kind '(:jut :pillar))) here)
		;the chunk before chunk 0 is the last, a ring round behind
		(defq first_at (reduce (lambda (m (& at &ignore)) (min m at)) here +ring_round)
			last_at (reduce (lambda (m (kind at &ignore)) (if (find kind '(:jut :pillar)) (max m at) m))
				(ring-furniture-of seed (% (+ k (dec +ring_chunks)) +ring_chunks)) (neg +ring_round))
			last_at (if (= k 0) (- last_at +ring_round) last_at)
			here (if (< (- first_at last_at) +stand_apart) '() here)))
	here)

(defun ring-catwalks (seed)
	; (ring-catwalks seed) -> ((along top bottom) ...)
	;the catwalks round the ring, in order along, each where along it is
	;and the depths of its rails' top and its deck's bottom
	(defq out (list))
	(each! (lambda ()
			(each (lambda ((kind at top bottom &ignore)) (if (eql kind :catwalk) (push out (list at top bottom))))
				(ring-furniture seed (!))))
		'() 0 +ring_chunks)
	out)

(defun ring-crossings (seed)
	; (ring-crossings seed) -> ((along top bottom from to) ...)
	;all that crosses the trench round the ring, the spokes' braces and the
	;chunks' furniture, in order along, each where, the depths of its top
	;and bottom and from and to how far across, for what flies the trench
	;to keep out of
	(defq out (ring-braces seed))
	(each! (lambda () (each (lambda ((& at top bottom from to)) (push out (list at top bottom from to))) (ring-furniture seed (!))))
		'() 0 +ring_chunks)
	(sort out (# (if (< (elem-get %0 +crossing_along) (elem-get %1 +crossing_along)) -1 1))))

(defun ring-furnish (s seed k)
	; (ring-furnish s seed k)
	;chunk k's furniture into the solid s: a bridge's deck from wall to
	;wall and past them, a jut's block from in the wall out to its tip, or
	;a pillar's from its top to the floor; a catwalk is not, the app draws
	;it on its own, as it can be blown up, (ring-catwalks)
	(defq hw (* +trench_wide +double_1/2) out (+ hw +bridge_over)
		place (lambda (al ac dp) (bind '(o2 w2 u2 x2) (ring-frame al))
			(nums-add o2 (nums-add (nums-scale x2 ac) (nums-scale u2 (neg dp))))))
	(each (lambda ((kind at top bottom from to))
			(bind '(& way up &ignore) (ring-frame at))
			(cond
				((eql kind :jut)
					(defq mid (* (+ top bottom) +double_1/2))
					(member-box s (place at from mid) (place at to mid) +jut_long (- bottom top) up
						+kind_wall (const ring-marks)))
				((eql kind :pillar)
					(defq c (* (+ from to) +double_1/2))
					(member-box s (place at c top) (place at c bottom) (- to from) +pillar_long way
						+kind_wall (const ring-marks)))
				((eql kind :bridge)
					(defq mid (* (+ top bottom) +double_1/2))
					(member-box s (place at (neg out) mid) (place at out mid) +bridge_wide (- bottom top) up
						+kind_wall (const ring-marks)))))
		(ring-furniture seed k)))

(defun ring-buildings (seed k)
	; (ring-buildings seed k) -> ((along across wide long high target green) ...)
	;the buildings on the face beside chunk k, each where along and across
	;its middle is, its width across, length along and height, whether it
	;is a target, and whether, not a target, it is marked green, for the
	;orbital fire it calls down: blocks, most near the trench, and now and
	;then a tower; none on a spoke's foot
	(defq out (list) foot (= (% k +spoke_every) +spoke_foot))
	(each! (lambda ()
			(defq j (!) u (# (rnd-hash-unit (rnd-hash seed k (+ 900 (* j 8) %0))))
				side (if (< (u 0) +double_1/2) +double_1 +double_-1)
				out_at (+ (* +trench_wide +double_1/2) +build_near (* (- +build_far +build_near) (u 1) (u 1)))
				tower (< (u 2) +tower_share)
				wide (if tower (+ +tower_least (* +tower_more (u 3))) (+ +block_least (* +block_more (u 3))))
				long (if tower wide (+ +block_least (* +block_more (u 4))))
				high (if tower (+ +tower_low (* +tower_high (u 5))) (+ +block_low (* +block_high (u 5) (u 5)))))
			(unless (and foot (< out_at +build_clear))
				;of those marked, so many green, the rest targets
				(defq target (< (u 7) (const (* +marked_share (- +double_1 +green_part)))))
				(push out (list (* (+ (n2d k) (u 6)) +chunk_long) (* side (+ out_at (* wide +double_1/2))) wide long high
					target (and (not target) (< (u 7) +marked_share))))))
		'() 0 (* 2 +buildings))
	out)

(defun ring-turret-count (level pick)
	; (ring-turret-count level pick) -> 0 | 1 | 2 | 3
	;how many turrets a chunk has at a level, 0 easy to 2 hard, of a number
	;0 to 1 of the chunk: a chunk with turrets at a level has as many or
	;more at a harder, three spread along it as two are
	(cond
		((= level 0) (cond ((< pick +turrets_share_easy) 2) ((< pick +turret_share_easy) 1) (0)))
		((= level 1) (cond ((< pick +turrets_share) 2) ((< pick +turret_share) 1) (0)))
		((cond ((< pick +turret_cluster_hard) 3) ((< pick +turrets_share_hard) 2) ((< pick +turret_share_hard) 1) (0)))))

(defun ring-turrets (seed level)
	; (ring-turrets seed level) -> ((along side depth across) ...)
	;the turrets round the ring at a level, (ring-turret-count), in order
	;along, each where along, on which wall, 1 the left or -1 the right, or
	;0 the floor, how deep and how far across: on a wall anywhere up it but
	;where it is set back over a ledge, there under the ledge, as what is
	;solid and what a shot hits know only the wall under it; on the floor
	;either side of the gutter, on a rib if there is one: none on a spoke's
	;foot
	(defq out (list))
	(each! (lambda ()
			(defq k (!) u (# (rnd-hash-unit (rnd-hash seed k (+ 1300 %0)))) pick (u 0))
			(cond
				((or (= (% k +spoke_every) +spoke_foot) (ring-near-port? k)))
				;a battery: the share of chunks with one at each level, easy,
				;normal and hard; four across the floor so far out each side
				;of the gutter, or on a wall
				((< (u 400) (elem-get (const (doubles (n2d 0.04) +double_1/10 +double_1/4)) level))
					(defq at (* (+ (n2d k) +double_1/2) +chunk_long))
					(enum-bind +shape (ring-shape seed (n2i (/ at +chunk_step))) set_l ledge_l set_r ledge_r rib)
					(cond
						((< (u 401) +double_1/2)
							(each (lambda (across) (push out (list at +double_0 (- +trench_deep rib) across))) (const (doubles (n2d -11) (n2d -5.5) (n2d 5.5) (n2d 11)))))
						(:t (defq side (if (< (u 402) +double_1/2) +double_1 +double_-1)
								half (* +battery_apart +double_1/2)
								least (+ +turret_least half) most (- +turret_most half)
								depth (+ least (* (- most least) (u 403))))
							(if (< side +double_0) (setq set_l set_r ledge_l ledge_r))
							(and (> set_l +double_0) (< (- depth half) (+ ledge_l +turret_clear)) (setq depth (+ ledge_l +turret_clear half)))
							(each (lambda (da)
									(each (lambda (dd)
											(push out (list (+ at da) side (+ depth dd) (* side +trench_wide +double_1/2))))
										(list (neg half) half)))
								(list (neg half) half)))))
				(:t (defq n (ring-turret-count level pick) part (/ +double_1 (n2d (max 2 n))))
				(each! (lambda ()
						(defq j (* (!) 3))
						(defq at (* (+ (n2d k) (* (+ (n2d (!)) (u (+ j 1))) part)) +chunk_long)
							side (if (< (u (+ j 2)) +double_1/2) +double_1 +double_-1)
							depth (+ +turret_least (* (- +turret_most +turret_least) (u (+ j 3)))))
						(enum-bind +shape (ring-shape seed (n2i (/ at +chunk_step))) set_l ledge_l set_r ledge_r rib)
						(cond
							((< (u (+ 200 (!))) +turret_floor_share)
								(push out (list at +double_0 (- +trench_deep rib)
									(* side (+ +turret_floor_least (* (- +turret_floor_most +turret_floor_least) (u (+ 300 (!)))))))))
							(:t (if (< side +double_0) (setq set_l set_r ledge_l ledge_r))
								(and (> set_l +double_0) (< depth (+ ledge_l +turret_clear)) (setq depth (+ ledge_l +turret_clear)))
								(push out (list at side depth (* side +trench_wide +double_1/2))))))
					'() 0 n))))
		'() 0 +ring_chunks)
	out)

(defun ring-foot (s seed i)
	; (ring-foot s seed i)
	;the foot of spoke i into the solid s: its four legs on the face either
	;side of the trench, leaning in to its knot, a beam across the lip, and
	;its two braces, the slot between
	(bind '(o way up across) (ring-frame (defq at (ring-spoke-along i))))
	(defq hw (* +trench_wide +double_1/2) out (+ hw +leg_out)
		knot (nums-add o (nums-scale up +knot_high)) half (* +slot_tall +double_1/2)
		g (ring-slot seed i) wide (* (+ +trench_wide +brace_reach) +double_1/2)
		place (lambda (al ac dp) (bind '(o2 w2 u2 x2) (ring-frame (+ at al)))
			(nums-add o2 (nums-add (nums-scale x2 ac) (nums-scale u2 (neg dp))))))
	(each (lambda ((al ac))
			(member-box s (place al ac +brace_margin) (nums-add knot (nums-add (nums-scale way (* al +knot_lean))
					(nums-scale across (* ac +knot_lean))))
				+leg_wide +leg_wide way +kind_wall (const ring-marks)))
		(list (list (neg +leg_apart) out) (list +leg_apart out) (list (neg +leg_apart) (neg out)) (list +leg_apart (neg out))))
	;the beam across the lip, and the braces either side of the slot
	(member-box s (place +double_0 (+ out +leg_wide) +beam_over) (place +double_0 (neg (+ out +leg_wide)) +beam_over)
		+beam_wide +beam_deep up +kind_wall (const ring-marks))
	(defq top (* (+ +brace_margin (- g half)) +double_1/2) bottom (* (+ (+ g half) (- +trench_deep +brace_margin)) +double_1/2))
	(member-box s (place (neg +brace_apart) (neg wide) top) (place (neg +brace_apart) wide top)
		+brace_thick (- (- g half) +brace_margin) up +kind_wall (const ring-marks))
	(member-box s (place +brace_apart (neg wide) bottom) (place +brace_apart wide bottom)
		+brace_thick (- (- +trench_deep +brace_margin) (+ g half)) up +kind_wall (const ring-marks)))

(defun ring-shaft (i)
	; (ring-shaft i) -> floats
	;the shaft of spoke i, from its knot up to the hub
	(bind '(o way up across) (ring-frame (ring-spoke-along i)))
	(defq s (solid-make))
	(member-box s (nums-add o (nums-scale up (- +knot_high +shaft_sink)))
		(nums-add o (nums-scale up (+ (- +ring_radius +hub_radius) +shaft_sink)))
		+shaft_wide +shaft_wide way +kind_wall (const ring-marks))
	(nums-convert (solid-verts s) (floats)))

(defun ring-hub ()
	; (ring-hub) -> floats
	;the hub at the ring's middle, round its axis
	(defq s (solid-make) h (* +hub_long +double_1/2))
	(member-tube s (doubles +double_0 +double_0 (neg h)) (doubles +double_0 +double_0 h) +hub_radius 32
		(const (doubles +double_0 +double_1 +double_0)) +kind_wall (const ring-marks))
	(nums-convert (solid-verts s) (floats)))

(defun ring-chunk (seed k)
	; (ring-chunk seed k) -> floats
	;the corners of chunk k, three a triangle, its ends open
	;the section asked for by its sample in the chunk, the seed and the
	;chunk's first sample found by the scope of this call
	(defq s (solid-make) base (* k +chunk_steps))
	(sweep-along s (ring-spine k) 0 +chunk_steps (lambda (i) (ring-section seed (+ base i))) (const ring-marks) :t)
	;a spoke's foot, in the chunk it stands in, and the chunk's furniture
	(if (= (% k +spoke_every) +spoke_foot) (ring-foot s seed (/ k +spoke_every)))
	(ring-furnish s seed k)
	;the port, in the floor of its chunk: a dark hatch and its rim
	(when (= k (n2i (/ (ring-port) +chunk_long)))
		(bind '(po pw pu px) (ring-frame (ring-port)))
		(defq floor_at (nums-add po (nums-scale pu (neg +trench_deep))))
		(member-tube s floor_at (nums-add floor_at (nums-scale pu +rim_high)) +rim_radius 24 pw +kind_wall (const ring-marks))
		(member-tube s floor_at (nums-add floor_at (nums-scale pu (+ +rim_high +double_1/10))) +port_radius 24 pw
			+kind_under (const ring-marks)))
	(nums-convert (solid-verts s) (floats)))

(defun ring-building-box (s at across wide long high kind)
	; (ring-building-box s at across wide long high kind)
	;a building into solid s, standing up from the face, of a kind
	(bind '(o w u x) (ring-frame at))
	(defq foot (nums-add o (nums-scale x across)))
	(member-box s foot (nums-add foot (nums-scale u high)) wide long w kind (const ring-marks)))

(defun ring-target-hits (high)
	; (ring-target-hits high) -> num
	;how many hits a target so high takes
	(+ +target_hits_least (n2i (/ high +target_hits_high))))

(defun ring-target-kind (high left)
	; (ring-target-kind high left) -> double
	;the kind of a target so high with so many hits left, as the shaders
	;know it: +kind_target and the hits, its height in thousandths after
	(+ +kind_target (n2d left) (* high (const (n2d 0.001)))))

(defun ring-green-kind (high left)
	; (ring-green-kind high left) -> double
	;the kind of a green building so high with so many hits left to call
	;the orbital fire, as the shaders know it: +kind_green and the hits,
	;its height in thousandths after
	(+ +kind_green (n2d left) (* high (const (n2d 0.001)))))

(defun ring-buildings-mesh (seed k fallen &optional hits)
	; (ring-buildings-mesh seed k fallen [hits]) -> floats
	;the corners of the buildings beside chunk k, (ring-buildings), standing
	;up from the face, a target or a green one marked with the hits it has
	;left, of those taken, hits, a list, else none, but those of numbers in
	;fallen, a list, only their stumps, dark, +stump_high at most
	(defq s (solid-make) buildings (ring-buildings seed k))
	(each (lambda ((at across wide long high target green) taken)
			(defq down (find (!) fallen))
			(ring-building-box s at across wide long (if down (min high +stump_high) high)
				(cond (down +kind_under)
					(target (ring-target-kind high (- (ring-target-hits high) taken)))
					(green (ring-green-kind high (max 0 (- +green_paint taken))))
					(+kind_wall))))
		buildings (ifn hits (map (const (lambda (&ignore) 0)) buildings)))
	(nums-convert (solid-verts s) (floats)))

(defun ring-building-mesh (seed k j)
	; (ring-building-mesh seed k j) -> floats
	;the corners of building j beside chunk k alone, (ring-buildings), a
	;target or a green one as it stands, no hits left
	(defq s (solid-make))
	(enum-bind +building (elem-get (ring-buildings seed k) j) along across wide long high green)
	(ring-building-box s along across wide long high (if green (ring-green-kind high 0) (ring-target-kind high 0)))
	(nums-convert (solid-verts s) (floats)))

;module
(export-symbols '(+ring_chunks +chunk_long +chunk_steps +ring_round +ring_radius +trench_wide +trench_deep
	+face_wide +beacon_apart +beacon_count +beacon_in ring-beacon ring-beam ring-beacon-near ring-sun ring-sun-at ring-place ring-solid? +hit_least ring-hit ring-sight? ring-frame ring-spine ring-stretch ring-shape ring-section ring-chunk
	+spokes +slot_tall ring-spoke-along ring-slot ring-braces ring-wall-span ring-furniture ring-catwalks ring-crossings ring-buildings ring-turret-count ring-turrets ring-buildings-mesh ring-building-mesh ring-target-hits +green_paint ring-shaft ring-hub ring-port ring-near-port?
	+port_radius +rim_high +catwalk_wide +catwalk_thick +rail_high +rail_thick))
(env-pop)
