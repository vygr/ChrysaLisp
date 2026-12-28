;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour's trees, of the city's plan, city.inc: dotted along the pavements
; and in clumps in the parks, each of the seed.
;
; Along each side of a block a tree may stand a quarter of the way along
; each share of the side a lamp stands in the middle of, lamps.shader,
; so between the lamps and never at one, +tree_kerb in from the kerb,
; more of them kept the leafier the district; none in the ruins. On a
; block of grass, clumps of them, each so many scattered round its middle
; no nearer each other than +tree_gap: a park's, with no buildings,
; (city-parcels), more and bigger, flats' in their yards fewer and
; smaller, none nearer a building than +tree_clear.
;
; A tree is one of a few kinds, +treekind, a full round one, a tall narrow
; one, a conifer, in parks and yards alone, or a small one, of the
; library's leaves, leaves.inc: its trunk, sunk a little into the ground,
; and its crown of a few clumps, or a conifer's tiers, each turned its own
; way, and a round one's boughs, the bark's kind and the leaves' its own
; shade of green, or copper, building_lit.shader. A tile's trees are one buffer of
; instances a shape, (city-trees), each tree its instances and where they
; are in them, so one felled is taken out of them, its stump left,
; wreck.inc's (:fell).
;
; The street lamps stand with them, where lamps.shader lights them from:
; along each side of each block at the kerb, so many to a side as are
; nearest +lamp_apart apart, each in the middle of its share, (block-lamps):
; a post, an arm out over the road and a head +lamp_high up, felled as a
; tree is, its head going dark. Each its texel of the lamps' picture,
; lamps.shader's lamps_map, white while it stands, (lamp-texel).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./buildings.inc")

;the bark's kind and the leaves', each tree's shade of green in its
;fraction, below the half building_lit.shader tells kinds apart by; how
;far in from the kerb a tree on a pavement stands, how far apart the
;lamps are, as lamps.shader has them, and how many of a district's kept;
;a park's clumps, how many at least and more,
;their trees, flats' yards', how far in from its edge, how near two
;trees may be and a tree a building; how far round a tree its box
;reaches and how high
(defq +kind_bark (n2d +skin_bark) +kind_leaves (n2d +skin_leaves) +tree_hue (n2d 0.4)
	+tree_kerb (n2d 1.2) +lamp_apart (n2d 30)
	+tree_kept (doubles (n2d 0.35) (n2d 0.45) (n2d 0.7) (n2d 0.25) +double_0)
	+park_clumps ''(3 4 5 9) +yard_clumps ''(1 3 3 5)
	+park_in (n2d 10) +tree_gap (n2d 4.5) +tree_clear +double_3 +tree_round +double_8 +tree_high (n2d 20))

;a lamp's post's kind and its head's, lit and broken, ./kinds.inc's;
;how far in from the kerb its post, how high its head and how far out
;over the road, as lamps.shader has them; how wide its post and its arm,
;its head's size along the road's way, up and across; the lamps' picture's
;side, of 4 sides of each block one way and 4 lamps the other
(defq +kind_post (n2d +skin_post) +kind_head (n2d +skin_head) +kind_head_dark (n2d +skin_head_dark)
	+post_in (n2d 0.3) +lamp_high +double_8 +lamp_out +double_1 +post_wide (n2d 0.22) +arm_wide (n2d 0.12)
	+head_long (n2d 0.7) +head_high (n2d 0.2) +head_across (n2d 0.4) +lamp_texels (* +blocks 4))

;the kinds of tree there are; of a hundred in a park, and along a pavement,
;up to how many are each; how tall each is of the height drawn for it, how
;wide its crown is to each side at least, and how far up it its trunk goes,
;of its height; and how many of those that are not conifers are copper
(enums +treekind 0
	(enum round tall conifer small))
(defq +park_kinds ''(48 62 88 100) +street_kinds ''(62 84 84 100)
	+tree_talls (doubles +double_1 (n2d 1.35) (n2d 1.25) (n2d 0.62)) +tree_wides (doubles (n2d 0.29) (n2d 0.14) (n2d 0.2) (n2d 0.36))
	+tree_stems (doubles (n2d 0.72) (n2d 0.7) (n2d 0.75) (n2d 0.6)) +tree_copper (n2d 0.07)
	;shares of a crown's width or a clump's that its shape is by
	+tree_most (n2d 0.95) +tree_part (n2d 0.8))

(defun tree-leafy? (kind)
	; (tree-leafy? kind) -> :t | :nil
	;a kind a tree's leaves
	(and (>= kind +kind_leaves) (< kind +kind_post)))

(defun lamp-texel (slot)
	; (lamp-texel slot) -> (i j)
	;where a lamp's texel is in the lamps' picture of its slot
	(list (% slot +lamp_texels) (/ slot +lamp_texels)))

(defun lamp-insts (plan x z dx dz id)
	; (lamp-insts plan x z dx dz id) -> ((key inst) ...)
	;a lamp at x z on the pavement, its arm out along dx dz over the road:
	;its post first, as a tree's trunk, its arm and its head
	(defq g (city-height plan x z) y (+ g +kerb) head_y (+ g +lamp_high) top (+ head_y +double_1/4)
		reach (+ +post_in +lamp_out +double_1/4)
		q (quat-axis-angle (doubles dz +double_0 (neg dx)) +double_hpi)
		arm_at (nums-sub (doubles x (- top (const (n2d 0.06))) z) (quat-vec3-rot q (doubles (* +arm_wide +double_1/2) +double_0 (* +arm_wide +double_1/2))))
		dims (if (= dx +double_0) (doubles +head_across +head_high +head_long) (doubles +head_long +head_high +head_across))
		head_at (nums-sub (doubles (+ x (* dx (+ +post_in +lamp_out))) (- head_y (* +head_high +double_1/2)) (+ z (* dz (+ +post_in +lamp_out))))
			(doubles (* (first dims) +double_1/2) +double_0 (* (third dims) +double_1/2)))
		post_at (doubles (- x (* +post_wide +double_1/2)) (- y +tree_sink) (- z (* +post_wide +double_1/2))))
	(list (list "trunk" (wreck-inst post_at (quat-unity) (doubles +post_wide (- top (second post_at)) +post_wide) +kind_post id
			post_at +double_0 +double_0 +double_0 +double_0))
		(list "trunk" (wreck-inst arm_at q (doubles +arm_wide reach +arm_wide) +kind_post id arm_at +double_0 +double_0 +double_0 +double_0))
		(list "box" (wreck-inst head_at (quat-unity) dims +kind_head id head_at +double_0 +double_0 +double_0 +double_0))))

(defun lamp-side (out slot a0 a1 c along in)
	; (lamp-side out slot a0 a1 c along in)
	;the lamps along a side of a block from a0 to a1, its kerb c across it,
	;along x if along is 0 else z, the pavement in from the kerb the way
	;in, each (x z dx dz slot), its slot the side's first lamp's, the next
	;a row of the picture on
	(defq len (- a1 a0) k (max 1 (n2i (floor (+ (/ len +lamp_apart) +double_1/2)))) s (/ len (n2d k))
		c (+ c (* in +post_in)))
	(times (min k 4)
		(defq a (+ a0 (* s (+ (n2d (!)) +double_1/2))) slot (+ slot (* (!) +lamp_texels)))
		(push out (if (= along 0) (list a c +double_0 (neg in) slot) (list c a (neg in) +double_0 slot)))))

(defun block-lamps (plan bi bj)
	; (block-lamps plan bi bj) -> ((x z dx dz slot) ...)
	;where block bi bj's lamps stand, its west side's, east, north and
	;south, as lamps.shader has them, each its slot of the lamps' picture,
	;(lamp-texel)
	(bind '(lanes_x lanes_z &ignore) plan)
	(bind '(x0 z0) (city-block-at bi bj))
	(defq out (list) slot (+ (* bi 4) (* bj 4 +lamp_texels))
		x1 (+ x0 (city-half-road (elem-get lanes_x bi))) x2 (- (+ x0 +block) (city-half-road (elem-get lanes_x (inc bi))))
		z1 (+ z0 (city-half-road (elem-get lanes_z bj))) z2 (- (+ z0 +block) (city-half-road (elem-get lanes_z (inc bj)))))
	(lamp-side out slot z1 z2 x1 1 +double_1)
	(lamp-side out (+ slot 1) z1 z2 x2 1 +double_-1)
	(lamp-side out (+ slot 2) x1 x2 z1 0 +double_1)
	(lamp-side out (+ slot 3) x1 x2 z2 0 +double_-1)
	out)

(defun tree-pick (h n)
	; (tree-pick h n) -> num
	;one of n of a hash, of its high bits, its low ones going round
	(% (>> h 16) n))

(defun tree-round (out bough clump top tall wide hue)
	; (tree-round out bough clump top tall wide hue)
	;a full crown: a big clump, five or so about it lower down, each its
	;own way out, how low and how big, and a bough up to two of them
	(clump +double_0 (- top (* wide +tree_part)) +double_0 (* wide (const (n2d 1.6))) +tree_most hue)
	(defq n (+ 4 (tree-pick (roll) 2)) turned (* +double_2pi (some-of)))
	(times n
		(defq a (+ turned (/ (* +double_2pi (+ (n2d (!)) (* +double_1/2 (some-of)))) (n2d n)))
			out_by (* wide (+ (const (n2d 0.55)) (* +double_1/5 (some-of))))
			cx (* out_by (sin a)) cz (* out_by (cos a)) cy (- top (* wide (+ +tree_most (* (const (n2d 0.55)) (some-of))))))
		(clump cx cy cz (* wide (+ +tree_most (* (const (n2d 0.4)) (some-of)))) +tree_part hue)
		(if (< (!) 2) (bough (* tall (+ (const (n2d 0.3)) (* +double_1/10 (n2d (!))))) cx cy cz))))

(defun tree-tall (out bough clump top tall wide hue)
	; (tree-tall out bough clump top tall wide hue)
	;a narrow one, as a poplar: three clumps one over another, each longer
	;than it is wide, a little off the trunk
	(defq long (* tall (const (n2d 0.44))))
	(each (lambda (up size)
			(clump (* wide (const (n2d 0.12)) (- (some-of) +double_1/2)) (- top (* long up)) (* wide (const (n2d 0.12)) (- (some-of) +double_1/2))
				(* wide size) (/ long (* wide size)) hue))
		(const `'(,+double_1/2 ,(n2d 1.05) ,(n2d 1.5))) (const `'(,(n2d 0.8) ,+double_1 ,(n2d 0.9)))))

(defun tree-tiers (out bough clump top tall wide hue)
	; (tree-tiers out bough clump top tall wide hue)
	;a conifer: four skirts of boughs, the widest lowest, each up into the
	;one over it
	(defq from (* tall (const (n2d 0.14))) step (/ (- tall from) (const (n2d 4.6))))
	(times 4
		(clump +double_0 (+ from (* step (n2d (!)) ) (* step +tree_part)) +double_0
			(* wide (- (const (n2d 1.7)) (* (const (n2d 0.36)) (n2d (!)))) (+ (const (n2d 0.92)) (* (const (n2d 0.16)) (some-of))))
			(* step (const (n2d 1.6))) hue "tier")))

;what makes each kind's crown, +treekind
(defq *tree_makers* (list tree-round tree-tall tree-tiers tree-round))

(defun tree-insts (plan x z big h)
	; (tree-insts plan x z big h) -> ((key inst) ...)
	;a tree standing at x z on the ground inside the kerbs, of a hash h,
	;the bigger the more big, 0 to 1, of a kind by it, +tree_kinds: its
	;trunk, its crown's clumps, the biggest first, and its boughs. Along a
	;pavement, big 0, none is a conifer. What a kind is made by calls
	;(clump cx cy cz size high hue [key]), its middle off the trunk's foot,
	;how wide and how many times that high, or high metres of a tier, and
	;(bough up cx cy cz), from so far up the trunk
	(defq y (+ (city-height plan x z) +kerb) roll (lambda () (setq h (rnd-hash-next h))) some-of (lambda () (rnd-hash-unit (roll)))
		kind (some (# (if (< %0 0) (!) :nil)) (map (# (- (tree-pick h 100) %0)) (if (> big +double_0) +park_kinds +street_kinds)))
		tall (* (+ +double_6 (* +double_5 big) (* +double_3 (some-of))) (elem-get +tree_talls kind))
		wide (* tall (+ (elem-get +tree_wides kind) (* (const (n2d 0.08)) (some-of))))
		;some a copper beech or a plum
		shade (some-of) copper (and (/= kind +treekind_conifer) (< (some-of) +tree_copper))
		hue (* +tree_hue (cond ((= kind +treekind_conifer) (* shade +double_1/10)) (copper +double_1) ((+ +double_1/5 (* shade (const (n2d 0.6)))))))
		id (some-of) bole (+ +double_1/5 (* tall (const (n2d 0.026)))) out (list)
		put (lambda (key at q dims kind)
			(push out (list key (wreck-inst at q dims kind id at +double_0 +double_0 +double_0 +double_0))))
		clump (lambda (cx cy cz size high hue &optional key)
			(defq q (quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (* +double_2pi (some-of)))
				dims (doubles size (if key high (* size high)) size))
			(put (ifn key "crown") (nums-sub (doubles (+ x cx) (+ y cy) (+ z cz)) (quat-vec3-rot q (nums-scale dims +double_1/2))) q dims (+ +kind_leaves hue)))
		boughs (list) bough (lambda (up cx cy cz)
			(defq way (doubles cx (- cy up) cz) long (vec-length way) r (* bole +double_1/2)
				axis (vec-cross-3d (const (doubles +double_0 +double_1 +double_0)) way) q (quat-axis-angle (vec-norm axis) (acos (/ (second way) long)))
				dims (doubles r (* long (const (n2d 0.9))) r))
			(push boughs (list "trunk" (nums-sub (doubles x (+ y up) z) (quat-vec3-rot q (doubles (* r +double_1/2) +double_0 (* r +double_1/2)))) q dims +kind_bark)))
		stem (* tall (elem-get +tree_stems kind)))
	(put "trunk" (doubles (- x (* bole +double_1/2)) (- y +tree_sink) (- z (* bole +double_1/2))) (quat-unity)
		(doubles bole (+ stem +tree_sink) bole) +kind_bark)
	((elem-get *tree_makers* kind) out bough clump tall tall wide hue)
	(each (# (apply put %0)) boughs)
	out)

(defun tree-side (out seed kept a0 a1 c along)
	; (tree-side out seed kept a0 a1 c along)
	;the trees along a side of a block from a0 to a1, c across it, along x
	;if along is 0 else z, each a quarter of a lamp's share either side of
	;it, kept so many of them
	(defq len (- a1 a0) k (max 1 (n2i (floor (+ (/ len +lamp_apart) +double_1/2))))
		s (/ len (n2d k)))
	(times (* k 2)
		(defq a (+ a0 (* s (+ (n2d (/ (!) 2)) (if (= (% (!) 2) 0) +double_1/4 (const (n2d 0.75))))))
			h (rnd-hash seed (n2i (* a +double_10)) (n2i (* c +double_10))))
		(if (< (rnd-hash-unit h) kept)
			(push out (if (= along 0) (list a c h +double_0) (list c a h +double_0))))))

(defun block-trees (plan bi bj)
	; (block-trees plan bi bj) -> ((x z h big) ...)
	;where block bi bj's trees stand: along its pavements, and in clumps
	;if it is a park
	(enum-bind +plan plan lanes_x lanes_z districts grounds seed)
	(bind '(x0 z0) (city-block-at bi bj))
	(defq at (+ bi (* bj +blocks)) district (elem-get districts at) out (list)
		kept (elem-get +tree_kept district)
		x1 (+ x0 (city-half-road (elem-get lanes_x bi))) x2 (- (+ x0 +block) (city-half-road (elem-get lanes_x (inc bi))))
		z1 (+ z0 (city-half-road (elem-get lanes_z bj))) z2 (- (+ z0 +block) (city-half-road (elem-get lanes_z (inc bj)))))
	(when (> kept +double_0)
		(tree-side out seed kept x1 x2 (+ z1 +tree_kerb) 0)
		(tree-side out seed kept x1 x2 (- z2 +tree_kerb) 0)
		(tree-side out seed kept z1 z2 (+ x1 +tree_kerb) 1)
		(tree-side out seed kept z1 z2 (- x2 +tree_kerb) 1))
	;a block of grass's clumps, a park's or flats' yards', clear of the
	;buildings
	(when (= (elem-get grounds at) +kind_grass)
		(bind '(clumps_least clumps_more clump_least clump_more)
			(if (= district +district_flats) +yard_clumps +park_clumps))
		(defq lx0 (+ x1 +pavement +park_in) lx1 (- x2 +pavement +park_in)
			lz0 (+ z1 +pavement +park_in) lz1 (- z2 +pavement +park_in)
			h (rnd-hash seed (+ bi 3001) (+ bj 3011)) park (list)
			masses (map (lambda ((mx0 mz0 mx1 mz1 &ignore))
					(list (- mx0 +tree_clear) (- mz0 +tree_clear) (+ mx1 +tree_clear) (+ mz1 +tree_clear)))
				(city-masses plan bi bj)))
		(times (+ clumps_least (tree-pick h clumps_more))
			(setq h (rnd-hash-next h))
			(defq cx (+ lx0 (* (- lx1 lx0) (rnd-hash-unit h))) h (rnd-hash-next h)
				cz (+ lz0 (* (- lz1 lz0) (rnd-hash-unit h))) h (rnd-hash-next h)
				many (+ clump_least (tree-pick h clump_more)) reach (+ +double_4 (* (const (n2d 0.9)) (n2d many))) tries 0)
			(while (and (> many 0) (< tries 60))
				(++ tries)
				(setq h (rnd-hash-next h))
				(defq a (* +double_2pi (rnd-hash-unit h)) h (rnd-hash-next h)
					r (* reach (+ (rnd-hash-unit h) (rnd-hash-unit (rnd-hash-next h))) +double_1/2)
					x (+ cx (* r (sin a))) z (+ cz (* r (cos a))))
				(when (and (< (- lx0 +park_in) x (+ lx1 +park_in)) (< (- lz0 +park_in) z (+ lz1 +park_in))
						(notany (lambda ((px pz &ignore)) (< (vec-length (doubles (- px x) (- pz z))) +tree_gap)) park)
						(notany (lambda ((mx0 mz0 mx1 mz1)) (and (< mx0 x mx1) (< mz0 z mz1))) masses))
					(push park (list x z h (- +double_1 (/ r reach))))
					(-- many))))
		(setq out (cat out park)))
	out)

(defun city-trees (plan tile)
	; (city-trees plan tile) -> (((key insts) ...) lo hi trees) | :nil
	;the trees and lamps of a tile's blocks: each shape's instances, one
	;floats, the box round them all, and each tree its instances, its trunk
	;first, each (key at inst), at where it is among its shape's, and a
	;lamp's slot, :nil a tree's, (parts slot)
	(defq groups (Fmap 11) keys (list) lo :nil hi :nil trees (list)
		ti (% tile +tiles) tj (/ tile +tiles))
	(each! (lambda ()
			(defq bi (+ (* ti +tile_blocks) (% (!) +tile_blocks)) bj (+ (* tj +tile_blocks) (/ (!) +tile_blocks)))
			(defq plant (lambda (x z insts slot)
					(push trees (list (map (lambda ((key inst))
							(unless (defq g (. groups :find key)) (push keys key) (. groups :insert key (setq g (list))))
							(push g inst)
							(list key (dec (length g)) inst))
						insts) slot))
					(defq y (city-height plan x z) a (doubles (- x +tree_round) (- y +double_1) (- z +tree_round))
						b (doubles (+ x +tree_round) (+ y +tree_high) (+ z +tree_round)))
					(setq lo (if lo (nums-min lo a) a) hi (if hi (nums-max hi b) b))))
			(each (lambda ((x z h big)) (plant x z (tree-insts plan x z big h) :nil)) (block-trees plan bi bj))
			(each (lambda ((x z dx dz slot))
					(plant x z (lamp-insts plan x z dx dz (rnd-hash-unit (rnd-hash slot 7001 7013))) slot))
				(block-lamps plan bi bj)))
		'() 0 (* +tile_blocks +tile_blocks))
	(if lo (list (map (# (list %0 (nums-convert (apply (const cat) (. groups :find %0)) (floats)))) keys) lo hi trees)))
