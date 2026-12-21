;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What is shot down: a building, or what is like one, one object of the
; world while it is whole, (:whole), broken as it is first hit into its sub-objects, its
; tree of parts, parts.inc, each a thing of a Physics world,
; lib/physics/world.inc, asleep till it is wanted.
;
; Its parts go down the tree, a rung a blow: each mass of it a whole,
; which a blast near opens into its storeys, each whole, a blast near one
; into its patches, its sections near each other, and a blast near one
; into its sections, a cell of its walls or a bay square of its floors,
; (wreck-open): so a blast makes only the sections it reaches, not every
; one of each storey it reaches. A section near a blast breaks into its leaves,
; further off it is knocked loose whole, and further again it shakes and
; stays; a leaf blasted goes to dust, a window's glass shattered into
; shards. A still thing standing on nothing wakes and falls, looked for
; the lowest first after anything moves or goes, (wreck-stands), and what
; stood on it after it as it goes; one that lands hard breaks a rung
; down. What has come to rest goes to sleep where it
; lies, rubble, and costs the step nothing.
;
; All is drawn of the library's leaves, leaves.inc, as the buildings whole
; are: a mass's wall sections' instances by their shapes, each shape's
; one buffer of those that stand there still, (wreck-show), (wreck-drawn),
; and its floors of each storey as few boxes as cover the bay squares
; that stand, where each square was four pieces, (wreck-floor); what moves its leaves placed as it now is each frame,
; (wreck-place); what has come to rest placed the once among the rubble's
; buffers. Every part is placed where it was in its parent, its faces as
; they were, so nothing jumps as it breaks.
;
; A tree, trees.inc, stands fixed, its trunk and its crown each a box a
; shot meets, (:plant). Blasted or walked into it is felled, (:fell): its
; stump left standing as the app draws it, (:felled), the rest a part,
; rung 9, falling away from what felled it, or near a blast torn apart,
; its trunk and each clump of its crown a piece of its own, as one
; fallen breaks when it lands or is struck again. A clump meets only the
; ground, the buildings and the trees standing, not another clump nor
; the trunk, so they lie together as the crown fell, each on the ground;
; one blasted is green dust, (:dusted). A missile's blast makes dust of
; all it reaches, (wreck-felled-dust).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/world.inc")
(import "lib/math/quaternion.inc")
(import "lib/math/random.inc")
(import "./format.inc")

;the grid's cell, several pieces wide, as a piece over many small cells
;is filed and looked for in each; how far apart two wrecks' mesh numbers are, and the
;first of its batches', after its box's mesh; the types, a part, the
;ground, and a building whole; gravity; a blast's reach, the share of it
;in which a section breaks, beyond which one shakes, how fast at its
;middle it throws what it breaks and how much of that up; how hard a land
;breaks a section or a storey and a leaf; how slow a thing is at rest and
;for how long before it sleeps; how long and how far a section shakes; a
;shard's life, the glass to a shard, how fast they burst, how thin; how
;heavy a cubic metre; a part's box of its cell, so none touches its
;neighbour; how far under its ground a thing is lost; how fast at most a
;broken piece tumbles; the side of a patch of a storey's sections, and of
;a big one, what a storey opens into out of a blast's reach, and the most
;sections that open as they are, not in patches, (wreck-parts); how far from
;the walker a leaf at rest is let go of, in view, till the app says,
;(:sweep), where it is a few pixels, out of view
;half as far, so what is thrown aside is not missed as the walker turns,
;a section at rest as
;many times as far, how many at most at a time, (:tidy), each the most,
;out of view nearer and fewer as (:effects) says; how much wider than the
;view it is taken to be, and how far out of its sides it is still in it,
;as big as a leaf; and how many of those at rest are looked at a time;
;and how many small things a missile's aim looks past, those whose
;longest side is less than +aim_small, (:aim_small), (wreck-aim-past)
(defq +aim_past 32 +aim_small (n2d 2.5) +patch_side (n2d 8) +patch_big (n2d 24) +patch_least 12
	+tidy_far (n2d 160)
	+tidy_section +double_2 +tidy_wider (n2d 1.5) +tidy_edge +double_4
	;the most things moving at once, those over puffed to dust, out of the
	;walker's view, then the lowest, then the longest moving, a second
	;longer as a tenth of a metre lower, so many a step at most, (wreck-thin);
	;and the room among them a blast is given, a missile's and a shot's, so
	;what it breaks is seen thrown however much already moves, (wreck-room)
	+moving_most 600 +thin_most 256 +thin_seen (n2d 100000) +thin_age (n2d 0.1)
	+room_missile 160 +room_shot 40
	;how many steps a big blast takes to go out as far as it reaches, (:wave)
	+wave_steps 3
	;how far out of its box a mass's details stand, at most
	+box_pad (doubles +double_2 +double_2 +double_2)
	+key_trees 0x1000000
	;of an island come down, (wreck-crushed): the most of a storey's pieces
	;that are rubble, not dust; the share of its speed it keeps as each is
	;crushed, the share of a storey's height the pile of it is, and how
	;many crashes it is heard as
	+isle_rubble 120 +isle_slow (n2d 0.88) +isle_pile (n2d 0.12) +isle_heard 24
	;how many of a storey shot as it falls are thrown out, and the share of
	;its speed what is over it keeps, (wreck-split)
	;a blast bigger than a shot's, a missile's, makes dust of what it
	;breaks, but one in so many of its parts thrown out of it, and of
	;those it knocks loose further off, one in so many thrown whole
	;its dust a puff for each so many metres; how big a thing is at least
	;for a fire to burn on it
	+kindle_least +double_1/2
	+pulverise 6 +pulverise_loose 4 +puff_cell +double_6 +isle_burst 90 +isle_held (n2d 0.7)
	;what falls in a step within cells so big beside each other, offsets to
	;them, falls as one, a clump, if it is so many, no more of them at
	;once, (wreck-clumps); the
	;columns, twice so wide, the lowest of each looked under, so many at
	;most, (wreck-gap); one come down slower than +clump_soft is laid as it
	;is, else so many of it fall on and so many are laid, the rest dust,
	;(wreck-landed)
	+clump_cell +double_8 +clump_least 4 +clump_most 24 +clump_column +double_4 +clump_lows 24
	+clump_round ''(-4295032833 -4295032832 -4295032831 -4294967297 -4294967296 -4294967295 -4294901761 -4294901760 -4294901759 -65537 -65536 -65535 -1 1 65535 65536 65537 4294901759 4294901760 4294901761 4294967295 4294967296 4294967297 4295032831 4295032832 4295032833)
	+clump_soft +double_5 +clump_rubble 48 +clump_laid 80 +tidy_most 4 +tidy_look 64 +seen_for +double_3 +seen_every (n2d 0.75) +wreck_cell +double_8
	;the still things asked what is under them, (wreck-stands): a step asks
	;+stand_least, then more till +stand_time us are gone, or if the step
	;is long +stand_rate us a second of it, a fifth, so the slower the
	;frames the more a step; +whole_time us of wholes landed broken;
	;those standing as built and rubble by turns, each the lowest first,
	;the rest the next; how far
	;over and under a thing's foot looked, more than the gaps between the
	;storeys and sections as they are built, more under, what it stands on
	;fixed a body under +shrink of a plinth; how far in from its sides;
	;how much lower than its foot what holds it reaches; and how much
	;wider bodies are looked for, as a body is +shrink of its part; and
	;how fast what is off balance is set turning over the edge it tips on;
	;how far its middle may be off what holds it and be held, tipped once
	+stand_tip +double_1/2 +stand_edge (n2d 0.3) +stand_least 8 +stand_time 10000 +stand_rate (n2d 200000) +whole_time 6000 +stand_grow +double_2 +stand_up (n2d 0.25) +stand_down (n2d 0.5) +stand_in (n2d 0.05)
	;how much of what a part standing as built joins to outside itself must
	;still carry it, (wreck-carried?), and how near the roof of a mass under
	;another's foot is for it to stand on it
	+carry_share (n2d 0.3) +carry_near +double_1
	;how many cells round a storey's walls a wall cell carried beside is
	;held from one carried from under, and how far from what carries a
	;floor, in bay squares, one may be that holds the next out,
	;(wreck-reach), so it overhangs two past those at its edge
	+carry_wall 2 +carry_bays 1
	;the more share of a storey's wall ring must stand for each storey
	;standing over it, no more than +load_most, and how far off the middle
	;of the ring, as a share of half its width, the middle of what stands
	;of it may be, (wreck-weak)
	+load_storey (n2d 0.005) +load_most (n2d 0.6) +load_off +double_1/2
	+stand_lower (n2d 0.02)
	;the share of the way to where the buildings round are drawn in full
	;the morph of a mass's leaves begins and ends, (wreck-morph)
	+morph_from (n2d 0.6) +morph_to (n2d 0.95)
	;how far across a square of the ground drawn as one far off is, (wreck-cell)
	+far_cell (n2d 128) +wreck_meshes 100000000 +wreck_batch 1000 +rubble_most 4096
	+type_part 1 +type_ground 2 +type_whole 4 +type_tree 8 +type_leafy 16
	+gravity (doubles +double_0 (n2d -9.8) +double_0) +still_spin (doubles +double_0 +double_0 +double_0)
	+blast_reach (n2d 7) +blast_break (n2d 0.5) +blast_shake (n2d 1.8) +blast_speed (n2d 18) +blast_lift (n2d 0.4)
	+break_section (n2d 6) +break_piece (n2d 9)
	;how sharp a jolt, of its velocity in a step, is a crash heard, (:crashed)
	+crash_jolt (n2d 3)
	;the share a second a section or a leaf that touches something loses
	;of its speed along and of its spin, so one tumbling along is slowed as
	;one sliding is, (:step); it touches something if it gained less than
	;this of what falling gives it
	+roll_slow (n2d 5) +roll_turn (n2d 2) +roll_air (n2d 0.6)
	;how slow is at rest, and for how long before it sleeps; the share of
	;its time that counts while it rocks, slower than +settle_speed, and
	;while it is laid flat on the ground, (:step)
	+rest_speed (n2d 0.5) +rest_for (n2d 0.6) +rest_rock (n2d 0.4) +rest_lean (n2d 0.25)
	+shake_for (n2d 0.5) +shake_most (n2d 0.06)
	+shard_life (n2d 3) +shard_area (n2d 0.3) +shard_burst (n2d 5) +shard_thin (n2d 0.01) +shard_most 10
	+density +double_2 +shrink (n2d 0.97) +lost (n2d 60) +tumble_most +double_3
	;the ground round a building made live, how far, how far each of its
	;tiles reaches over its neighbours, how far up it is, as much as what
	;rests on it sinks in, and how deep it is
	+ground_half (n2d 120) +ground_soon (n2d 25) +ground_seam (n2d 0.05) +ground_up (n2d 0.01)
	;how near the road's height the lowest corner of a thing slowed is, the
	;kerb's and more, for it to be on the ground and topple flat, (wreck-move);
	;how far it may lean and rest, in radians, 3 degrees, more than the
	;ground slopes; how fast it is turned over for each radian it leans,
	;a second, and how fast at most; how much thicker than it is thin a
	;thing is that is laid on its largest face, not its nearest; and how far
	;it may lean and rest propped on rubble, 12 degrees, and how fast it is
	;turned over there, that it lies flat by when it sleeps
	+flat_near (n2d 0.3) +topple_from (n2d 0.052) +topple_rate +double_4 +topple_most +double_2
	+topple_thick (n2d 1.25) +prop_from (n2d 0.21) +prop_rate (n2d 4) +prop_most (n2d 4)
	+ground_deep +double_5 +plinth_near +double_5 +sunk_up (n2d 0.3)
	+break_turn +double_1 +strike_turn +double_1/2
	+settle_speed +double_2
	+dust_bits 6 +dust_for (n2d 1.2) +dust_burst (n2d 3)
	+kind_shard (n2d 22) +bounce (n2d 0.15) +grind (n2d 0.6) +gyre (n2d 0.3) +drag (n2d 0.05)
	;two that meet pushed apart up and down, (. physics :boxes), not as the least
	;they are in each other says, if that way leans more than 45 degrees,
	;they close more up and down than across, and they are in each other up
	;and down less than so many times as far
	+up_way (n2d 0.7) +up_bias +double_3 +up_most (n2d 0.2)
	;a tree felled: its stump how high, how fast its top is pushed and how
	;fast it is turned over, its body how wide of its crown's top clump,
	;and how far round it the ground is made; a standing crown's box, a
	;share of its clumps' reach each way, from its middle
	+stump_high (n2d 0.6) +fell_push +double_2 +fell_turn (n2d 0.9) +crown_body (n2d 0.5) +tree_land (n2d 40)
	+crown_hold (n2d 0.38)
	;a tree's pieces torn apart by a blast are heavy, not bricks: thrown
	;out so much as fast, their up and down as fast, up no faster than so
	;much
	+tree_throw (n2d 0.4) +tree_up +double_3
	;where an instance's size is, its kind and the faces it hides,
	;(wreck-inst), (wreck-mask); a crumb of dust's place on a face
	+inst_size 8 +inst_kind 11 +inst_hide 15 +dust_off (doubles +double_0 +double_0 +double_0 +double_0))

;the things that move, their leaves placed, and those that stand, in VP,
;lib/wreck/lisp.vp
(ffi "lib/wreck/carry" wreck-carry)
; (wreck-carry places spins recs things from order jolts) -> at
(ffi "lib/wreck/move" wreck-move)
; (wreck-move places vels spins recs things going rested broke turn crash_at state nums) -> want
(ffi "lib/wreck/drawn" wreck-drawn)
; (wreck-drawn runs shown buf) -> floats
;and what carries what stands, (wreck-reach)
(ffi "lib/wreck/spread_ring" wreck-spread-ring)
; (wreck-spread-ring cells at under under_at perim most) -> nums
(ffi "lib/wreck/spread_floor" wreck-spread-floor)
; (wreck-spread-floor cells at ring walled ni nj most) -> nums
(ffi "lib/wreck/unheld" wreck-unheld)
; (wreck-unheld cells at reach most) -> (k ...)

;module
(env-push)

(defun wreck-box-mesh ()
	; (wreck-box-mesh) -> floats
	;a box a unit across about its middle, box_vertex.shader's: each corner
	;where it is, 1, its normal, where it is across its face and the ways
	;across and up it
	(defq out (list) h +double_1/2 x (const (doubles +double_1 +double_0 +double_0))
		y (const (doubles +double_0 +double_1 +double_0)) z (const (doubles +double_0 +double_0 +double_1))
		corners (list (doubles +double_0 +double_0) (doubles +double_1 +double_0) (doubles +double_1 +double_1) (doubles +double_0 +double_1)))
	(each (lambda ((n u v))
			(defq ps (map (lambda (ab)
					(cat (nums-add (nums-scale n h) (nums-add (nums-scale u (- (first ab) h)) (nums-scale v (- (second ab) h))))
						(const (doubles +double_1)) n ab u v)) corners))
			(each (lambda (i) (push out (elem-get ps i)))
				(if (> (vec-dot (vec-cross-3d u v) n) +double_0) '(0 1 2 0 2 3) '(0 2 1 0 3 2))))
		(list (list z x y) (list (nums-scale z +double_-1) x y) (list x z y) (list (nums-scale x +double_-1) z y)
			(list y x z) (list (nums-scale y +double_-1) x z)))
	(nums-convert (apply (const cat) out) (floats)))

(defun wreck-pose (mover thing rec)
	; (wreck-pose mover thing rec) -> (p q)
	;how a thing is now, from where it stood: its
	;leaves turned by q, then moved by p, (wreck-place)
	(defq p (. mover :place thing) q (slice (elem-get (get :spins mover) thing) 3 7))
	(list (nums-sub p (quat-vec3-rot q (elem-get rec +rec_origin))) q))

(defun wreck-place (src p q)
	; (wreck-place src p q) -> floats
	;instances, (wreck-inst), each turned by q about the origin, then moved
	;by p, (quat-place)
	(quat-place (cat src) +leaf_inst p q))

(defun wreck-hide (work at n)
	; (wreck-hide work at n)
	;n instances of a buffer from at hidden, their sizes none
	(defq i (+ (* at +leaf_inst) +inst_size) e (+ i (* n +leaf_inst)))
	(while (< i e)
		(elem-set work i +float_0) (elem-set work (inc i) +float_0) (elem-set work (+ i 2) +float_0)
		(setq i (+ i +leaf_inst))))

(defun wreck-turn (dims dv)
	; (wreck-turn dims dv) -> doubles
	;the spin a push of dv gives a part of a size: struck at a place on it,
	;off its middle, it turns about the cross of the two, the faster the
	;smaller it is
	(defq r (nums-mul (nums-scale dims +double_1/2)
			(doubles (rnd-between +double_-1 +double_1) (rnd-between +double_-1 +double_1) (rnd-between +double_-1 +double_1)))
		rr (vec-length-squared r))
	(if (> rr +double_1/10)
		(nums-scale (vec-cross-3d r dv) (/ +strike_turn rr))
		(const (doubles +double_0 +double_0 +double_0))))

(defun wreck-kick (this v at blast)
	; (wreck-kick this v at blast) -> doubles
	;the velocity of a part thrown from at: v, and if a blast, out from it,
	;the nearer the faster, and up, and a little of its own
	(defq out (nums-add v (doubles (rnd-between +double_-1 +double_1) (rnd-between +double_-1 +double_1) (rnd-between +double_-1 +double_1))))
	(when blast
		(defq d (nums-sub at blast) far (vec-length d)
			k (* +blast_speed (max (const (n2d 0.15)) (- +double_1 (/ far (get :blast_reach this))))))
		(if (> far +double_0) (setq out (nums-add out (nums-scale d (/ k far)))))
		(elem-set out 1 (+ (second out) (* k +blast_lift))))
	out)

(defun wreck-rec (this thing rec)
	; (wreck-rec this thing rec)
	(defq recs (get :recs this))
	(while (<= (length recs) thing) (push recs :nil))
	(elem-set recs thing rec))

(defun wreck-dirty (this rec)
	; (wreck-dirty this rec)
	;the still instances of a thing's batch to be made again
	(case (elem-get rec +rec_batch)
		;a section, its storey's, (wreck-show)
		(:storey
			(when (defq mass (elem-get rec +rec_mass))
				(defq det (elem-get (get :details this) (elem-get mass 6)) rows (elem-get det 4))
				(case (first rec)
					;a mass whole, all its storeys'
					(6 (each (lambda (&) (elem-set rows (!) :nil)) rows))
					(:t (elem-set rows (if (>= (first rec) 7) (elem-get rec +rec_cell)
							(/ (elem-get rec +rec_cell) (elem-get det (if (= (first rec) 3) 2 3)))) :nil)))))))

(defun wreck-cell (this d box far)
	; (wreck-cell this d box far) -> cell
	;the square of the ground, +far_cell a side, a mass's middle is in, the
	;mass put in it: ((far ...) mesh dirty lo hi), the masses of it as they
	;are seen far off, (parts-far), all one mesh, made again if dirty, and
	;the box round them
	(bind '(lo hi) box)
	(defq m (nums-scale (nums-add lo hi) +double_1/2) cells (get :cells this)
		k (+ (n2i (floor (/ (first m) +far_cell))) (* (n2i (floor (/ (third m) +far_cell))) 65536)))
	(cond
		((defq cell (. cells :find k))
			(elem-set cell 3 (nums-min (elem-get cell 3) lo)) (elem-set cell 4 (nums-max (elem-get cell 4) hi)))
		(:t (. cells :insert k (setq cell (list (list) :nil :t lo hi)))))
	(push (first cell) far)
	(elem-set cell 2 :t)
	cell)

(defun wreck-far-show (det p on)
	; (wreck-far-show det p on)
	;section p of a mass as it is seen far off shown if on, else of no size
	(bind '(& & & & was far cell) (elem-get det 23))
	(when (nempty? far)
		(defq i (+ (* p +leaf_inst) +inst_size))
		(each (# (elem-set far %0 (if on (elem-get was %0) +float_0))) (list i (inc i) (+ i 2)))
		(elem-set cell 2 :t)))

(defun wreck-node (det mass p)
	; (wreck-node det mass p) -> (name slots d lo hi (first count))
	;section p of a mass, made from its numbers in its details the first
	;time it is wanted, (wreck-tree)
	(defq nodes (first det))
	(unless (defq node (elem-get nodes p))
		(bind '(secs sl lohi snames) (slice det 15 19))
		(defq b (* p +parts_sec) at (elem-get secs (+ b 1)) o (* p 6))
		(elem-set nodes p (setq node (list (elem-get snames (dec (elem-get secs b)))
			(slice sl at (+ at (elem-get secs (+ b 2)))) (elem-get mass 6)
			(slice lohi o (+ o 3)) (slice lohi (+ o 3) (+ o 6))
			(nums (elem-get secs (+ b 3)) (elem-get secs (+ b 4)))))))
	node)

(defun wreck-row-nodes (this slot)
	; (wreck-row-nodes this slot) -> (node ...)
	;the sections of a whole, its slot (name :nil 0 lo hi d j ps)
	(bind '(& & & & & d & ps) slot)
	(defq det (elem-get (get :details this) d) mass (elem-get (get :masses this) d))
	(map (# (wreck-node det mass %0)) ps))

(defun wreck-patches (det ps side)
	; (wreck-patches det ps side) -> ((p ...) ...)
	;sections ps of a storey in patches, those whose middles are in the
	;same square so big a side, in the order first met
	(defq lohi (elem-get det 17) keys (list) out (list) side (+ side side))
	(each (lambda (p)
			(defq o (* p 6)
				k (+ (n2i (floor (/ (+ (elem-get lohi o) (elem-get lohi (+ o 3))) side)))
					(* 65536 (n2i (floor (/ (+ (elem-get lohi (+ o 2)) (elem-get lohi (+ o 5))) side))))))
			(cond
				((defq i (find k keys)) (push (elem-get out i) p))
				(:t (push keys k) (push out (list p)))))
		ps)
	out)

(defun wreck-slots (det nodes)
	; (wreck-slots det nodes) -> ((key insts) ...)
	;the leaves of sections of a mass's details by their shapes' keys, their
	;instances as they stand, each with the faces no other of its section
	;hides
	(defq keys (second det) bufs (elem-get det 5) got (Fmap 11) order (list))
	(each (lambda (node)
			(defq slots (second node) i 0)
			(while (< i (length slots))
				(bind '(k at n) (slice slots i (setq i (+ i 3))))
				(unless (defq g (. got :find k)) (push order k) (. got :insert k (setq g (list))))
				(push g (slice (elem-get bufs k) (* at +leaf_inst) (* (+ at n) +leaf_inst)))))
		nodes)
	(map (# (list (elem-get keys %0) (apply (const cat) (. got :find %0)))) order))

(defun wreck-leaves (det sec)
	; (wreck-leaves det sec) -> (leaf ...)
	;the leaves of a section of a mass's details, each (name at d lo hi
	;key), of its mass's, (wreck-tree)
	(bind '(first_leaf count) (elem-get sec 5))
	(bind '(boxes lkeys names) (slice det 11 14))
	(defq d (third sec) boxes (nums-convert (slice boxes (* first_leaf 6) (* (+ first_leaf count) 6)) (doubles)))
	(map! (lambda ()
			(defq i (!) b (* (- i first_leaf) 6) k (elem-get lkeys i))
			(list (elem-get names (% k +parts_names)) i d (slice boxes b (+ b 3)) (slice boxes (+ b 3) (+ b 6)) (/ k +parts_names)))
		'() first_leaf (+ first_leaf count)))

(defun wreck-celled (this got)
	; (wreck-celled this ((key insts) ...)) -> ((key insts cell) ...)
	;a thing's leaves, as (wreck-carry) takes them: their instances
	;floats, a tree's pieces doubles, and with them the cell of their key,
	;all the wreck's of it the one, (key placed), where those that move are
	;placed each frame, (:batches)
	(defq cells (get :carried this))
	(map (lambda ((key insts))
			(unless (defq cell (. cells :find key)) (. cells :insert key (setq cell (list key (floats)))))
			(list key (if (floats? insts) insts (nums-convert insts (floats))) cell))
		got))

(defun wreck-groups (this rec)
	; (wreck-groups this rec) -> ((key insts cell) ...)
	;the leaves of a part by their shapes' keys, their instances as they
	;stood: a leaf's whole, a section's its own, a whole's all its
	;sections', made the first time they are wanted
	(unless (defq got (elem-get rec +rec_groups))
		(defq slot (elem-get rec +rec_slot) dets (get :details this))
		(setq got (wreck-celled this (case (first rec)
			;a leaf alone, all its faces shown
			(5 (defq det (elem-get dets (third slot)) place (elem-get (elem-get det 14) (second slot))
					buf (if (< place +parts_at) (elem-get det 9) (elem-get (elem-get det 5) (dec (/ place +parts_at))))
					i (* (% place +parts_at) +leaf_inst) one (slice buf i (+ i +leaf_inst)))
				(elem-set one +inst_hide +float_0)
				(list (list (elem-get (second det) (elem-get slot 5)) one)))
			((3 4) (wreck-slots (elem-get dets (third slot)) (list slot)))
			(:t (wreck-slots (elem-get dets (elem-get slot 5)) (wreck-row-nodes this slot))))))
		(elem-set rec +rec_groups got))
	got)

(defun wreck-unrubble (this rec)
	; (wreck-unrubble this rec)
	;a thing no longer among the rubble at rest: its places in the
	;rubble's buffers hidden
	(when (defq slots (elem-get rec +rec_rubble))
		(each (lambda ((c at n)) (wreck-hide (first c) at n) (elem-set c 2 :t)) slots)
		(elem-set rec +rec_rubble :nil)))

(defun wreck-tree-rest (this thing rec)
	; (wreck-tree-rest this thing rec)
	;a section or leaf come to rest: its leaves placed where it lies, among
	;the rubble's buffers, each key's in parts of +rubble_most at most, each
	;part (floats mesh dirty box), its box grown round each come to it,
	;never shrunk, (:draws)
	(defq mover (. (get :world this) :mover) mid (. mover :place thing))
	(bind '(p q) (wreck-pose mover thing rec))
	(defq rubble (get :rubble this) r (* (vec-length (elem-get rec +rec_dims)) +double_1/2)
		lo (nums-sub mid (doubles r r r)) hi (nums-add mid (doubles r r r)))
	(elem-set rec +rec_rubble (map (lambda ((key src &))
			(defq n (/ (length src) +leaf_inst) parts (. rubble :find key))
			(unless parts (. rubble :insert key (setq parts (list))))
			(defq c (if (nempty? parts) (last parts)))
			(if (or (not c) (> (+ (/ (length (first c)) +leaf_inst) n) +rubble_most)) (push parts (setq c (list (floats) :nil :t :nil))))
			(defq at (/ (length (first c)) +leaf_inst))
			(elem-set c 0 (cat (first c) (wreck-place src p q)))
			(elem-set c 2 :t)
			(elem-set c 3 (if (defq box (elem-get c 3)) (list (nums-min (first box) lo) (nums-max (second box) hi)) (list lo hi)))
			(list c at n))
		(wreck-groups this rec))))

(defun wreck-still (this thing rec &optional batch)
	; (wreck-still this thing rec [batch])
	;a thing still, standing in a storey's mesh, :storey, or come to rest
	;among the rubble, :tree, or of the one it was in, if it was shaken
	(elem-set rec +rec_state :still)
	(when batch
		(elem-set rec +rec_batch batch)
		(if (eql batch :tree) (wreck-tree-rest this thing rec)))
	(wreck-dirty this rec))

(defun wreck-unhold (this thing rec)
	; (wreck-unhold this thing rec)
	;a thing no longer in its cell, of its walls or floors, the cells lost
	;kept, (mass ps), or (mass :all) of a mass whole, for what stood on
	;them to be looked at, (wreck-carrying)
	(when (defq m (elem-get rec +rec_mass))
		;of an island falling, (wreck-drop), nothing stood on it any more
		(defq lost (if (eql (elem-get m 7) -1) (list) (get :lost this)))
		(cond
			;a mass whole, all its cells, it the only thing in them
			((= (first rec) 6)
				(each (# (fill %0 (length %0) -1)) (list (third m) (elem-get m 3)))
				(push lost (list m :all)))
			((>= (first rec) 7)
				;a storey or a patch whole, the cells of its sections
				(defq walls (* (first m) (second m)) wall_cells (third m) slab_cells (elem-get m 3) ps (list))
				(each (lambda (p)
						(defq cells (if (< p walls) wall_cells slab_cells) c (if (< p walls) p (- p walls)))
						(when (= (elem-get cells c) thing) (elem-set cells c -1) (push ps p)))
					(elem-get (elem-get rec +rec_slot) 7))
				(push lost (list m ps)))
			(:t (elem-set (elem-get m (if (= (first rec) 3) 2 3)) (elem-get rec +rec_cell) -1)
				(push lost (list m (list (+ (elem-get rec +rec_cell) (if (= (first rec) 3) 0 (* (first m) (second m)))))))))
		(elem-set rec +rec_mass :nil)))

(defun wreck-bbox (this thing rec)
	; (wreck-bbox this thing rec) -> (lo hi)
	;a part's box square to the world: as it was built, its node's, while
	;it stands in its cell; once it has moved, its body's, +shrink of it,
	;made as big as the part again about its middle
	(cond
		((elem-get rec +rec_mass) (slice (elem-get rec +rec_slot) 3 5))
		(:t (bind '(lo hi) (. (get :world this) :aabb thing))
			(defq mid (nums-scale (nums-add lo hi) +double_1/2) half (nums-scale (nums-sub hi lo) (const (/ +double_1/2 +shrink))))
			(list (nums-sub mid half) (nums-add mid half)))))


(defun wreck-unlink (this thing &optional by)
	; (wreck-unlink this thing [by])
	;rubble no longer on what held it, each of those told so, but for any
	;of by, what holds it now: a list of what lies on a thing is of what
	;does, not of all that ever did
	(defq holds (get :holds this))
	(each (lambda (o)
			(unless (and by (find o by))
				(when (defq got (. holds :find o))
					(if (defq i (find thing got)) (setq got (erase got i (inc i))))
					(if (empty? got) (. holds :erase o) (. holds :insert o got)))))
		(ifn (. (get :on this) :find thing) '())))

(defun wreck-link (this thing by)
	; (wreck-link this thing by)
	;rubble at rest held by the parts by, (wreck-on?), each told it lies on
	;it, so as one goes all that lies on it, and on that, is known and
	;never looked for, (wreck-islands); none by, what is fixed holds it
	(defq on (get :on this) holds (get :holds this) old (. on :find thing))
	(if old (wreck-unlink this thing by))
	(each (lambda (o)
			(unless (and old (find o old))
				(if (defq got (. holds :find o)) (push got thing) (. holds :insert o (list thing)))))
		by)
	(if (nempty? by) (. on :insert thing by) (. on :erase thing)))

(defun wreck-went (this thing)
	; (wreck-went this thing)
	;a still thing that holds nothing now, what lay on it kept to fall or
	;be asked again, (wreck-islands)
	(defq holds (get :holds this))
	(wreck-unlink this thing)
	(. (get :on this) :erase thing)
	(when (defq got (. holds :find thing))
		(. holds :erase thing)
		(push (get :went this) (list thing got))))

(defun wreck-hand (this thing)
	; (wreck-hand this thing)
	;a whole about to be opened, its parts standing where it stood: what
	;lies on it asked again which of them holds it, not let fall
	(defq on (get :on this) holds (get :holds this))
	(when (defq got (. holds :find thing))
		(. holds :erase thing)
		(each (lambda (o)
				(when (and (defq by (. on :find o)) (find thing by))
					(wreck-unlink this o)
					(. on :erase o)
					(push (get :fresh this) o)))
			got)))

(defun wreck-track (rec)
	; (wreck-track rec) -> doubles
	;a thing's track, made the first time it is wanted: never moved, the
	;ground under it not asked for, as if asked a world away
	(unless (defq track (elem-get rec +rec_track))
		(elem-set rec +rec_track (setq track (cat (const (doubles +double_0 +double_0 +double_0 +double_0 +double_0
			+double_0 (n2d 1000000000) +double_0))))))
	track)

(defun wreck-tipped (rec was)
	; (wreck-tipped rec was)
	;a thing tipped off what held it, or fallen since, so it may be again
	(elem-set (wreck-track rec) +track_tipped (if was +double_1 +double_0)))

(defun wreck-tipped? (rec)
	; (wreck-tipped? rec) -> :t | :nil
	;was it tipped, and has it not fallen since
	(and (defq track (elem-get rec +rec_track)) (= (elem-get track +track_tipped) +double_1)))

(defun wreck-wake (this thing rec vel &optional turn)
	; (wreck-wake this thing rec vel [turn])
	;a thing awake and falling, a velocity added to what it has, at rest
	;none, and a spin if said, else none, gravity and what it meets to
	;turn it
	(defq world (get :world this) mover (. world :mover) was (elem-get rec +rec_state))
	(if (eql was :still) (wreck-dirty this rec))
	(wreck-unrubble this rec)
	(wreck-unhold this thing rec)
	(. world :wake thing)
	(. mover :set thing :accel +gravity :bounce +bounce :grind +grind :gyre +gyre :drag +drag)
	(. mover :push thing vel)
	(. mover :spin thing (ifn turn (const (doubles +double_0 +double_0 +double_0))))
	(elem-set rec +rec_state :moving)
	(defq track (wreck-track rec) v (. mover :velocity thing))
	(elem-set track +track_vx (first v)) (elem-set track +track_vy (second v)) (elem-set track +track_vz (third v))
	(elem-set track +track_rest +double_0)
	(elem-set rec +rec_moved (get :now this))
	;what lay on it falls with it, if it stood, (wreck-islands), never
	;for a piece new made, nothing yet on it
	(unless (find was '(:moving :new :falling)) (wreck-went this thing))
	;once among those that move, though it is pushed again
	(unless (eql was :moving) (push (get :moving this) thing)))

(defun wreck-whole-key (b n)
	; (wreck-whole-key b n) -> num
	;building n of block b as what rubble lies on, (wreck-fixed-key)
	(- -1 (* b 256) n))

(defun wreck-fixed-key (this o)
	; (wreck-fixed-key this o) -> :nil | num
	;a building whole or a tree standing, by its body, as what rubble lies
	;on is kept, (wreck-link): under 0, no thing's number, a building's by
	;its block and place, so the same when it comes near again; :nil the
	;ground or a plinth, which never go
	(cond
		((defq got (. (get :whole_bodies this) :find o)) (wreck-whole-key (first got) (second got)))
		((defq got (. (get :tree_bodies this) :find o)) (- -1 +key_trees got))))

(defun wreck-on? (this thing)
	; (wreck-on? this thing) -> :t | :nil | way
	;is a thing held by what is under its box, (wreck-bbox): in a slab of
	;it, a little in from its sides, from +stand_up over its foot to
	;+stand_down under, the ground, a plinth, a building whole or a tree,
	;fixed, holding it, or other parts still reaching lower than its foot,
	;not those beside it nor those falling past, holding it only if its
	;middle is over the span of them under it, as its weight is: :nil if
	;nothing is under it, else the way, x z, its middle is off that span,
	;the way it tips; :on_by the parts under it, or the buildings whole
	;and trees, (wreck-fixed-key), none if the ground or a plinth holds it
	(defq world (get :world this) recs (get :recs this) rec (elem-get recs thing) by (list))
	(def this :on_by by)
	(bind '(lo hi) (wreck-bbox this thing rec))
	(defq region (list :box (max +stand_in (- (* (- (first hi) (first lo)) +double_1/2) +stand_in))
			(const (* (+ +stand_up +stand_down) +double_1/2))
			(max +stand_in (- (* (- (third hi) (third lo)) +double_1/2) +stand_in)))
		at (doubles (* (+ (first lo) (first hi)) +double_1/2) (+ (second lo) (const (* (- +stand_up +stand_down) +double_1/2)))
			(* (+ (third lo) (third hi)) +double_1/2))
		foot (- (second lo) +stand_lower))
	(cond
		;the ground, a plinth or a tree under it holds it, a building whole
		;only if it is on its top, not against its side
		((nempty? (defq fixed (filter (lambda ((o &ignore))
					(or (not (defq top (. (get :whole_tops this) :find o))) (< top (+ (second lo) +stand_up))))
				(. world :within region at (const (bit-mask +type_ground +type_whole +type_tree))))))
			(defq keys (map (lambda ((o &ignore)) (wreck-fixed-key this o)) fixed))
			(if (every (# %0) keys) (each (# (push by %0)) keys))
			:t)
		;parts looked for +stand_grow wider, as a body is +shrink of its part,
		;those whose part's own box reaches into the slab under it kept
		(:t (defq xa (+ (first lo) +stand_in) xb (- (first hi) +stand_in) za (+ (third lo) +stand_in) zb (- (third hi) +stand_in)
				ya (- (second lo) +stand_down) top_most (+ (second lo) +stand_down) mid_twice (+ (second lo) (second hi)))
			;the span of those under it, each clipped to its footprint
			(defq sx0 :nil sx1 :nil sz0 :nil sz1 :nil)
			(each (lambda ((o &ignore))
					(and (/= o thing) (defq r (elem-get recs o)) (find (elem-get r +rec_state) '(:still :shake))
						(bind '(olo ohi) (wreck-bbox this o r))
						(< (second olo) foot) (> (second ohi) ya)
						;under it, not beside it: what stands as built by its top,
						;what lies by its middle lower than the thing's
						(if (elem-get r +rec_mass) (< (second ohi) top_most) (< (+ (second olo) (second ohi)) mid_twice))
						(< (first olo) xb) (> (first ohi) xa) (< (third olo) zb) (> (third ohi) za)
						(push by o)
						(setq sx0 (min (ifn sx0 (first ohi)) (max (first olo) xa)) sx1 (max (ifn sx1 (first olo)) (min (first ohi) xb))
							sz0 (min (ifn sz0 (third ohi)) (max (third olo) za)) sz1 (max (ifn sz1 (third olo)) (min (third ohi) zb)))))
				(. world :within (list :box (+ (second region) +stand_grow) (+ (third region) +stand_grow) (+ (elem-get region 3) +stand_grow))
					at (const (bit-mask +type_part +type_leafy))))
			(cond
				((not sx0) :nil)
				(:t (defq mx (* (+ (first lo) (first hi)) +double_1/2) mz (* (+ (third lo) (third hi)) +double_1/2)
						dx (cond ((< mx sx0) (- mx sx0)) ((> mx sx1) (- mx sx1)) (+double_0))
						dz (cond ((< mz sz0) (- mz sz0)) ((> mz sz1) (- mz sz1)) (+double_0)))
					(if (and (= dx +double_0) (= dz +double_0)) :t (doubles dx dz)))))))

(defun wreck-gone (this thing rec)
	; (wreck-gone this thing rec)
	;a thing no more, the still looked at again, (wreck-stands)
	(defq state (elem-get rec +rec_state))
	(when (or (eql state :still) (eql state :shake))
		(wreck-went this thing)
		(elem-set rec +rec_state :gone))
	(if (eql state :still) (wreck-dirty this rec))
	(wreck-unhold this thing rec)
	(wreck-unrubble this rec)
	;no more among those that move, if it was, so not left where it went
	;and come to rest there, out of the world, its number another's
	(if (eql state :moving) (def this :moving (filter (# (/= %0 thing)) (get :moving this))))
	(elem-set rec +rec_state :gone)
	(. (get :world this) :remove thing))

(defun wreck-sweep (this thing rec)
	; (wreck-sweep this thing rec)
	;a thing at rest swept away, where it lay and how big kept for the app,
	;(:swept), the grit it leaves
	(defq p (. (. (get :world this) :mover) :place thing))
	(push (get :swept this) (list (first p) (third p) (reduce max (elem-get rec +rec_dims))))
	(wreck-gone this thing rec))

(defun wreck-seen? (this p &optional way)
	; (wreck-seen? this p [way]) -> :t | :nil
	;is a place in the walker's view across, a little wider, (:tidy), or
	;would it be if it faced way
	(defq way (ifn way (get :tidy_way this)) dx (- (first p) (get :tidy_x this)) dz (- (third p) (get :tidy_z this))
		ahead (+ (* dx (first way)) (* dz (second way))))
	(and (> ahead (const (neg +tidy_edge)))
		(<= (abs (- (* dx (second way)) (* dz (first way)))) (+ (* ahead (get :tidy_spread this) +tidy_wider) +tidy_edge))))

(defun wreck-seen-since? (this p)
	; (wreck-seen-since? this p) -> :t | :nil
	;is a place in the walker's view, or was it any time in the last
	;+seen_for, by the ways it has faced, so what falls as the walker
	;glances away is still falling as it looks back
	(or (wreck-seen? this p) (some (# (wreck-seen? this p (second %0))) (get :tidy_ways this))))

(defun wreck-far? (this thing rec)
	; (wreck-far? this thing rec) -> :t | :nil
	;is a leaf or a section further from the walker than one at rest is
	;kept, a section the further, nearer if it is out of the walker's view
	;across, (:tidy) (:effects), (wreck-seen?)
	(defq p (. (. (get :world this) :mover) :place thing))
	(> (/ (vec-length (doubles (- (first p) (get :tidy_x this)) (- (third p) (get :tidy_z this))))
			(if (= (first rec) 5) +double_1 +tidy_section))
		(if (wreck-seen? this p) (get :tidy_far this) (get :tidy_behind this))))

(defun wreck-shatter (this at q dims vel blast)
	; (wreck-shatter this at q dims vel blast)
	;a pane burst into shards, the more the bigger, each flying from where
	;it was on the pane, spinning, gone after a while; no more than
	;(:effects) says
	(defq n (min (get :shard_most this) (max 2 (n2i (/ (* (first dims) (second dims)) +shard_area))))
		shards (get :shards this) now (get :now this) ground (get :ground this))
	(times n
		(defq p (nums-add at (quat-vec3-rot q (doubles (* (first dims) (rnd-between +double_-1/2 +double_1/2))
				(* (second dims) (rnd-between +double_-1/2 +double_1/2)) +double_0)))
			v (nums-add (wreck-kick this vel p blast) (nums-scale (rnd-way) +shard_burst)))
		(push shards (list p v q (rnd-way) (rnd-between +double_2 (const (n2d 12))) now
			(doubles (rnd-between +double_1/10 (const (n2d 0.4))) (rnd-between +double_1/10 (const (n2d 0.4))) +shard_thin)
			+kind_shard (const (doubles +double_0 +double_0 (n2d 0.3) (n2d 0.3)))))))

(defun wreck-puff (this thing rec)
	; (wreck-puff this thing rec) -> (p v dims leafy)
	;a piece gone in a puff of its dust, for the app to show, (:dusted), a
	;crown's green, a whole's all through its box as it lay, (dims turn);
	;where it was, how fast it went, its size and if leaves
	(defq mover (. (get :world this) :mover) p (cat (. mover :place thing)) v (cat (. mover :velocity thing))
		dims (elem-get rec +rec_dims) leafy (. this :leafy? (elem-get rec +rec_kind))
		box (if (<= 6 (first rec) 8) (list dims (slice (elem-get (get :spins mover) thing) 3 7))))
	(wreck-gone this thing rec)
	(push (get :dusted this) (list p (reduce max dims) v leafy box))
	(list p v dims leafy))

(defun wreck-dust (this thing rec blast)
	; (wreck-dust this thing rec blast)
	;a piece too small to break blasted to dust, (wreck-puff), a few
	;crumbs of it flying a moment, of its stuff, as the shards do but
	;sooner gone, none of leaves
	(defq kind (elem-get rec +rec_kind) off +dust_off shards (get :shards this) born (- (get :now this) (- +shard_life +dust_for)))
	(bind '(p v dims leafy) (wreck-puff this thing rec))
	(times (if leafy 0 +dust_bits)
		(defq at (nums-add p (nums-mul dims (doubles (rnd-between +double_-1/2 +double_1/2)
			(rnd-between +double_-1/2 +double_1/2) (rnd-between +double_-1/2 +double_1/2)))))
		(push shards (list at (nums-add (wreck-kick this v at blast) (nums-scale (rnd-way) +dust_burst)) (quat-unity) (rnd-way)
			(rnd-between +double_5 (const (n2d 15))) born
			(nums-scale (doubles (rnd-between +double_1/2 +double_1) (rnd-between +double_1/2 +double_1) (rnd-between +double_1/2 +double_1))
				(* (reduce min dims) (const (n2d 0.3))))
			kind off))))

(defun wreck-pulverise? (this blast)
	; (wreck-pulverise? this blast) -> :t | :nil
	;is this a blast bigger than a shot's, a missile's, which makes dust of
	;what it breaks, and not parts that would break again as they land
	(and blast (> (get :blast_reach this) +blast_reach)))

(defun wreck-thin (this &optional room)
	; (wreck-thin this [room])
	;more moving than +moving_most, less the room for more if asked: so many
	;over of the sections and leaves moving puffed to dust, (wreck-puff),
	;those out of the walker's view first, (wreck-seen?), then the lowest,
	;then the longest moving, never a whole, a storey, a patch or a mass, the
	;top of a fall; no more than +thin_most a step, the rest the next, so a
	;fall broken into thousands at once halts nothing
	(defq moving (get :moving this) over (min +thin_most (- (+ (length moving) (ifn room 0)) +moving_most)))
	(when (> over 0)
		(defq recs (get :recs this) mover (. (get :world this) :mover) now (get :now this) keyed (list) gone (Fset 101))
		(each (lambda (thing)
				(defq rec (elem-get recs thing))
				(when (<= 3 (first rec) 5)
					(defq p (. mover :place thing))
					(push keyed (list (+ (if (wreck-seen? this p) +thin_seen +double_0) (second p)
						(* (- (elem-get rec +rec_moved) now) +thin_age)) thing)))
				(task-slice))
			moving)
		(each! (lambda ((& thing))
				(wreck-puff this thing (elem-get recs thing))
				(. gone :insert thing)
				(task-slice))
			(list (sort keyed (lambda ((a &) (b &)) (cond ((< a b) -1) ((> a b) 1) (0))))) 0 (min over (length keyed)))
		(def this :moving (filter (# (not (. gone :find %0))) moving))))

(defun wreck-room (this)
	; (wreck-room this)
	;room made among what moves for what a blast of :blast_reach throws,
	;what is out of the walker's view the first to go, (wreck-thin)
	(wreck-thin this (if (wreck-pulverise? this :t) +room_missile +room_shot)))

(defun wreck-stand (this mid dims rung slot mass cell id)
	; (wreck-stand this mid dims rung slot mass cell id) -> thing
	;a part of a building standing where it is, asleep, among the still of
	;its storeys' meshes, its box its own
	(defq world (get :world this) half (nums-scale dims (* +double_1/2 +shrink))
		thing (. world :add :part mid (list :box (first half) (second half) (third half)) :type +type_part
			:spin (cat +still_spin (quat-unity)) :mass (* (first dims) (second dims) (third dims) +density) :spin_top +tumble_most)
		;its origin its own, the world holding mid as its place, moved
		rec (list rung slot mass cell id dims (get :kind_plain this)
			:still :nil :nil :nil +double_0 :nil (cat mid)))
	(. world :sleep thing)
	(wreck-rec this thing rec)
	(wreck-still this thing rec :storey)
	thing)

(defun wreck-section-stand (this det mass p id)
	; (wreck-section-stand this det mass p id)
	;section p of a mass standing in its cell
	(defq node (wreck-node det mass p))
	(bind '(lo hi) (slice node 3 5))
	(defq walls (* (first mass) (second mass)) wall (< p walls)
		thing (wreck-stand this (nums-scale (nums-add lo hi) +double_1/2) (nums-sub hi lo) (if wall 3 4)
			node mass (if wall p (- p walls)) id))
	(elem-set (elem-get mass (if wall 2 3)) (if wall p (- p walls)) thing))

(defun wreck-whole-stand (this det mass j id ps rung &optional box)
	; (wreck-whole-stand this det mass j id ps rung [box])
	;sections ps of a mass standing whole, one thing in all their cells:
	;rung 6 the mass, j -1, 7 storey j, 8 a patch of it; its box round
	;them, (wreck-box), if not given; none if ps is empty
	(defq walls (* (first mass) (second mass)))
	(when (nempty? ps)
		(bind '(lo hi) (ifn box (wreck-box (elem-get det 17) ps)))
		(defq thing (wreck-stand this (nums-scale (nums-add lo hi) +double_1/2) (nums-sub hi lo) rung
				(list (case rung (6 :mass) (7 :storey) (:t :patch)) :nil 0 lo hi (elem-get mass 6) j ps) mass j id))
		(each (# (elem-set (elem-get mass (if (< %0 walls) 2 3)) (if (< %0 walls) %0 (- %0 walls)) thing)) ps)))

(defun wreck-parts-in (rec)
	; (wreck-parts-in rec) -> num
	;how many sections or leaves a part is of, a whole its own
	(if (>= (first rec) 6) (length (elem-get (elem-get rec +rec_slot) 7)) 1))

(defun wreck-loose-dust? (cell)
	; (wreck-loose-dust? cell) -> :t | :nil
	;is a section of a cell, knocked loose by a missile's blast, dust, not
	;thrown whole, one in +pulverise_loose of them: the same each time it
	;is asked, as it is opened and as it is blasted
	(/= (% (>>> (* (+ cell 11) 40503) 5) +pulverise_loose) 0))

(defun wreck-section-dust? (this det p walls blast)
	; (wreck-section-dust? this det p walls blast) -> :nil | (lo hi mid)
	;would a missile's blast, at blast, knock section p of a mass loose and
	;make dust of it, not near enough to break it nor out of its reach: its
	;box and its middle if so
	(defq lohi (elem-get det 17) o (* p 6))
	(and (wreck-pulverise? this blast) (wreck-loose-dust? (if (< p walls) p (- p walls)))
		(defq lo (slice lohi o (+ o 3)) hi (slice lohi (+ o 3) (+ o 6)) mid (nums-scale (nums-add lo hi) +double_1/2))
		(<= +blast_break (/ (vec-dist blast mid) (get :blast_reach this)) +double_1)
		(list lo hi mid)))

(defun wreck-dusty? (this rec blast)
	; (wreck-dusty? this rec blast) -> :t | :nil
	;a whole that would open into its sections, half of them or more dust
	;by a blast to come, (wreck-section-dust?)
	(defq mass (elem-get rec +rec_mass) det (elem-get (get :details this) (elem-get mass 6)) ps (elem-get (elem-get rec +rec_slot) 7)
		walls (* (first mass) (second mass)))
	(and (wreck-pulverise? this blast) (<= (length ps) +patch_least)
		(>= (* 2 (length (filter (# (wreck-section-dust? this det %0 walls blast)) ps))) (length ps))))

(defun wreck-section-open (this det mass p id blast)
	; (wreck-section-open this det mass p id blast)
	;section p of a whole just opened standing in its cell, but one a
	;missile's blast, at blast, would knock loose and make dust of a puff
	;of it at once, its cell left empty, never made a body to be gone the
	;same step
	(cond
		((defq gone (wreck-section-dust? this det p (* (first mass) (second mass)) blast))
			(bind '(lo hi mid) gone)
			(push (get :dusted this) (list mid (reduce max (nums-sub hi lo)) (doubles +double_0 +double_0 +double_0) :nil :nil)))
		(:t (wreck-section-stand this det mass p id))))

(defun wreck-parts (this det ps at)
	; (wreck-parts this det ps at) -> ((p ...) ...)
	;what sections ps of a storey, or of a patch of it, open into: big
	;patches, +patch_big a side, and only those of them a blast at a place
	;reaches, if one does, or if there is but one, small ones, +patch_side:
	;so the far side of a storey hit is a few things, not hundreds
	(defq big (wreck-patches det ps +patch_big))
	(if (= (length big) 1)
		(wreck-patches det ps +patch_side)
		(reduce (lambda (out part)
				(if (and at (progn (bind '(lo hi) (wreck-box (elem-get det 17) part))
						(< (vec-length (nums-max (nums-max (nums-sub lo at) (nums-sub at hi)) (const (doubles +double_0 +double_0 +double_0))))
							(get :blast_reach this))))
					(cat out (wreck-patches det part +patch_side))
					(push out part)))
			big (list))))

(defun wreck-open (this thing rec &optional blast ready)
	; (wreck-open this thing rec [blast ready])
	;a whole standing broken open where it stands, each part whole and
	;asleep: a mass into its storeys, a storey into its patches, or its
	;sections if it has few, a big patch into small ones, a small one into
	;its sections, (wreck-parts); by a blast, at blast, the finer near it,
	;and a missile's, some of those sections dust, (wreck-section-open),
	;none yet if it is to come, ready, (:ready)
	(defq mass (elem-get rec +rec_mass) id (elem-get rec +rec_id) j (elem-get rec +rec_cell)
		det (elem-get (get :details this) (elem-get mass 6)) ps (elem-get (elem-get rec +rec_slot) 7)
		parts (if (and (/= (first rec) 6) (> (length ps) +patch_least)) (wreck-parts this det ps blast) '()) dusted (if ready :nil blast))
	(wreck-hand this thing)
	(wreck-gone this thing rec)
	(cond
		((= (first rec) 6)
			(bind '(rows boxes) (slice det 19 21))
			(times (second mass) (wreck-whole-stand this det mass (!) id (elem-get rows (!)) 7 (elem-get boxes (!)))))
		((> (length parts) 1)
			(each (# (if (> (length %0) 1)
					(wreck-whole-stand this det mass j id %0 8)
					(wreck-section-open this det mass (first %0) id dusted)))
				parts))
		((each (# (wreck-section-open this det mass %0 id dusted)) ps))))

(defun wreck-wall-bay (ni nj k)
	; (wreck-wall-bay ni nj k) -> c
	;the bay square of a storey's floor at the foot of wall cell k, the
	;walls round a mass's faces as (wreck-tree) is given them: along z1 from
	;x0, down x1 from z1, back along z0 from x1, up x0 from z0
	(cond
		((< k ni) (+ k (* (dec nj) ni)))
		((< k (+ ni nj)) (+ (dec ni) (* (- (+ ni nj -1) k) ni)))
		((< k (+ ni ni nj)) (- (+ ni ni nj -1) k))
		((* (- k ni ni nj) ni))))

(defun wreck-bay-walls (ni nj c)
	; (wreck-bay-walls ni nj c) -> (k ...)
	;the wall cells along the side of bay square c of a floor, none if it
	;is not at an edge, two at a corner, (wreck-wall-bay)
	(defq i (% c ni) jz (/ c ni) out (list))
	(if (= jz (dec nj)) (push out i))
	(if (= i (dec ni)) (push out (+ ni (- nj 1 jz))))
	(if (= jz 0) (push out (+ ni nj (- ni 1 i))))
	(if (= i 0) (push out (+ ni ni nj jz)))
	out)

(defun wreck-cell-holder (mass p)
	; (wreck-cell-holder mass p) -> thing | -1
	;what holds cell p of a mass, -1 if nothing stands there
	(defq walls (* (first mass) (second mass)))
	(if (< p walls) (elem-get (third mass) p) (elem-get (elem-get mass 3) (- p walls))))

(defun wreck-ring (this mass j)
	; (wreck-ring this mass j) -> (count u v)
	;how many wall cells of storey j's ring stand, and the middle of them,
	;in bays from the ring's corner, (wreck-wall-bay), summed, if not all
	;do: kept till one is lost, (wreck-stale)
	(defq rings (get :rings this) key (+ (* (elem-get mass 6) 256) j))
	(unless (defq got (. rings :find key))
		(bind '(perim floors wcells & ni nj &ignore) mass)
		(defq row (slice wcells (* j perim) (* (inc j) perim)) c 0 u +double_0 v +double_0)
		(each (# (if (/= %0 -1) (++ c))) row)
		(if (< 0 c perim)
			(each (lambda (h)
					(when (/= h -1)
						(defq k (!))
						(cond
							((< k ni) (setq u (+ u (n2d k) +double_1/2) v (+ v (n2d nj))))
							((< k (+ ni nj)) (setq u (+ u (n2d ni)) v (+ v (n2d (- (+ ni nj) k)) (neg +double_1/2))))
							((< k (+ ni ni nj)) (setq u (+ u (n2d (- (+ ni ni nj) k)) (neg +double_1/2))))
							((setq v (+ v (n2d (- k ni ni nj)) +double_1/2))))))
				row))
		(. rings :insert key (setq got (list c u v))))
	got)

(defun wreck-weak (this mass)
	; (wreck-weak this mass) -> (j [(dx dz)])
	;the lowest storey of a mass whose wall ring cannot carry what stands
	;over it, of its own storeys and those of a mass on it, the mass's
	;floors if none: too little of it stands, +carry_share and
	;+load_storey more for each storey over it, or what stands is off to
	;one side, its middle further than +load_off of half the ring's width
	;from the ring's; and the way the ring's middle is off it, to tip what
	;falls: kept till what stands changes, (wreck-stands)
	(defq d (elem-get mass 6) key (- -1 d) cache (get :reach this))
	(unless (defq got (. cache :find key))
		(bind '(perim floors wcells & ni nj & & (& & dx dz)) mass)
		(defq counts (nums) top -1 extra 0 on 0 hu (* (n2d ni) +double_1/2) hv (* (n2d nj) +double_1/2)
			got (list floors))
		(times floors
			(defq c (first (wreck-ring this mass (!))))
			(push counts c)
			(if (> c 0) (setq top (!))))
		;a mass standing on this one, top then one past its last storey, not
		;the topmost that stands
		(each (lambda (up)
				(when (eql (elem-get up 7) d)
					(bind '(up_perim up_floors up_wcells &ignore) up)
					(if (some! (# (/= %0 -1)) (list up_wcells) :nil 0 up_perim)
						(setq extra (+ extra up_floors) top floors on 1))))
			(get :masses this))
		(defq j -1)
		(while (< (setq j (inc j)) top)
			(defq c (elem-get counts j) above (+ (- top j on) extra)
				need (* (min +load_most (+ +carry_share (* +load_storey (n2d above)))) (n2d perim))
				tip :nil)
			(when (< c perim)
				(when (> c 0)
					(bind '(& u v) (wreck-ring this mass j))
					(setq u (- hu (/ u (n2d c))) v (- hv (/ v (n2d c))))
					(if (or (/= u +double_0) (/= v +double_0)) (setq tip (list (* u dx) (* v dz)))))
				(when (or (< (n2d c) need) (and tip (> (max (/ (abs u) hu) (/ (abs v) hv)) +load_off)))
					(setq got (list j tip) top j))))
		(. cache :insert key got))
	got)

(defun wreck-foot? (this mass k)
	; (wreck-foot? this mass k) -> :t | :nil
	;does the foot of first storey wall cell k of a mass stand: the ground,
	;or the roof of the mass under it, its bay square under the cell's
	;middle, so long as +carry_share of the wall ring of that mass's top
	;storey stands, for a roof carried across from a few walls carries
	;itself, never a mass on it
	(cond
		((not (defq low (elem-get mass 7))) :t)
		((>= (first (wreck-weak this (defq under (elem-get (get :masses this) low)))) (second under))
			(bind '(& lf & lb lni lnj & & (ax az dx dz)) under)
			(defq o (* k 6) lohi (elem-get (elem-get (get :details this) (elem-get mass 6)) 17)
				x (* (+ (elem-get lohi o) (elem-get lohi (+ o 3))) +double_1/2)
				z (* (+ (elem-get lohi (+ o 2)) (elem-get lohi (+ o 5))) +double_1/2)
				i (max 0 (min (dec lni) (n2i (floor (/ (- x ax) dx)))))
				jz (max 0 (min (dec lnj) (n2i (floor (/ (- z az) dz))))))
			(/= (elem-get lb (+ (* (dec lf) lni lnj) (* jz lni) i)) -1))))

(defun wreck-walled (this ni nj)
	; (wreck-walled this ni nj) -> nums
	;the bay square at the foot of each wall cell of a ring, (wreck-wall-bay),
	;made once for masses so many bays each way
	(defq key (+ (* ni 65536) nj) walled (get :walled this))
	(unless (defq got (. walled :find key))
		(. walled :insert key (setq got (nums)))
		(times (* 2 (+ ni nj)) (push got (wreck-wall-bay ni nj (!)))))
	got)

(defun wreck-ring-reach (this mass row)
	; (wreck-ring-reach this mass row) -> nums
	;of each cell of a storey's wall ring how many cells it is through
	;those standing from one that stands on the one under it, the first
	;storey's on its foot, (wreck-foot?), -1 if none or further than any
	;may be and be held, +carry_wall and one more, (wreck-spread-ring):
	;kept till a cell it goes by is lost, (wreck-stale)
	(defq key (+ (* (elem-get mass 6) 256) (* row 2)) reach (get :reach this))
	(unless (defq got (. reach :find key))
		(bind '(perim & wcells &ignore) mass)
		(defq under wcells)
		(when (= row 0)
			(setq under (nums))
			(times perim (push under (if (and (/= (elem-get wcells (!)) -1) (wreck-foot? this mass (!))) 0 -1))))
		(. reach :insert key (setq got (wreck-spread-ring wcells (* row perim) under (* (max 0 (dec row)) perim) perim +carry_wall))))
	got)

(defun wreck-reach (this mass row bays)
	; (wreck-reach this mass row bays) -> nums
	;a storey's wall ring's, (wreck-ring-reach), or its floor's if bays, of
	;each bay square how many it is from one carried, +carry_bays and one
	;more at most: by a wall cell along its side that is itself carried
	;from under, never by walls hung over a hole, so the parts of a storey
	;do not hold each other up by their floors; or of a run unbroken
	;across the floor the short way, both its ends carried so, a span, not
	;an overhang, (wreck-spread-floor): kept as a ring's is
	(cond
		(bays
			(defq key (+ (* (elem-get mass 6) 256) (* row 2) 1) reach (get :reach this))
			(unless (defq got (. reach :find key))
				(bind '(& & & bcells ni nj &ignore) mass)
				(. reach :insert key (setq got (wreck-spread-floor bcells (* row ni nj) (wreck-ring-reach this mass row)
					(wreck-walled this ni nj) ni nj +carry_bays))))
			got)
		((wreck-ring-reach this mass row))))

(defun wreck-lost-rows (lost)
	; (wreck-lost-rows lost) -> ((mass rows all) ...)
	;of the cells lost, each (mass ps), or (mass :all) of a mass whole gone,
	;the storeys they were in, each mass the once: rows a number of each
	;storey's wall ring and of its floor, the one after the other, 0 if none
	;of it was lost, 1 if some was but is held again, 2 if some is gone; all
	;:t if it went whole, its storeys lost since it was opened told too. A
	;blast loses hundreds of cells of a few storeys, so what is done for a
	;storey is done the once, not for each
	(defq seen (Fmap 31) out (list))
	(each (lambda ((mass ps))
			(bind '(perim floors wcells bcells ni nj d &ignore) mass)
			(unless (defq got (. seen :find d))
				(. seen :insert d (setq got (list mass (fill (nums) (* floors 2) 0) :nil)))
				(push out got))
			(cond
				((eql ps :all) (elem-set got 2 :t))
				(:t (defq rows (second got) walls (* perim floors) n (* ni nj))
					(each (lambda (p)
							(defq on (if (< p walls) (* (/ p perim) 2) (inc (* (/ (- p walls) n) 2))))
							(when (< (elem-get rows on) 2)
								(elem-set rows on (if (= (if (< p walls) (elem-get wcells p) (elem-get bcells (- p walls))) -1) 2 1))))
						ps))))
		lost)
	out)

(defun wreck-stale (this lost)
	; (wreck-stale this lost)
	;what was worked out of the storeys cells lost were in or carried,
	;(wreck-reach), and how weak their masses are, (wreck-weak), let go of,
	;each mass and its storeys, (wreck-lost-rows): a wall ring's it and its
	;floor and those over it, a floor's itself; those of masses on a mass,
	;and the mass it is on
	(defq reach (get :reach this) rings (get :rings this) masses (get :masses this) drop (lambda (d row bays)
		(. reach :erase (+ (* d 256) (* row 2) bays))))
	(each (lambda ((mass rows all))
			(bind '(& floors & & & & d low &ignore) mass)
			(. reach :erase (- -1 d))
			(and low (>= low 0) (. reach :erase (- -1 low)))
			(each (lambda (up) (when (eql (elem-get up 7) d) (drop (elem-get up 6) 0 0) (drop (elem-get up 6) 0 1) (. reach :erase (- -1 (elem-get up 6))))) masses)
			(if all
				(times floors (drop d (!) 0) (drop d (!) 1) (. rings :erase (+ (* d 256) (!))))
				(each (lambda (how)
						(defq j (/ (!) 2))
						(cond
							((= how 0))
							((= (% (!) 2) 0)
								(. rings :erase (+ (* d 256) j))
								(drop d j 0) (drop d j 1) (drop d (inc j) 0) (drop d (inc j) 1))
							((drop d j 1))))
					rows)))
		lost))

(defun wreck-held? (mass row bays k reach)
	; (wreck-held? mass row bays k reach) -> :t | :nil
	;is cell k of a storey's wall ring, or of its floor if bays, carried, by
	;the ring's or floor's reach, (wreck-reach): a bay square by a wall at
	;its side or near enough one carried; a wall cell of the first storey on
	;its foot; another by the one under it or near enough one carried, over
	;a hole more than a storey deep only right beside it
	(defq r (elem-get reach k))
	(cond
		(bays (or (<= 0 r (const (inc +carry_bays)))
			(some (# (/= (elem-get (third mass) (+ (* row (first mass)) %0)) -1)) (wreck-bay-walls (elem-get mass 4) (elem-get mass 5) k))))
		((= row 0) (= r 0))
		((<= 0 r (if (and (>= row 2) (= (elem-get (third mass) (+ (* (- row 2) (first mass)) k)) -1)) 1 (const (inc +carry_wall)))))))

(defun wreck-row-loose (this mass row bays got)
	; (wreck-row-loose this mass row bays got)
	;the parts standing in a storey's wall ring, or its floor if bays, any
	;of whose cells there is not carried, (wreck-held?), put in the set got
	;to be asked, (wreck-carried?), all if it or one under it is too weak,
	;(wreck-weak)
	(bind '(perim floors wcells bcells ni nj &ignore) mass)
	(defq cells (if bays bcells wcells) n (if bays (* ni nj) perim) at (* row n) weak (first (wreck-weak this mass))
		weak (and (< weak floors) (<= weak row)))
	(cond
		(weak (each! (# (if (/= %0 -1) (. got :insert %0))) (list cells) at (+ at n)))
		;but few are not held at once, (wreck-unheld)
		(:t (defq reach (wreck-reach this mass row bays))
			(each (# (unless (wreck-held? mass row bays %0 reach) (. got :insert (elem-get cells (+ at %0)))))
				(wreck-unheld cells at reach (if bays (const (inc +carry_bays)) 0))))))

(defun wreck-carried? (this thing rec)
	; (wreck-carried? this thing rec) -> :t | :nil | :open | (dx dz)
	;is a part standing as built carried, by the rigging of its mass, not
	;by what boxes are under it: a wall cell stands on the wall cell under
	;it, a storey's floor on that storey's walls at its edges and carries
	;nothing, each joined to those beside it, a mass's first storey on its
	;foot, the ground, or the roof of the mass under it, (wreck-foot?).
	;+carry_share of its cells must be, (wreck-held?): so a storey on two
	;corners falls and one a shot took a few walls from stands, a wall cell
	;over a hole hangs between its neighbours, and a floor carried on one
	;side reaches a little out from it, never across. Over a storey too
	;weak to carry what stands over it, (wreck-weak), nothing is carried,
	;and tips the way the middle is off what stands of it. A storey or patch
	;whole only some of it carried, :open, to be opened into its parts, each
	;then asked
	(defq mass (elem-get rec +rec_mass) held 0)
	(bind '(perim floors wcells & ni nj &ignore) mass)
	(defq walls (* perim floors) n (* ni nj) cell (elem-get rec +rec_cell)
		ps (if (>= (first rec) 7) (elem-get (elem-get rec +rec_slot) 7))
		row (case (first rec)
			(6 floors)
			((7 8) (if (< (defq p (first ps)) walls) (/ p perim) (/ (- p walls) n)))
			(3 (/ cell perim))
			(:t (/ cell n)))
		weak (wreck-weak this mass))
	(cond
		((and (< (first weak) floors) (<= (first weak) row)) (second weak))
		((= (first rec) 3) (wreck-held? mass row :nil (% cell perim) (wreck-reach this mass row :nil)))
		((= (first rec) 4) (wreck-held? mass row :t (% cell n) (wreck-reach this mass row :t)))
		(:t (defq ring (wreck-reach this mass (if ps row 0) :nil) bays (if ps (wreck-reach this mass row :t)) all 0)
			(if ps
				(each (lambda (p)
						(++ all)
						(if (if (< p walls) (wreck-held? mass row :nil (% p perim) ring) (wreck-held? mass row :t (% (- p walls) n) bays)) (++ held)))
					ps)
				(times perim (when (= (elem-get wcells (!)) thing) (++ all) (if (= (elem-get ring (!)) 0) (++ held)))))
			(cond
				((< (n2d held) (max +double_1 (* +carry_share (n2d all)))) :nil)
				((and ps (< held all)) :open)
				(:t)))))

(defun wreck-carrying (this lost got)
	; (wreck-carrying this lost got)
	;the parts standing as built that may have been carried by cells lost,
	;each mass and its storeys, (wreck-lost-rows), put in the set got: those not carried, (wreck-row-loose), of the wall ring and floor of each storey the
	;cells were in or stood under, (wreck-reach), as a floor is carried
	;across from its edges; and of a mass's top storey or the whole of
	;it, the first storey's walls of any mass on it; and of a mass with a
	;storey newly too weak to carry what stands over it, (wreck-weak), all
	;that stand from it up, and any mass on it. A cell held again, as a
	;whole is opened into its parts, (wreck-open), lost no longer
	(defq masses (get :masses this) rows (Fset 31) weaks (get :weaks this)
		row (lambda (mass j bays)
			(when (< j (second mass))
				(defq key (+ (* (elem-get mass 6) 256) (* j 2) (if bays 1 0)))
				(unless (. rows :find key)
					(. rows :insert key)
					(wreck-row-loose this mass j bays got))))
		on (lambda (mass)
			(each (lambda (up)
					(and (defq low (elem-get up 7)) (= low (elem-get mass 6))
						(row up 0 :nil)))
				masses)))
	(each (lambda ((mass lost_rows all))
			(defq floors (second mass))
			(if all (on mass))
			(each (lambda (how)
					(when (= how 2)
						;a wall cell carries its ring, its storey's floor and
						;the ring over it, a bay square its floor and the ring
						;over it
						(defq j (/ (!) 2) bays (= (% (!) 2) 1))
						(row mass j bays)
						(unless bays (row mass j :t))
						(row mass (inc j) :nil)
						(if (= j (dec floors)) (on mass))))
				lost_rows))
		lost)
	(each (lambda ((mass &ignore))
			(bind '(& floors & & & & d &ignore) mass)
			(when (< (defq j (first (wreck-weak this mass))) (ifn (. weaks :find d) floors))
				(. weaks :insert d j)
				(push (get :weak_now this) (list mass j))))
		lost))

(defun wreck-box-near (this thing rec at)
	; (wreck-box-near this thing rec at) -> double
	;how far a place is from a part's box, turned as it lies
	(defq p (. (get :world this) :mover) c (. p :place thing) half (nums-scale (elem-get rec +rec_dims) +double_1/2)
		d (nums-max (nums-sub (nums-abs (quat-vec3-rot (quat-conj (slice (elem-get (get :spins p) thing) 3 7)) (nums-sub at c))) half)
			(const (doubles +double_0 +double_0 +double_0))))
	(vec-length d))

(defun wreck-near-open (this at far &optional time)
	; (wreck-near-open this at far [time]) -> :t | :nil
	;the wholes a blast at a place reaches standing in their cells opened, a
	;mass into its storeys, a storey into its patches and they into
	;sections, till none it reaches is whole; a whole fallen or at rest is
	;as any other part. Of a blast yet to come, (:ready), till time us are
	;gone but always one, or a slow machine would never be done, :t if
	;there may be more, but those most of which it will make dust of, its
	;own to open, (wreck-section-open)
	(defq world (get :world this) recs (get :recs this) opened :t began (pii-time) more :nil one :nil)
	(while opened
		(setq opened :nil)
		(each (lambda ((thing &ignore))
				(and (< thing (length recs)) (defq rec (elem-get recs thing)) (>= (first rec) 6)
					(eql (elem-get rec +rec_state) :still) (elem-get rec +rec_mass) (< (wreck-box-near this thing rec at) far)
					(cond
						((not time))
						((and one (>= (- (pii-time) began) time)) (setq more :t) :nil)
						((not (wreck-dusty? this rec at))))
					(setq opened :t one :t)
					(wreck-open this thing rec at (if time :ready))))
			(. world :near at (* far +blast_shake) +type_part))
		(if more (setq opened :nil)))
	more)

(defun wreck-tree-break (this thing rec blast &optional few)
	; (wreck-tree-break this thing rec blast [few])
	;a part a rung down as it falls or where it lies: a whole into its
	;sections, a section into its leaves, each placed where it was in it,
	;thrown; no more than there is room for among those moving,
	;+moving_most, the rest one puff of dust as big as it, (:dusted), never
	;made only to be thinned, (wreck-thin); or no more than few, spread
	;through it, the rest gone, its dust the caller's, (wreck-crushed)
	(defq world (get :world this) mover (. world :mover) p (cat (. mover :place thing))
		q (slice (elem-get (get :spins mover) thing) 3 7) v (cat (. mover :velocity thing))
		o (elem-get rec +rec_origin) id (elem-get rec +rec_id) storey (>= (first rec) 6) slot (elem-get rec +rec_slot)
		d (if storey (elem-get slot 5) (third slot)) det (elem-get (get :details this) d)
		parts (if storey (wreck-row-nodes this slot) (wreck-leaves det slot)))
	(wreck-gone this thing rec)
	(defq room (- +moving_most (length (get :moving this))) n (length parts))
	;few are the caller's to have made room for
	(and few (< (setq room few) n)
		(setq parts (filter (lambda (&) (/= (/ (* (!) room) n) (/ (* (inc (!)) room) n))) parts)))
	(if (< room (length parts))
		(push (get :dusted this) (list p (reduce max (elem-get rec +rec_dims)) v :nil (if storey (list (elem-get rec +rec_dims) q)))))
	(each! (lambda (leaf)
			(bind '(& & & lo hi &ignore) leaf)
			(defq mid (nums-scale (nums-add lo hi) +double_1/2) dims (nums-sub hi lo)
				at (nums-add p (quat-vec3-rot q (nums-sub mid o))) half (nums-scale dims (* +double_1/2 +shrink))
				piece (. world :add :part at (list :box (first half) (second half) (third half)) :type +type_part
					:spin (cat +still_spin q) :mass (* (first dims) (second dims) (third dims) +density) :spin_top +tumble_most)
				piece_rec (list (cond ((not storey) 5) ((eql (first leaf) :wall) 3) (4)) leaf :nil -1 id dims (get :kind_plain this)
					:new :nil :nil :nil +double_0 :nil mid))
			(wreck-rec this piece piece_rec)
			;a leaf's kind its instance's
			(unless storey (elem-set piece_rec +rec_kind
				(first (nums-convert (slice (second (first (wreck-groups this piece_rec))) +inst_kind (inc +inst_kind)) (doubles)))))
			(wreck-wake this piece piece_rec (wreck-kick this v at blast) (nums-scale (rnd-way) (rnd-between +double_0 +break_turn))))
		(list parts) 0 (max 0 (min room (length parts)))))

(defun tree-kick (v)
	; (tree-kick v) -> doubles
	;a piece of a tree thrown at v, (wreck-kick), as heavy as it is: out
	;+tree_throw as fast, up and down as fast, up no faster than +tree_up
	(defq out (nums-scale v +tree_throw))
	(elem-set out 1 (min (second v) +tree_up))
	out)

(defun wreck-tree? (rec)
	; (wreck-tree? rec) -> :t | :nil
	;is a thing of a tree, a piece of one torn apart or one fallen whole:
	;its record's second field (:felled ...), where a building's has its
	;slot or a part of it
	(and (list? (defq of (second rec))) (nempty? of) (eql (first of) :felled)))

(defun wreck-blown (this thing rec at)
	; (wreck-blown this thing rec at) -> doubles
	;what a blast at a place adds to the velocity of a thing loose, its
	;throw, (wreck-kick), only that: one flying keeps what it had, never
	;given it twice; a tree's as heavy as it is, (tree-kick), so a piece
	;of one, a crown's clump or a trunk, or one fallen whole, is thrown
	;again as it was first, never as a brick
	(defq kick (wreck-kick this (const (doubles +double_0 +double_0 +double_0)) (. (. (get :world this) :mover) :place thing) at))
	(if (wreck-tree? rec) (tree-kick kick) kick))

(defun wreck-pieces (this p q o v specs blast)
	; (wreck-pieces this p q o v specs blast)
	;pieces of a tree, each (key insts mid dims kind), its instances as it
	;stood about o, now at p turned q, moving v: each a part, rung 5,
	;thrown, the faster if near a blast, as heavy as it is, (tree-kick); a
	;clump of its crown leafy, meeting only the ground, the buildings and
	;the trees standing
	(defq world (get :world this))
	(each (lambda ((key insts mid dims kind))
			(defq at (nums-add p (quat-vec3-rot q (nums-sub mid o))) half (nums-scale dims (* +double_1/2 +shrink))
				leafy (. this :leafy? kind)
				piece (. world :add :part at (list :box (first half) (second half) (third half))
					:type (if leafy +type_leafy +type_part) :mask (if leafy (const (bit-mask +type_ground +type_whole +type_tree)) -1)
					:spin (cat +still_spin q) :mass (* (first dims) (second dims) (third dims) +density) :spin_top +tumble_most)
				rec (list 5 (list :felled) :nil -1 0 dims kind :new :nil :nil :nil +double_0
					(wreck-celled this (list (list key insts))) mid))
			(wreck-rec this piece rec)
			(wreck-wake this piece rec (tree-kick (wreck-kick this v at blast)) (nums-scale (rnd-way) (rnd-between +double_0 +break_turn))))
		specs))

(defun wreck-felled-specs (this parts)
	; (wreck-felled-specs this parts) -> ((key insts mid dims kind) ...)
	;a tree's pieces above its stump, of its instances as it stood, its
	;trunk first: the trunk cut at the stump's top, each clump of its crown;
	;or a lamp's, its post, its arm and its head, gone dark
	(defq trunk (nums-convert (third (first parts)) (doubles)) at (slice trunk 0 3) size (slice trunk 8 11)
		low (+ (second at) +tree_sink +stump_high) top (+ (second at) (second size)))
	(elem-set trunk 1 low) (elem-set trunk 9 (- top low))
	(cat (list (list "trunk" (nums-convert trunk (floats))
			(doubles (+ (first at) (* (first size) +double_1/2)) (* (+ low top) +double_1/2) (+ (third at) (* (third size) +double_1/2)))
			(doubles (first size) (- top low) (third size)) (elem-get trunk +inst_kind)))
		(map! (lambda ((key & inst))
				(defq d (nums-convert inst (doubles)) q (doubles (elem-get d 7) (elem-get d 4) (elem-get d 5) (elem-get d 6))
					dims (slice d 8 11) kind (elem-get d +inst_kind) inst (cat inst))
				(when (/= kind (defq down (. this :felled_kind kind)))
					(setq kind down)
					(elem-set inst +inst_kind (n2f kind)))
				(list key inst (nums-add (slice d 0 3) (quat-vec3-rot q (nums-scale dims +double_1/2))) dims kind))
			(list parts) 1)))

(defun wreck-felled-dust (this p q o v specs)
	; (wreck-felled-dust this p q o v specs)
	;a tree's or a lamp's pieces, as (wreck-pieces) has them, all dust: each
	;clump of a crown a puff of green, its trunk or a lamp's post one all
	;along it
	(each (lambda ((& & mid dims kind))
			(defq leafy (. this :leafy? kind))
			(push (get :dusted this) (list (nums-add p (quat-vec3-rot q (nums-sub mid o))) (reduce max dims) (cat v) leafy
				(unless leafy (list dims q)))))
		specs))

(defun wreck-felled-break (this thing rec blast)
	; (wreck-felled-break this thing rec blast)
	;a tree fallen broken, its trunk and each clump of its crown a piece, or
	;by a missile's blast dust
	(defq mover (. (get :world this) :mover) p (cat (. mover :place thing))
		q (slice (elem-get (get :spins mover) thing) 3 7) v (cat (. mover :velocity thing)))
	(wreck-gone this thing rec)
	(if (wreck-pulverise? this blast)
		(wreck-felled-dust this p q (elem-get rec +rec_origin) v (second (elem-get rec +rec_slot)))
		(wreck-pieces this p q (elem-get rec +rec_origin) v (second (elem-get rec +rec_slot)) blast)))

(defun wreck-pulverise (this thing rec blast)
	; (wreck-pulverise this thing rec blast)
	;a part fallen, or a section, gone in a puff of dust as big as it, but
	;one in +pulverise of the parts it is made of, thrown, as there is room
	;for them among those moving
	(defq mover (. (get :world this) :mover) slot (elem-get rec +rec_slot) whole (>= (first rec) 6) dims (elem-get rec +rec_dims)
		n (if whole (length (elem-get slot 7)) (length (wreck-leaves (elem-get (get :details this) (third slot)) slot)))
		few (min (/ (+ n (dec +pulverise)) +pulverise) (- +moving_most (length (get :moving this)))))
	(cond
		((<= few 0) (wreck-puff this thing rec))
		(:t (push (get :dusted this) (list (cat (. mover :place thing)) (reduce max dims) (cat (. mover :velocity thing)) :nil
				(if whole (list dims (slice (elem-get (get :spins mover) thing) 3 7)))))
			(wreck-tree-break this thing rec blast few))))

(defun wreck-puffs-join (this from)
	; (wreck-puffs-join this from)
	;the puffs of dust made since there were from of them, those near each
	;other, by the cells of +puff_cell they are in, made one as big as all
	;of them, going as they did: a blast that makes dust of hundreds shows
	;a cloud for each few metres of what went, not one for each thing
	(defq dusted (get :dusted this) out (slice dusted 0 from) cells (Fmap 101))
	(each! (lambda (puff)
			(bind '(at size v leafy box) puff)
			(cond
				((or leafy box) (push out puff))
				(:t (defq key (+ (n2i (floor (/ (first at) +puff_cell))) (* 65536 (n2i (floor (/ (second at) +puff_cell))))
						(* 4294967296 (n2i (floor (/ (third at) +puff_cell)))))
						half (nums-scale (const (doubles +double_1/2 +double_1/2 +double_1/2)) size) lo (nums-sub at half) hi (nums-add at half))
					(if (defq cell (. cells :find key))
						(progn (elem-set cell 0 (nums-min (first cell) lo)) (elem-set cell 1 (nums-max (second cell) hi))
							(elem-set cell 2 (nums-add (third cell) v)) (elem-set cell 3 (inc (elem-get cell 3))))
						(. cells :insert key (list lo hi v 1))))))
		(list dusted) from)
	(. cells :each (lambda (& (lo hi v n))
		(push out (list (nums-scale (nums-add lo hi) +double_1/2) (reduce (const max) (nums-sub hi lo)) (nums-scale v (/ +double_1 (n2d n))) :nil :nil))))
	(def this :dusted out))

(defun wreck-break (this thing blast)
	; (wreck-break this thing blast) -> :t | :nil
	;a part a rung down: a whole standing in its cells opened, (wreck-open),
	;one fallen or at rest broken into its sections where it is, if there
	;is room for them among those moving, else to dust, a section
	;into its leaves, a leaf to dust if blasted, its glass shattered if a
	;window's; :nil if a leaf not blasted; a missile's blast making dust of
	;a section or a whole fallen at once, (wreck-pulverise)
	(defq rec (elem-get (get :recs this) thing))
	(cond
		((= (first rec) 9) (wreck-felled-break this thing rec blast) :t)
		((and (>= (first rec) 6) (elem-get rec +rec_mass)) (wreck-open this thing rec) :t)
		((and (/= (first rec) 5) (wreck-pulverise? this blast)) (wreck-pulverise this thing rec blast) :t)
		;a whole fallen with no room among those moving for all its
		;sections a puff of dust as big as it, (wreck-puff), never kept
		;whole to break on a pile later
		((and (>= (first rec) 6)
				(> (+ (length (get :moving this)) (length (elem-get (elem-get rec +rec_slot) 7))) +moving_most))
			(wreck-puff this thing rec) :t)
		((or (= (first rec) 3) (= (first rec) 4) (>= (first rec) 6)) (wreck-tree-break this thing rec blast) :t)
		((= (first rec) 5)
			(when blast
				(when (eql (first (elem-get rec +rec_slot)) :window)
					(defq mover (. (get :world this) :mover) dims (elem-get rec +rec_dims))
					(wreck-shatter this (. mover :place thing) (slice (elem-get (get :spins mover) thing) 3 7)
						(doubles (max (first dims) (third dims)) (second dims)) (. mover :velocity thing) blast))
				(wreck-dust this thing rec blast)
				:t))))

(defun wreck-fall (this thing rec)
	; (wreck-fall this thing rec)
	;a still thing nothing holds let fall: rubble let fall so before and
	;come to rest, not fallen since, (:step), pinched by the sides of what
	;is round it, broken a rung down, a piece a puff of dust; else no more
	;of what stands or lies, what lay on it let go of too, (wreck-went),
	;and kept with its box for the end of the step, to fall with all that
	;falls near it, (wreck-clumps)
	(cond
		((and (not (elem-get rec +rec_mass)) (wreck-tipped? rec))
			(unless (wreck-break this thing :nil) (wreck-puff this thing rec)))
		(:t (wreck-tipped rec :t)
			(defq box (wreck-bbox this thing rec))
			(if (eql (elem-get rec +rec_state) :still) (wreck-dirty this rec))
			(wreck-unhold this thing rec)
			(elem-set rec +rec_state :falling)
			(wreck-went this thing)
			(push (get :fallers this) (list thing (cat (first box)) (cat (second box)))))))

(defun wreck-gap (this lows dy)
	; (wreck-gap this lows dy) -> double
	;how far boxes, each (thing lo hi), dy below where they are kept, may
	;fall before the first of them comes down on the ground, the top of a
	;building whole, or a part still
	(defq world (get :world this) recs (get :recs this) tops (get :whole_tops this) gap (const (n2d 1000)))
	(each (lambda ((& lo hi))
			(defq foot (- (second lo) dy) up (+ foot +stand_up) cx (* (+ (first lo) (first hi)) +double_1/2) cz (* (+ (third lo) (third hi)) +double_1/2)
				top (. this :height cx cz))
			(when (< top foot)
				(defq half (* (- up top) +double_1/2) at (doubles cx (- up half) cz)
					hx (max +stand_in (- (* (- (first hi) (first lo)) +double_1/2) +stand_in)) hz (max +stand_in (- (* (- (third hi) (third lo)) +double_1/2) +stand_in)))
				(each (lambda ((o &ignore)) (and (defq y (. tops :find o)) (< y up) (setq top (max top y))))
					(. world :within (list :box hx half hz) at +type_whole))
				(each (lambda ((o &ignore))
						(when (and (defq r (elem-get recs o)) (find (elem-get r +rec_state) '(:still :shake)))
							(bind '(olo ohi) (wreck-bbox this o r))
							(and (< (defq y (second ohi)) up) (> y top) (< (first olo) (+ cx hx)) (> (first ohi) (- cx hx))
								(< (third olo) (+ cz hz)) (> (third ohi) (- cz hz)) (setq top y))))
					(. world :within (list :box (+ hx +double_1) half (+ hz +double_1)) at (const (bit-mask +type_part +type_leafy)))))
			(setq gap (min gap (max +double_0 (- foot top)))))
		lows)
	gap)

(defun wreck-burst (this)
	; (wreck-burst this) -> num
	;how many parts of a storey of an island, or of a clump, a blast in the
	;air throws out of it: +isle_burst, or one in +pulverise of that if a
	;missile's
	(if (wreck-pulverise? this :t) (/ +isle_burst +pulverise) +isle_burst))

(defun wreck-clump (this got)
	; (wreck-clump this got)
	;things, each (thing lo hi), let fall as one, a clump: (dy vel far got
	;lows parts box isle), how far it has fallen and how fast, how far
	;it has to, (wreck-gap), its things, those of them lowest each so far
	;apart, that come down on what is under them first, its leaves by
	;their shapes, (key insts mesh), as they lay, the box round it, and
	;the island it lies on, if one let go of this step is under it,
	;falling with it, (wreck-drop), till the storey it lay in is crushed.
	;None of its things a body of the world as it falls, so a thousand are
	;as cheap as one
	(defq recs (get :recs this) world (get :world this) mover (. world :mover) collide (. world :collide) bodies (get :bodies world)
		lo (second (first got)) hi (third (first got)) insts (Fmap 31) parts (list) cols (Fmap 101) lows (list)
		give (lambda (key f) (if (defq l (. insts :find key)) (push l f) (. insts :insert key (list f)))))
	(each (lambda (entry)
			(bind '(thing a b) entry)
			(defq rec (elem-get recs thing) slots (elem-get rec +rec_rubble))
			(setq lo (nums-min lo a) hi (nums-max hi b))
			(defq col (+ (n2i (floor (/ (+ (first a) (first b)) +clump_column))) (* 65536 (n2i (floor (/ (+ (third a) (third b)) +clump_column))))))
			(if (or (not (defq was (. cols :find col))) (< (second a) (second (second was)))) (. cols :insert col entry))
			(cond
				;rubble, its leaves as they lie in the rubble's buffers
				(slots
					(each (lambda ((key & &) (c at n)) (give key (slice (first c) (* at +leaf_inst) (* (+ at n) +leaf_inst))))
						(wreck-groups this rec) slots)
					(wreck-unrubble this rec))
				(:t (bind '(p q) (wreck-pose mover thing rec))
					(each (lambda ((key src &)) (give key (wreck-place src p q))) (wreck-groups this rec))))
			(def world :bodied (dec (get :bodied world)))
			(. collide :detach thing)
			(elem-set bodies thing :nil)
			(task-slice))
		got)
	(. insts :each (lambda (key l) (push parts (list key (apply (const cat) l) :nil))))
	(. cols :each (lambda (& entry) (push lows entry)))
	(setq lows (sort lows (lambda ((& a &) (& b &)) (cond ((< (second a) (second b)) -1) ((> (second a) (second b)) 1) (0))))
		lows (slice lows 0 (min +clump_lows (length lows))))
	;an island let go of this step it lies on
	(defq mid (nums-scale (nums-add lo hi) +double_1/2) isle (some (lambda (isle)
			(and (= (first isle) +double_0) (nempty? (elem-get isle 3))
				(> (second lo) (- (first (last (elem-get isle 3))) +double_1/2))
				(some (lambda ((& & m j))
						(bind '(a b) (elem-get (elem-get (elem-get (get :details this) (elem-get m 6)) 20) j))
						(and (<= (first a) (first mid) (first b)) (<= (third a) (third mid) (third b))))
					(elem-get isle 3))
				isle))
		(get :isles this)))
	(push (get :clumps this) (list +double_0 +double_0 (if isle +double_0 (wreck-gap this lows +double_0)) got lows parts (list lo hi) isle)))

(defun wreck-clumps (this)
	; (wreck-clumps this)
	;all let fall this step, (wreck-fall), those near each other together,
	;by the cells of +clump_cell they are in, those beside each other
	;joined: so many or more a clump, (wreck-clump), unless +clump_most
	;are falling, fewer woken each to fall for itself, or dust if there
	;is no room for it among those moving
	(when (nempty? (defq all (get :fallers this)))
		(def this :fallers (list))
		(defq cells (Fmap 101) recs (get :recs this))
		(each (lambda (entry)
				(bind '(& a b) entry)
				(defq mid (nums-add a b) key (+ (n2i (floor (/ (first mid) +clump_cell))) (* 65536 (n2i (floor (/ (third mid) +clump_cell))))
						(* 4294967296 (n2i (floor (/ (second mid) +clump_cell))))))
				(if (defq l (. cells :find key)) (push l entry) (. cells :insert key (list entry))))
			all)
		(defq keys (list))
		(. cells :each (lambda (key &) (push keys key)))
		(each (lambda (key)
				(when (defq l (. cells :find key))
					(. cells :erase key)
					(defq got l todo (list key))
					(while (defq at (pop todo))
						(each (lambda (off)
								(when (defq l (. cells :find (+ at off)))
									(. cells :erase (+ at off))
									(setq got (cat got l)) (push todo (+ at off))))
							+clump_round))
					(cond
						((and (>= (length got) +clump_least) (< (length (get :clumps this)) +clump_most))
							(wreck-clump this got))
						((each (lambda ((thing & &))
								(defq rec (elem-get recs thing))
								(if (and (<= 3 (first rec) 5) (>= (length (get :moving this)) +moving_most))
									(wreck-puff this thing rec)
									(wreck-wake this thing rec (const (doubles +double_0 +double_0 +double_0)))))
							got)))))
			keys)))

(defun wreck-lay (this thing rec)
	; (wreck-lay this thing rec)
	;a thing of a clump come down laid at rest where it is, a body again,
	;among the rubble, asked what holds it, (wreck-stands), let go of
	;instead if it is far off, (wreck-far?)
	(defq world (get :world this) small (<= 3 (first rec) 5))
	(cond
		((and small (wreck-far? this thing rec)) (wreck-sweep this thing rec))
		(:t (. world :shape thing (first (elem-get (get :forms world) thing)))
			(. world :wake thing)
			(. world :sleep thing)
			(wreck-still this thing rec :tree)
			(push (get :fresh this) thing)
			(if small (push (get :loose this) thing)))))

(defun wreck-landed (this clump &optional blast)
	; (wreck-landed this clump [blast])
	;a clump come down, or burst in the air by a blast: one come down
	;slower than +clump_soft laid as it is, (wreck-lay), its wholes broken;
	;a faster one some of it falling on, +clump_rubble spread through it,
	;as there is room, or +isle_burst thrown out by a blast, the lowest
	;+clump_laid of the rest laid, all else one puff of dust as big as it;
	;heard
	(bind '(dy vel & got & parts (lo hi) &ignore) clump)
	(defq recs (get :recs this) world (get :world this) mover (. world :mover) soft (and (not blast) (< vel +clump_soft)) n (length got)
		room (if blast (wreck-burst this) (max 0 (min (if soft 12 +clump_rubble) (- +moving_most (length (get :moving this))))))
		share (if soft +double_0 (/ (n2d (min n room)) (n2d n))) due +double_0 laid (cond (blast 0) (soft n) (+clump_laid)) dust :nil
		fell (doubles +double_0 (neg vel) +double_0))
	(each (# (if (third %0) (push (get :unmeshed this) (third %0)))) parts)
	(unless soft (setq got (sort got (lambda ((& a &) (& b &)) (cond ((< (second a) (second b)) -1) ((> (second a) (second b)) 1) (0))))))
	(each (lambda ((thing & &))
			(defq rec (elem-get recs thing) p (. mover :place thing))
			(elem-set p 1 (- (second p) dy))
			(if (> vel +settle_speed) (wreck-tipped rec :nil))
			(setq due (+ due share))
			(cond
				;a whole broken, never laid as one
				((>= (first rec) 6)
					(elem-set (. mover :velocity thing) 1 (neg vel))
					(defq all (wreck-parts-in rec) few (min room (max 1 (/ all 3))))
					(if (< few all) (setq dust :t))
					(wreck-tree-break this thing rec blast few)
					(setq room (max 0 (- room (/ all 3)))))
				((> due (const (n2d 0.999)))
					(setq due (- due +double_1))
					(. world :shape thing (first (elem-get (get :forms world) thing)))
					(wreck-wake this thing rec (if blast (wreck-kick this fell p blast) fell) (nums-scale (rnd-way) (rnd-between +double_0 +break_turn))))
				((> laid 0) (-- laid) (wreck-lay this thing rec))
				(:t (setq dust :t) (wreck-gone this thing rec)))
			(task-slice))
		got)
	(defq mid (nums-scale (nums-add lo hi) +double_1/2) dims (nums-sub hi lo))
	(elem-set mid 1 (- (second mid) dy))
	(if dust (push (get :dusted this) (list mid (reduce max dims) (doubles +double_0 (* vel +double_-1/2) +double_0) :nil (list dims (quat-unity)))))
	(when (or blast (> vel +crash_jolt))
		(defq heard (min n +isle_heard))
		(def this :crashes (+ (get :crashes this) heard) :crash_at (nums-add (get :crash_at this) (nums-scale mid (n2d heard))))))

(defun wreck-clumps-drop (this dt)
	; (wreck-clumps-drop this dt)
	;the clumps falling, (wreck-clump), moved on as one each: with the
	;island it lies on till the storey it lay in is crushed, then for
	;itself; as it has fallen as far as it had to, if what it would have
	;come down on is gone further yet, else landed, (wreck-landed)
	(when (nempty? (defq clumps (get :clumps this)))
		(def this :clumps (list))
		(each (lambda (clump)
				(bind '(dy vel far & lows & (lo &ignore) isle) clump)
				(cond
					((and isle (nempty? (defq bands (elem-get isle 3))) (> (second lo) (- (first (last bands)) +double_1/2)))
						(elem-set clump 0 (first isle)) (elem-set clump 1 (second isle))
						(push (get :clumps this) clump))
					(:t (when isle
							(elem-set clump 7 :nil)
							(setq far (+ dy (wreck-gap this lows dy))))
						(setq vel (+ vel (* (neg (second +gravity)) dt)) dy (+ dy (* vel dt)))
						(and (>= dy far) (> (defq more (wreck-gap this lows far)) (const (n2d 0.3))) (setq far (+ far more)))
						(elem-set clump 0 (min dy far)) (elem-set clump 1 vel) (elem-set clump 2 far)
						(if (>= dy far) (wreck-landed this clump) (push (get :clumps this) clump)))))
			clumps)))

(defun wreck-clumps-blast (this at)
	; (wreck-clumps-blast this at) -> count
	;the clumps falling a blast reaches burst, (wreck-landed); how many
	;things of them it broke
	(defq broke 0)
	(def this :clumps (filter (lambda (clump)
			(bind '(dy & & got & & (lo hi) &ignore) clump)
			(defq fell (doubles +double_0 dy +double_0))
			(cond
				((> (vec-length (nums-max (nums-max (nums-sub (nums-sub lo fell) at) (nums-sub at (nums-sub hi fell)))
						(const (doubles +double_0 +double_0 +double_0)))) (* (get :blast_reach this) +blast_break)))
				(:t (wreck-landed this clump at)
					(setq broke (+ broke (length got)))
					:nil)))
		(cat (get :clumps this))))
	broke)

(defun wreck-islands (this)
	; (wreck-islands this)
	;all that lay on what moved or went, (wreck-went), let go of at once:
	;a thing whose last hold went falls, (wreck-fall), and so what lay on
	;it, on and on up, never looked for, so a clump whose foot went falls
	;whole the step it went, and costs as much as falls; one still held by
	;another asked again, if it is balanced on that
	(defq on (get :on this) recs (get :recs this))
	(while (defq went (pop (get :went this)))
		(bind '(gone got) went)
		(each (lambda (o)
				(when (and (defq by (. on :find o)) (find gone by))
					(defq by (filter (# (/= %0 gone)) by) rec (elem-get recs o))
					(cond
						((nempty? by) (. on :insert o by) (push (get :fresh this) o))
						(:t (wreck-unlink this o)
							(. on :erase o)
							(and rec (find (elem-get rec +rec_state) '(:still :shake)) (wreck-fall this o rec))))))
			got)
		(task-slice)))

(defun wreck-cut (this mass low isle)
	; (wreck-cut this mass low isle) -> mass
	;a mass's storeys from low up made a mass of its own, of an island
	;falling, isle, its things no bodies of the world, what lay on them let
	;fall, (wreck-went); its details the old one's but its own meshes, the
	;storeys shown its and no longer the old one's
	(defq recs (get :recs this) world (get :world this) collide (. world :collide) bodies (get :bodies world)
		masses (get :masses this) details (get :details this) things (Fset 1021) d1 (length masses))
	(bind '(perim floors wcells bcells ni nj d & at) mass)
	(defq n (* ni nj) wa (* low perim) ba (* low n) walls (* perim floors) wn (- walls wa) bn (- (* floors n) ba)
		det (elem-get details d) shown (elem-get det 10) total (length shown) rows (elem-get det 4) fls (elem-get det 22)
		m1 (list perim floors (cat (fill (nums) wa -1) (slice wcells wa walls)) (cat (fill (nums) ba -1) (slice bcells ba (* floors n))) ni nj d1 -1 at)
		det1 (cat (slice det 0 24) (list isle)))
	(elem-set mass 2 (cat (slice wcells 0 wa) (fill (nums) wn -1))) (elem-set mass 3 (cat (slice bcells 0 ba) (fill (nums) bn -1)))
	(each! (lambda (h) (if (/= h -1) (. things :insert h))) (list (third m1)) wa walls)
	(each! (lambda (h) (if (/= h -1) (. things :insert h))) (list (elem-get m1 3)) ba (* floors n))
	(. things :each (lambda (h)
		(defq rec (elem-get recs h))
		(elem-set rec +rec_mass m1)
		(unless (eql (elem-get rec +rec_state) :falling)
			(wreck-went this h)
			(elem-set rec +rec_state :falling)
			(def world :bodied (dec (get :bodied world)))
			(. collide :detach h)
			(elem-set bodies h :nil))))
	(elem-set det1 4 (map (# (if (< (!) low) :t %0)) rows))
	(elem-set det1 7 (map (lambda (&) :nil) (elem-get det 7)))
	(elem-set det1 8 (map (# (> (length %0) 0)) (elem-get det 5)))
	(elem-set det1 10 (cat (fill (nums) wa 0) (slice shown wa walls) (fill (nums) ba 0) (slice shown (+ walls ba) total)))
	(elem-set det1 22 (map (# (if (< (!) low) (floats) %0)) fls))
	;it is near as it falls, and never seen as far off
	(elem-set det1 23 (cat (list :nil :t) (slice (elem-get det 23) 2 4) (list (floats) (floats) :nil)))
	(each! (lambda () (wreck-far-show det (!) :nil)) '() wa walls)
	(each! (lambda () (wreck-far-show det (!) :nil)) '() (+ walls ba) total)
	(elem-set det 8 (map (# (> (length %0) 0)) (elem-get det 5)))
	(elem-set det 10 (cat (slice shown 0 wa) (fill (nums) wn 0) (slice shown walls (+ walls ba)) (fill (nums) (- total walls ba) 0)))
	(each! (lambda () (elem-set rows (!) :t) (elem-set fls (!) (floats))) '() low floors)
	(elem-set (elem-get det 23) 1 :t)
	(push masses m1) (push details det1)
	m1)

(defun wreck-drop (this mass j)
	; (wreck-drop this mass j)
	;storey j of a mass too weak to carry what stands over it, (wreck-weak):
	;it and all over it, and any mass on it, let fall as one, an island:
	;(dy vel front bands under), how far it has fallen and how fast, how
	;high what it falls on is, its storeys, (lo hi mass j), the lowest
	;last, and the island under it, one cut from, (wreck-split), or :nil.
	;Each mass of it one of its own, (wreck-cut), drawn so far down as it
	;has fallen, so however many its things it costs a step next to
	;nothing, (wreck-drops)
	(defq recs (get :recs this) masses (get :masses this) todo (list (list mass j)) bands (list)
		isle (list +double_0 +double_0 +double_0 bands :nil))
	(while (defq next (pop todo))
		(bind '(m low) next)
		(bind '(perim floors wcells & & & d &ignore) m)
		(defq h (if (< low floors) (elem-get wcells (* low perim)) -1))
		;one whole opened first into its storeys
		(and (/= h -1) (= (first (defq rec (elem-get recs h))) 6) (wreck-open this h rec))
		(defq m1 (wreck-cut this m low isle))
		(each! (lambda (box) (if box (push bands (list (second (first box)) (second (second box)) m1 (!)))))
			(list (elem-get (elem-get (get :details this) d) 20)) low floors)
		(each (# (if (eql (elem-get %0 7) d) (push todo (list %0 0)))) masses))
	(when (nempty? bands)
		;the lowest last, the first crushed, where it stands
		(elem-set isle 3 (setq bands (sort bands (lambda ((a &ignore) (b &ignore)) (cond ((> a b) -1) ((< a b) 1) (0))))))
		(elem-set isle 2 (first (last bands)))
		(push (get :isles this) isle))
	(def this :reach (Fmap 101) :rings (Fmap 101)))

(defun wreck-crushed (this isle band &optional blast)
	; (wreck-crushed this isle band [blast])
	;the lowest storey of an island come down to what it fell on: some of
	;it rubble, falling on, spread through it, as many as there is room
	;for among those moving, no more than +isle_rubble, the rest one puff
	;of its dust, and heard; or one burst in the air by a blast, +isle_burst
	;of it thrown out, room or not, (wreck-thin) making it of the lowest
	(bind '(& & m j) band)
	(bind '(perim floors wcells bcells ni nj d1 &ignore) m)
	(bind '(dy vel &ignore) isle)
	(defq recs (get :recs this) world (get :world this) mover (. world :mover) n (* ni nj) things (list) seen (Fset 101) all 0
		det (elem-get (get :details this) d1) add (lambda (h)
			(unless (or (= h -1) (. seen :find h))
				(. seen :insert h) (push things h)
				(setq all (+ all (wreck-parts-in (elem-get recs h)))))))
	(each! add (list wcells) (* j perim) (* (inc j) perim))
	(each! add (list bcells) (* j n) (* (inc j) n))
	(defq share (/ (n2d (if blast (wreck-burst this) (max 0 (min +isle_rubble (- +moving_most (length (get :moving this))))))) (n2d (max 1 all))) due +double_0)
	(each (lambda (h)
			(defq rec (elem-get recs h) c (wreck-parts-in rec) p (. mover :place h))
			(setq due (+ due (* (n2d c) share)))
			(defq give (min c (n2i (+ due (const (n2d 0.001))))))
			(elem-set p 1 (- (second p) dy))
			(cond
				((> give 0)
					(setq due (- due (n2d give)))
					(wreck-unhold this h rec)
					(elem-set (. mover :velocity h) 1 (neg vel))
					(cond
						((>= (first rec) 6) (wreck-tree-break this h rec blast give))
						(:t (. world :shape h (first (elem-get (get :forms world) h)))
							(wreck-wake this h rec (if blast (wreck-kick this (doubles +double_0 (neg vel) +double_0) p blast) (doubles +double_0 (neg vel) +double_0))
								(nums-scale (rnd-way) (rnd-between +double_0 +break_turn))))))
				(:t (wreck-gone this h rec)))
			(task-slice))
		things)
	(elem-set (elem-get det 4) j :nil)
	(when (nempty? things)
		(bind '(a b) (elem-get (elem-get det 20) j))
		(defq mid (nums-scale (nums-add a b) +double_1/2) dims (nums-sub b a))
		(elem-set mid 1 (- (second mid) dy))
		(push (get :dusted this) (list mid (reduce max dims) (doubles +double_0 (* vel +double_-1/2) +double_0) :nil (list dims (quat-unity))))
		(def this :crashes (+ (get :crashes this) +isle_heard) :crash_at (nums-add (get :crash_at this) (nums-scale mid (n2d +isle_heard))))))

(defun wreck-split (this isle k blast)
	; (wreck-split this isle k blast)
	;storey k of an island's, of its bands, burst by a blast as it falls,
	;(wreck-crushed), and the island cut in two there: what is over it an
	;island of its own, slowed, falling on what is under it
	(bind '(dy vel front bands under) isle)
	(defq band (elem-get bands k) over (slice bands 0 k) below (slice bands (inc k) -1) details (get :details this))
	(wreck-crushed this isle band blast)
	(elem-set isle 3 below)
	(when (nempty? over)
		(defq isle1 (list dy (* vel +isle_held) front over isle) done (list))
		;each mass of it, cut if some of it is under the cut, else all of it
		(each (lambda ((& & m &ignore))
				(unless (some (# (eql (first %0) m)) done)
					(defq low (reduce (lambda (a (& & o j)) (if (eql o m) (min a j) a)) over 1000000))
					(push done (list m (cond
						((some (lambda ((& & o &ignore)) (eql o m)) (cat below (list band))) (wreck-cut this m low isle1))
						(:t (elem-set (elem-get details (elem-get m 6)) 24 isle1) m))))))
			over)
		(elem-set isle1 3 (map (lambda ((lo hi m j)) (list lo hi (second (some (# (if (eql (first %0) m) %0)) done)) j)) over))
		;what fell on this falls on that now
		(each (# (if (eql (elem-get %0 4) isle) (elem-set %0 4 isle1))) (get :isles this))
		;and what lies on it rides it, (wreck-clump)
		(defq low (- (first (last over)) +double_1/2))
		(each (# (and (eql (elem-get %0 7) isle) (> (second (first (elem-get %0 6))) low) (elem-set %0 7 isle1))) (get :clumps this))
		(push (get :isles this) isle1)))

(defun wreck-isle-box (this isle band)
	; (wreck-isle-box this isle band) -> (lo hi)
	;where a storey of an island is now
	(bind '(& & m j) band)
	(defq fallen (doubles +double_0 (first isle) +double_0))
	(map (# (nums-sub %0 fallen)) (elem-get (elem-get (elem-get (get :details this) (elem-get m 6)) 20) j)))

(defun wreck-isles-blast (this at)
	; (wreck-isles-blast this at) -> count
	;the islands a blast reaches as they fall, each cut at its storey the
	;nearest, (wreck-split), and what is left of it either side again if
	;the blast is more than a shot's, till it reaches none of them; about
	;how many parts it broke
	(defq broke 0 stack (cat (get :isles this)) most (* (get :blast_reach this) +blast_break))
	(while (defq isle (pop stack))
		(defq best :nil near most)
		(each (lambda (band)
				(bind '(lo hi) (wreck-isle-box this isle band))
				(defq far (vec-length (nums-max (nums-max (nums-sub lo at) (nums-sub at hi)) (const (doubles +double_0 +double_0 +double_0))))
					;of two it is in or as near, the one its middle is nearer
					far (+ far (* (abs (- (second at) (* (+ (second lo) (second hi)) +double_1/2))) (const (n2d 0.01)))))
				(when (< far near) (setq near far best (!))))
			(elem-get isle 3))
		(when best
			(defq n (length (get :isles this)))
			(wreck-split this isle best at)
			(setq broke (+ broke +isle_burst))
			(when (> (get :blast_reach this) +blast_reach)
				(push stack isle)
				(if (> (length (get :isles this)) n) (push stack (last (get :isles this)))))))
	broke)

(defun wreck-isles-aim (this from way far)
	; (wreck-isles-aim this from way far) -> :nil | along
	;how far along a way the first storey of an island falling is
	(defq best :nil)
	(each (lambda (isle)
			(each (lambda (band)
					(bind '(lo hi) (wreck-isle-box this isle band))
					(defq near +double_0 end (if best best far))
					(each (lambda (p w a b)
							(cond
								((< (abs w) (const (/ +double_1 (n2d 1000000)))) (unless (<= a p b) (setq end +double_-1)))
								(:t (defq t0 (/ (- a p) w) t1 (/ (- b p) w))
									(setq near (max near (min t0 t1)) end (min end (max t0 t1))))))
						from way lo hi)
					(if (< near end) (setq best near)))
				(elem-get isle 3)))
		(get :isles this))
	best)

(defun wreck-drops (this dt)
	; (wreck-drops this dt)
	;the islands falling, (wreck-drop), moved on as one each, and each
	;storey of one that has come down to what it fell on crushed there,
	;(wreck-crushed), the lowest first, slowing it a little and the pile
	;it makes meeting the next the higher
	(when (nempty? (get :isles this))
		(def this :isles (filter (lambda (isle)
				(bind '(dy vel front bands under) isle)
				;one cut from another falls on its top, or on its pile
				(if under (setq front (max front (third under)
					(if (nempty? (elem-get under 3)) (- (second (first (elem-get under 3))) (first under)) front))))
				(setq vel (+ vel (* (neg (second +gravity)) dt)) dy (+ dy (* vel dt)))
				(elem-set isle 0 dy) (elem-set isle 1 vel)
				(while (and (nempty? bands) (<= (- (first (last bands)) dy) front))
					(defq band (pop bands))
					(wreck-crushed this isle band)
					(setq vel (* vel +isle_slow) front (+ front (* (- (second band) (first band)) +isle_pile)))
					(elem-set isle 1 vel)
					;one still falling on another's top, its pile goes down with it
					(if (or (not under) (empty? (elem-get under 3))) (elem-set isle 2 front)))
				(nempty? bands))
			(get :isles this)))))

(defun wreck-stands-round (this dt began time)
	; (wreck-stands-round this dt began time)
	;a round of (wreck-stands), till time us from began:
	;each still thing that may be held no longer asked, and woken to fall
	;if it is not: a part standing as built not carried by the rigging,
	;(wreck-carried?), asked only if it stood on or beside cells lost,
	;(wreck-carrying); rubble come to rest, or that lost one of those it
	;lay on or lay on a whole opened, on nothing, (wreck-on?), what holds
	;it kept, (wreck-link), so as that goes it falls unasked,
	;(wreck-islands); each the lowest first, the two by turns, so long a
	;step and no more, the rest the next
	(defq lap (get :lap this) laid (get :laid this) recs (get :recs this) world (get :world this) mover (. world :mover))
	(when (or (nempty? (get :fresh this)) (nempty? (get :lost this)))
		(defq got (Fset 101) old (Fset 101))
		(each (# (. got :insert %0) (. old :insert %0)) lap)
		(each (# (. got :insert %0) (. old :insert %0)) laid)
		(each (# (. got :insert %0)) (get :fresh this))
		(def this :fresh (list))
		;parts standing as built by the rigging, what stood on or beside
		;cells lost, never looked for, (wreck-carrying)
		(defq lost (wreck-lost-rows (get :lost this)))
		(wreck-stale this lost)
		(wreck-carrying this lost got)
		(each (lambda ((mass j)) (wreck-drop this mass j)) (get :weak_now this))
		(def this :weak_now (list))
		(def this :lost (list))
		(defq built (list) loose (list) lowest (lambda (keyed)
			(map (const second) (sort keyed (lambda ((a &) (b &)) (cond ((< a b) -1) ((> a b) 1) (0)))))))
		;those waiting first, so none waits on and on as more come lower
		;down; then of those come, each the lowest first
		(. got :each (lambda (o)
			(unless (. old :find o)
				(push (if (elem-get (elem-get recs o) +rec_mass) built loose) (list (neg (second (. mover :place o))) o)))))
		(def this :lap (setq lap (cat (lowest built) lap)) :laid (setq laid (cat (lowest loose) laid))))
	(defq asked 0)
	(while (and (or (nempty? lap) (nempty? laid)) (or (< asked +stand_least) (< (- (pii-time) began) time)))
		(defq thing (pop (if (or (empty? laid) (and (nempty? lap) (= (% asked 2) 0))) lap laid)) rec (elem-get recs thing))
		(++ asked)
		(when (and rec (find (elem-get rec +rec_state) '(:still :shake)))
			(defq loose (not (elem-get rec +rec_mass)) on (if loose (wreck-on? this thing) (wreck-carried? this thing rec)))
			(cond
				;held, by what kept
				((eql on :t) (if loose (wreck-link this thing (get :on_by this))))
				;a whole hanging in part opened, its parts asked in turn
				((eql on :open)
					(defq mass (elem-get rec +rec_mass) ps (elem-get (elem-get rec +rec_slot) 7))
					(wreck-open this thing rec)
					;those of them not carried, asked the next round
					(defq row (elem-get rec +rec_cell) walls (* (first mass) (second mass)) n (* (elem-get mass 4) (elem-get mass 5))
						ring (wreck-reach this mass row :nil) bays (wreck-reach this mass row :t))
					(each (lambda (p)
							(unless (if (< p walls) (wreck-held? mass row :nil (% p (first mass)) ring) (wreck-held? mass row :t (% (- p walls) n) bays))
								(push (get :fresh this) (wreck-cell-holder mass p))))
						ps))
				;on nothing it falls, and all on it
				((not on) (wreck-fall this thing rec))
				;caught by an edge, tipped so before and come to rest again,
				;not fallen since, (:step): all but balanced it is held, else
				;broken a rung down, a piece a puff of dust, never left to
				;hang nor woken on and on
				((and loose (wreck-tipped? rec))
					(if (< (+ (* (first on) (first on)) (* (second on) (second on))) (const (* +stand_edge +stand_edge)))
						(wreck-link this thing (get :on_by this))
						(unless (wreck-break this thing :nil) (wreck-puff this thing rec))))
				;off balance it tips over the edge of what holds it, the way
				;its middle is off it, once
				(:t (wreck-tipped rec :t)
					(wreck-wake this thing rec (const (doubles +double_0 +double_0 +double_0))
						(nums-scale (doubles (second on) +double_0 (neg (first on))) (/ +stand_tip (sqrt (+ (* (first on) (first on)) (* (second on) (second on))))))))))
		(task-slice)))

(defun wreck-stands (this dt)
	; (wreck-stands this dt)
	;what nothing holds falls, and all on it with it, the same step: what
	;one round, (wreck-stands-round), lets go of the next asks what was on
	;it, round after round till nothing more falls, so a clump whose floor
	;went falls as one, not a layer a step from its foot up, or till the
	;time a step may take is gone, the rest the next. Not in the step of a
	;blast, a frame's work of its own, but the one after, or if others
	;come on its heels after +wave_steps
	(defq began (pii-time) time (max +stand_time (n2i (* dt +stand_rate)))
		left (or (not (get :blasted this)) (>= (get :put_off this) +wave_steps)))
	(def this :blasted :nil :put_off (if left 0 (inc (get :put_off this))))
	(while left
		(wreck-islands this)
		(wreck-stands-round this dt began time)
		(setq left (and (< (- (pii-time) began) time)
			(or (nempty? (get :lap this)) (nempty? (get :laid this)) (nempty? (get :went this))
				(nempty? (get :fresh this)) (nempty? (get :lost this))))))
	(if (= (get :put_off this) 0) (wreck-clumps this)))

(defun wreck-shake (this thing rec)
	; (wreck-shake this thing rec)
	;a still part shaken a while where it is
	(wreck-dirty this rec)
	(elem-set rec +rec_state :shake)
	(push (get :shakes this) (list thing (+ (get :now this) +shake_for))))

(defun wreck-blast-ring (this at reach from to since)
	; (wreck-blast-ring this at reach from to since) -> broke
	;what a blast at a place, reaching so far, does to what is from so far
	;to so far from it, the last of it what is further still: the wholes
	;near it opened, the sections near it broken, further off knocked
	;loose, further again shaken; what has nothing to stand on falls
	;after, (wreck-stands); none of what it moved itself since a time, if
	;it has been going out since then. How many it broke
	(defq world (get :world this) mover (. world :mover) recs (get :recs this) broke 0 ends (>= to reach)
		was (length (get :dusted this)))
	(def this :blast_reach reach :blasted :t)
	(unless since (wreck-room this) (setq was (length (get :dusted this))))
	(wreck-near-open this at (min to reach))
	(setq broke (- (length (get :dusted this)) was))
	(each (lambda ((thing &ignore))
			(when (and (< thing (length recs)) (defq rec (elem-get recs thing)) (nql (elem-get rec +rec_state) :gone)
					(nand (>= (first rec) 6) (eql (elem-get rec +rec_state) :still) (elem-get rec +rec_mass))
					(nand since (eql (elem-get rec +rec_state) :moving) (>= (elem-get rec +rec_moved) since)))
				;how far it is, a whole, a storey or a patch from its box, so
				;one fallen whole is reached where it is hit, not only near
				;its middle, the smaller from its middle
				(defq far (if (>= (first rec) 6) (wreck-box-near this thing rec at) (vec-dist at (. mover :place thing))) d (/ far reach))
				(cond
					;gone over already, or not yet come to
					((< far from))
					((and (not ends) (>= far to)))
					;a tree fallen anywhere the blast reaches, it is so long
					((or (< d +blast_break) (= (first rec) 9))
						(++ broke)
						(unless (wreck-break this thing at)
							(defq kick (wreck-blown this thing rec at))
							(wreck-wake this thing rec kick (wreck-turn (elem-get rec +rec_dims) kick))))
					;rubble at rest, of no building's standing any more, moved
					;only near
					((and (eql (elem-get rec +rec_state) :still) (not (elem-get rec +rec_mass))))
					;a missile's throws one in +pulverise_loose of those it
					;knocks loose, as there is room, the rest dust
					((and (< d +double_1) (wreck-pulverise? this at)
							(or (wreck-loose-dust? (if (>= (elem-get rec +rec_cell) 0) (elem-get rec +rec_cell) thing)) (>= (length (get :moving this)) +moving_most)))
						(++ broke)
						(wreck-puff this thing rec))
					((< d +double_1)
						(defq kick (wreck-blown this thing rec at))
						(wreck-wake this thing rec kick (wreck-turn (elem-get rec +rec_dims) kick)))
					((eql (elem-get rec +rec_state) :still)
						(wreck-shake this thing rec)))))
		(. world :near at to (const (bit-mask +type_part +type_leafy))))
	(when ends
		;the trees it reaches felled, or dust, after, so the pieces of one
		;torn are not blasted again
		(. this :fell at reach :nil at)
		;what is falling as one, cut where it is hit
		(setq broke (+ broke (wreck-isles-blast this at) (wreck-clumps-blast this at))))
	(if (wreck-pulverise? this at) (wreck-puffs-join this was))
	;the walker's breaking of what it walks into is a shot's again
	(def this :blast_reach +blast_reach)
	broke)

(defun wreck-wave (this wave)
	; (wreck-wave this wave) -> :t | :nil
	;a blast going out, (at reach step broke since new), a step further, as far
	;as the square root of its share of them, so it covers as much each, the
	;last as far as it shakes; :nil once it is done, and told, (:waved)
	(bind '(at reach step broke since &ignore) wave)
	(defq out (lambda (n) (if (>= n +wave_steps) (* reach +blast_shake) (* reach (sqrt (/ (n2d n) (const (n2d +wave_steps))))))))
	(setq broke (+ broke (wreck-blast-ring this at reach (out step) (out (++ step)) (if (> step 1) since))))
	(elem-set wave 2 step) (elem-set wave 3 broke)
	(cond
		((< step +wave_steps))
		(:t (push (get :waved this) (list at reach broke)) :nil)))

(defun wreck-tile (this ax az bx bz off)
	; (wreck-tile this ax az bx bz off)
	;a tile of the ground of the world from ax az to bx bz, a box, its top
	;off above the ground and tilted as the ground is at its corners,
	;(:height), so what slides over it rests on the ground as it is
	;drawn, neither in it nor off it
	(defq h00 (. this :height ax az) h10 (. this :height bx az)
		h01 (. this :height ax bz) h11 (. this :height bx bz)
		up (vec-norm (doubles (/ (- (+ h00 h01) (+ h10 h11)) (* +double_2 (- bx ax))) +double_1
			(/ (- (+ h00 h10) (+ h01 h11)) (* +double_2 (- bz az)))))
		top (doubles (* (+ ax bx) +double_1/2) (+ (* (+ h00 h10 h01 h11) +double_1/4) off +ground_up) (* (+ az bz) +double_1/2)))
	(. (get :world this) :fix :ground :ground (nums-sub top (nums-scale up +ground_deep))
		(list :box (+ (* (- bx ax) +double_1/2) +ground_seam) +ground_deep (+ (* (- bz az) +double_1/2) +ground_seam))
		:turn (quat-between (const (doubles +double_0 +double_1 +double_0)) up) :type +type_ground))

(defun wreck-tiles (this xs zs x0 z0 x1 z1 off)
	; (wreck-tiles this xs zs x0 z0 x1 z1 off)
	;the ground of the world from x0 z0 to x1 z1, off above it, in tiles
	;cut at the xs and zs within it, (wreck-tile), each a face of the
	;ground as it is drawn, corner to corner
	(defq cx (filter (# (and (>= %0 x0) (<= %0 x1))) xs) cz (filter (# (and (>= %0 z0) (<= %0 z1))) zs))
	(each (lambda (az bz)
			(each (lambda (ax bx) (wreck-tile this ax az bx bz off)) (slice cx 0 -2) (rest cx)))
		(slice cz 0 -2) (rest cz)))

(defun wreck-fell (this id from way blast)
	; (wreck-fell this id from way blast)
	;tree id felled from a place: its stump left for the app, (:felled),
	;the ground round made, and the rest falling over away from it, along
	;way if given, else from the place, or torn apart if a blast is near,
	;or all dust if a missile's reaches it
	(defq world (get :world this))
	(bind '(parts bodies) (. (get :trees this) :find id))
	;what lay on it asked again what holds it
	(wreck-hand this (- -1 +key_trees id))
	(. world :unfix (cat "tree " (str id)))
	(each (# (. (get :tree_bodies this) :erase %0)) bodies)
	(. (get :trees this) :erase id)
	(push (get :felled this) id)
	(defq specs (wreck-felled-specs this parts) trunk (first specs) mid (third trunk) x (first mid) z (third mid)
		low (- (second mid) (* (second (elem-get trunk 3)) +double_1/2)) lamp (. this :pole? (elem-get trunk 4)))
	(. this :land (- x +tree_land) (- z +tree_land) (+ x +tree_land) (+ z +tree_land))
	(cond
		((wreck-pulverise? this blast)
			(wreck-felled-dust this mid (quat-unity) mid (const (doubles +double_0 +double_0 +double_0)) specs))
		((and blast (< (vec-length (doubles (- x (first from)) (- z (third from)))) (* (get :blast_reach this) +blast_break)))
			;its leaves blown off in green dust
			(each! (lambda ((& & at dims kind))
					(if (. this :leafy? kind)
						(push (get :dusted this) (list at (reduce max dims) (const (doubles +double_0 +double_0 +double_0)) :t :nil))))
				(list specs) 1)
			(wreck-pieces this mid (quat-unity) mid (const (doubles +double_0 +double_0 +double_0)) specs blast))
		;a lamp falling as its post, twice as wide, a tree as the middle of
		;its crown's top clump
		(:t (defq crown (second specs)
				top (if lamp (+ (second mid) (* (second (elem-get trunk 3)) +double_1/2))
					(+ (second (third crown)) (* (second (elem-get crown 3)) +double_1/2)))
				w (* (first (elem-get (if lamp trunk crown) 3)) (if lamp +double_2 +crown_body)) dims (doubles w (- top low) w)
				o (doubles x (* (+ low top) +double_1/2) z) half (nums-scale dims (* +double_1/2 +shrink))
				off (ifn way (doubles (- x (first from)) +double_0 (- z (third from))))
				off (if (> (vec-length off) +double_0) (vec-norm (doubles (first off) +double_0 (third off)))
					(const (doubles +double_1 +double_0 +double_0)))
				thing (. world :add :part o (list :box (first half) (second half) (third half)) :type +type_part
					:spin (cat +still_spin (quat-unity)) :mass (* w w (- top low) +density) :spin_top +tumble_most)
				rec (list 9 (list :felled specs) :nil -1 0 dims (elem-get trunk 4) :new :nil :nil :nil +double_0
					(wreck-celled this (list (list "trunk" (second trunk)) (list "crown" (apply (const cat) (map! (const second) (list specs) 1))))) o))
			(wreck-rec this thing rec)
			(wreck-wake this thing rec (nums-scale off +fell_push)
				(nums-scale (vec-cross-3d (const (doubles +double_0 +double_1 +double_0)) off) +fell_turn)))))

(defun wreck-footing (this ms)
	; (wreck-footing this ms)
	;a building made live, ms its masses: its hash among the live, the
	;ground round it, (:land), what is thrown out past the last of that
	;gone, +lost under, and each mass's plinth that stands on the ground, from
	;the ground to its foot
	(defq world (get :world this) id (elem-get (first ms) 7)
		x0 (reduce min (map (const first) ms)) z0 (reduce min (map (const second) ms))
		x1 (reduce max (map (const third) ms)) z1 (reduce max (map (# (elem-get %0 3)) ms))
		foot (. this :foot x0 z0 x1 z1) top (+ foot +sunk_up))
	(push (get :ids this) id)
	(def this :ground top)
	(defq cx (* (+ x0 x1) +double_1/2) cz (* (+ z0 z1) +double_1/2))
	;the ground it falls on now, the rest of what it may be thrown over a
	;piece a step, (:step)
	(. this :land (- x0 +ground_soon) (- z0 +ground_soon) (+ x1 +ground_soon) (+ z1 +ground_soon))
	(push (get :lands this) (list (- cx +ground_half) (- cz +ground_half) (+ cx +ground_half) (+ cz +ground_half)))
	(each (lambda (m)
			(bind '(mx0 mz0 mx1 mz1 y0 &ignore) m)
			(when (< (- y0 top) +plinth_near)
				(defq dims (doubles (- mx1 mx0) (- y0 foot) (- mz1 mz0))
					mid (doubles (* (+ mx0 mx1) +double_1/2) (* (+ y0 foot) +double_1/2) (* (+ mz0 mz1) +double_1/2)))
				(. world :fix id :plinth mid (list :box (* (first dims) +double_1/2) (* (second dims) +double_1/2) (* (third dims) +double_1/2))
					:type +type_ground)
				(push (get :plinths this) (nums-convert (cat mid (doubles id +double_0 +double_0 +double_0 +double_1)
					dims (doubles (get :kind_plain this) mx0 foot +double_0 +double_0)) (floats)))))
		ms))

(defun wreck-show (this d j)
	; (wreck-show this d j)
	;storey j of mass d drawn as it stands: each section shown if it stands
	;there still, else not, its keys' instances to be made again,
	;(wreck-drawn), and if a bay square of its floor, the storey's floor,
	;(wreck-floor)
	(defq det (elem-get (get :details this) d) mass (elem-get (get :masses this) d) recs (get :recs this)
		shown (elem-get det 10) dirty (elem-get det 8))
	(bind '(& & perim &ignore) det)
	(bind '(& floors cells slabs &ignore) mass)
	(defq walls (* perim floors) secs (elem-get det 15) sl (elem-get det 16))
	(each (lambda (p)
			(defq thing (if (< p walls) (elem-get cells p) (elem-get slabs (- p walls)))
				on (if (and (>= thing 0) (find (elem-get (elem-get recs thing) +rec_state) '(:still :falling))) 1 0))
			(when (/= on (elem-get shown p))
				(elem-set shown p on)
				(wreck-far-show det p (= on 1))
				(defq b (* p +parts_sec) i (elem-get secs (+ b 1)) end (+ i (elem-get secs (+ b 2))))
				(while (< i end)
					(elem-set dirty (elem-get sl i) :t)
					(setq i (+ i 3)))
				(when (>= p walls)
					(elem-set (elem-get det 22) j :nil)
					(elem-set (elem-get det 23) 1 :t))))
		(elem-get (elem-get det 19) j)))

(defun wreck-slab (det p)
	; (wreck-slab det p) -> (key at) | :nil
	;the first piece of the slab of a mass's section of a bay square, its
	;key and where its instance is
	(defq secs (elem-get det 15) lkeys (elem-get det 12) names (elem-get det 13) lplaces (elem-get det 14)
		b (* p +parts_sec) i (elem-get secs (+ b 3)) e (+ i (elem-get secs (+ b 4))) out :nil)
	(while (< i e)
		(defq place (elem-get lplaces i))
		(if (and (>= place +parts_at) (eql (elem-get names (% (elem-get lkeys i) +parts_names)) :slab))
			(setq out (list (dec (/ place +parts_at)) (% place +parts_at)) i e)
			(setq i (inc i))))
	out)

(defun wreck-floor (det mass j)
	; (wreck-floor det mass j) -> floats
	;storey j's floor of a mass as it stands: its bay squares shown, as
	;few boxes as cover their slabs, each as wide along the
	;bays as it may then as deep, the first square's first piece's
	;instance made the size of its box, so one whole is a box where its
	;pieces were each four
	(bind '(& & perim n &ignore) det)
	(bind '(& floors & & ni nj &ignore) mass)
	(defq walls (* perim floors) base (+ walls (* j n)) shown (elem-get det 10)
		slabs (elem-get (elem-get det 23) 3) bufs (elem-get det 5) used (fill (nums) n 0) out (list)
		whole (not (find 0 (slice shown base (+ base n))))
		on? (lambda (c) (and (= (elem-get used c) 0) (= (elem-get shown (+ base c)) 1))))
	(each! (lambda ()
			(when (on? (defq c (!)))
				;whole, it is the one box, nothing to ask of each
				(defq i (% c ni) w 1 h 1 more :t)
				(if whole (setq w ni h nj more :nil))
				(while (and (< (+ i w) ni) (on? (+ c w))) (setq w (inc w)))
				(while more
					(defq r (+ c (* h ni)) x 0)
					(setq more (< (+ (/ c ni) h) nj))
					(while (and more (< x w)) (setq more (on? (+ r x)) x (inc x)))
					(if more (setq h (inc h))))
				(unless whole (each! (lambda () (defq r (+ c (* (!) ni))) (each! (# (elem-set used (+ r (!)) 1)) '() 0 w)) '() 0 h))
				(defq p0 (+ base c) p1 (+ p0 (dec w) (* (dec h) ni)))
				(bind '(s at) (wreck-slab det p0))
				(defq inst (nums-convert (slice (elem-get bufs s) (* at +leaf_inst) (* (inc at) +leaf_inst)) (doubles))
					b0 (* (- p0 walls) 6) b1 (* (- p1 walls) 6)
					lo (slice slabs b0 (+ b0 3)) size (nums-sub (slice slabs (+ b1 3) (+ b1 6)) lo))
				(push out (nums-convert (cat lo (slice inst 3 8) size (slice inst 11 12) lo (doubles +double_0) (slice inst 16 20)) (floats)))))
		'() 0 (if whole 1 n))
	(if (nempty? out) (apply (const cat) out) (floats)))

(defun wreck-morph (this box)
	; (wreck-morph this box) -> double
	;how far the leaves in a box are brought to what they are far off,
	;live.shader's (leaf-morphed), by how far across from the walker it
	;is: 0 till +morph_from of the way to where the buildings round are
	;drawn in full, (:sweep), to 1 at +morph_to
	(bind '(lo hi) box)
	(defq x (get :tidy_x this) z (get :tidy_z this) far (get :tidy_far this)
		dx (max +double_0 (- (first lo) x) (- x (first hi))) dz (max +double_0 (- (third lo) z) (- z (third hi))))
	(max +double_0 (min +double_1 (/ (- (sqrt (+ (* dx dx) (* dz dz))) (* far +morph_from)) (* far (- +morph_to +morph_from))))))

(defun wreck-aim-past (this from way far)
	; (wreck-aim-past this from way far) -> :nil | (thing along)
	;the first part along a way but the small, a piece fallen out of what
	;stands no longer than (:aim_small), flying or at rest, or of a tree's
	;leaves: what stands in its cells is met, and a part fallen as big as
	;that, a section, a whole; each looked past from its far side, at most
	;+aim_past of them; one of no record yet, or none now, met
	(defq world (get :world this) recs (get :recs this) along +double_0 out :nil n 0 small (. this :aim_small))
	(while (and (< n +aim_past) (< along far)
			(defq hit (. world :cast (nums-add from (nums-scale way along)) way (- far along) +double_0 (const (bit-mask +type_part +type_leafy)))))
		(defq thing (first hit) rec (if (< thing (length recs)) (elem-get recs thing)) at (+ along (second hit)))
		(cond
			((or (not rec) (elem-get rec +rec_mass)
					(nor (. this :leafy? (elem-get rec +rec_kind)) (< (reduce max (elem-get rec +rec_dims)) small)))
				(setq out (list (first hit) at) n +aim_past))
			(:t (setq along (+ at (vec-length (elem-get rec +rec_dims))) n (inc n)))))
	out)

(defclass Wreck (render box_files ids &optional vertex shape) :nil
	; (Wreck render box_files ids [vertex shape]) -> wreck
	;the buildings made live, none yet, their parts drawn by the render, if
	;any: their leaves as the library's, of each shape's mesh, (shape key),
	;their instances' meshes with the vertex shader, vertex; a box, a shard
	;or a plinth, of box_files; their meshes numbered from ids, a box's
	;first, never one a wreck before had
	(def this :render render :box_files box_files :mesh ids :vertex vertex :shape (ifn shape (# %0))
		:world (defq world (Physics (doubles +double_0 +double_0 +double_0) +wreck_cell))
		;each thing's record, by its number
		:recs (list)
		;the plinths, and their batch, (inst), its instances a mesh of the
		;render's by its number, or a floats with none, :nil to be made
		;again; the next mesh's number, and those there are, (:unmesh)
		:plinths (list) :standing :nil :old_standing :nil :next (+ ids +wreck_batch) :meshes (Fset 101)
		;the buildings whole, and each body of them, (:whole)
	:wholes (Fmap 101) :whole_bodies (Fmap 101) :whole_tops (Fmap 101)
		;the masses made live, each (perim floors cells slabs ni nj n), n its
		;number, the thing standing in each cell of its walls and floors, and
		;of each its details, (nodes keys perim n rows bufs runs meshes dirty
		;hidden shown boxes lkeys names lplaces secs slots lohi snames srows
		;sboxes box floors (mesh dirty key slabs far far cell)), (:make-tree), nodes made as
		;they are wanted, (wreck-node), srows each storey's sections that
		;have leaves, sboxes the box round them, (wreck-box); the
		;buildings' hashes, the parts blasted to dust, the things that move,
		;shake and the shards, and the loose at rest to be let go of when the
		;walker is far, (:tidy)
		:masses (list) :details (list) :cells (Fmap 31) :dusted (list) :swept (list) :ids (list) :moving (list) :shakes (list) :shards (list) :loose (list)
		;the still things of a lap left to look at for something under them,
		;those standing as built, :lap, and rubble, :laid, the lowest last, how many a step, and whether any has moved or gone
		;since the lap began; how many crashed since asked, and where, (:crashed)
		:lap (list) :laid (list) :went (list) :on (Fmap 1021) :holds (Fmap 1021) :on_by (list) :fresh (list) :lost (list) :reach (Fmap 101) :rings (Fmap 101) :walled (Fmap 31) :blast_reach +blast_reach :weaks (Fmap 31) :turn 0 :tidy_ways (list) :weak_now (list) :isles (list) :lands (list) :blasted :nil :put_off 0 :waves (list) :waved (list) :fallers (list) :clumps (list) :unmeshed (list) :crashes 0 :crash_at (doubles +double_0 +double_0 +double_0)
		;the trees standing, each its instances and bodies, (:plant), each
		;body's tree,
		;and those felled since the app last asked, (:felled)
		:trees (Fmap 101) :tree_bodies (Fmap 101) :felled (list)
		;the kind a plinth, a section and what has none of its own is
		:kind_plain +double_0
		;its effects, all of them, (:effects)
		:shard_most +shard_most :tidy_far +tidy_far :tidy_behind (* +tidy_far +double_1/2) :tidy_near +double_1
			:tidy_most +tidy_most :tidy_at 0
			:tidy_x +double_0 :tidy_z +double_0 :tidy_way (doubles +double_0 +double_-1) :tidy_spread +double_1
		;the clock, the ground's height of the last made live, this frame's
		;batches, (mesh floats part), part :t for a part's mesh, else a box's
		:now +double_0 :ground +double_0 :batches (list)
		;the leaves of what has come to rest, by their shapes' keys, each a
		;list of buffers, (insts mesh dirty), (wreck-tree-rest)
		:rubble (Fmap 31)
		;where the leaves of what moves are placed, by their shapes' keys,
		;each (key floats), (wreck-celled)
		:carried (Fmap 31))
	;what meets kicked apart at where it meets, not at its middle, one
	;that lands on another held up by it
	(each (# (. world :boxes :part %0 +bounce +grind +up_way +up_bias +up_most)) '(:part :ground :plinth :whole :tree))
	(when render
		(. render :mesh ids (wreck-box-mesh) (first box_files))
		(. (get :meshes this) :insert ids))

	;what an app's own class, made over this one, gives. A mass is (x0 z0
	;x1 z1 y0 y1 kind id ...), id its building's number

	(defmethod :height (x z)
		; (. wreck :height x z) -> y
		;how high the ground is at a place
		+double_0)

	(defmethod :steep ()
		; (. wreck :steep) -> slope
		;the steepest it is anywhere, or more, its height is asked again
		;only as a thing has gone so far it may not be near what it was,
		;45 degrees if not given
		+double_1)

	(defmethod :land (x0 z0 x1 z1 &optional most)
		; (. wreck :land x0 z0 x1 z1 [most]) -> :nil | :t
		;the ground from x0 z0 to x1 z1 made in the world where it is not
		;yet, of tiles, (wreck-tiles), none if not given; no more than most
		;pieces of it if said, :t if there may be more to make
		:nil)

	(defmethod :foot (x0 z0 x1 z1)
		; (. wreck :foot x0 z0 x1 z1) -> y
		;how low a building over x0 z0 to x1 z1 reaches, so no side of it is
		;off the ground
		(. this :height x0 z0))

	(defmethod :top (m)
		; (. wreck :top m) -> y
		;how high a mass whole is
		(elem-get m 5))

	(defmethod :leafy? (kind)
		; (. wreck :leafy? kind) -> :t | :nil
		;is a piece of this kind leaves, green dust when blasted, nothing a
		;fire burns on
		:nil)

	(defmethod :aim_small ()
		; (. wreck :aim_small) -> double
		;how long a piece fallen may be and a missile fly past it,
		;(wreck-aim-past), +aim_small, Armour's leaves but not its sections
		+aim_small)

	(defmethod :pole? (kind)
		; (. wreck :pole? kind) -> :t | :nil
		;is what is planted with a trunk of this kind a pole, not a tree
		:nil)

	(defmethod :felled_kind (kind)
		; (. wreck :felled_kind kind) -> kind
		;what a piece of what is planted is once it is down, a lamp's head
		;gone dark
		kind)

	(defmethod :live? (id)
		; (. wreck :live? id) -> :t | :nil
		(if (find id (get :ids this)) :t))

	(defmethod :make-tree (ms tree)
		; (. wreck :make-tree ms tree) -> wreck
		;a building broken into its sub-objects, of its tree of parts,
		;(wreck-tree): each mass whole, a thing asleep where it stands, in
		;all its cells, which a blast opens into storeys and they into
		;sections, (wreck-open). Of each mass its details: its sections, the
		;keys of its leaves' shapes, its perimeter and bays a storey, which
		;storeys to be drawn again, (wreck-show), of each key its instances
		;as they stand and as they are drawn, their mesh and whether to be
		;made again, the instances of leaves none of whose faces are seen,
		;which sections are shown, of each leaf its box, key whole and name,
		;the names, and where its instance is, (wreck-leaves), (wreck-tree)
		(bind '(keys names & masses snames) tree)
		(defq id (elem-get (first ms) 7))
		(wreck-footing this ms)
		(each (lambda (m (bufs hidden secs sl lohi boxes lkeys lplaces (floors perim ni nj square slabs) runs shown srows sboxes far))
				;the mass it stands on, if not the ground, and its floors' bay
				;squares, where the first starts and how big each is, (wreck-carried?)
				(defq n (* ni nj) walls (* perim floors) total (/ (length secs) +parts_sec) d (length (get :masses this))
					mass (list perim floors (fill (nums) walls -1) (fill (nums) (* n floors) -1) ni nj d :nil square)
					rows (list) nodes (list))
				(push (get :masses this) mass)
				(while (< (length bufs) (length keys)) (push bufs (floats)) (push runs (nums)))
				(times floors (push rows :t))
				(times total (push nodes :nil))
				(push (get :details this) (defq det (list nodes keys perim n rows bufs runs
					(map (lambda (&) :nil) bufs) (map (# (> (length %0) 0)) bufs) hidden shown
					boxes lkeys names lplaces secs sl lohi snames)))
				;each storey's sections and their box, and the mass's of theirs
				(defq lo :nil hi :nil)
				(push det srows sboxes)
				(each (lambda (box)
						(when box
							(bind '(a b) box)
							(setq lo (if lo (nums-min lo a) a) hi (if hi (nums-max hi b) b))))
					sboxes)
				;the mass's box, its leaves' as they stand, out as far as a
				;balcony or an awning, (:draws)
				(push det (if lo (list (nums-sub lo +box_pad) (nums-add hi +box_pad))))
				;each storey's floor, :nil to be made, (wreck-floor), and the
				;floors' mesh, made again if dirty, their key, a slab's, and
				;the box of each bay square's slab; itself as it is seen far
				;off, as it was and as it stands, and the square of them it is
				;in, (wreck-cell)
				(push det (map (lambda (&) :nil) srows)
					(list :nil :t (first (wreck-slab det walls)) slabs far (defq now_far (cat far))
						(and lo (nempty? far) (wreck-cell this d (elem-get det 21) now_far))))
				(wreck-whole-stand this det mass -1 id (apply (const cat) srows) 6 (if lo (list lo hi)))
				;all of it drawn as it was sent, none to be looked at, (wreck-show)
				(each (lambda (&) (elem-set rows (!) :t)) rows))
			ms masses)
		;each mass not on the ground on the roof of the one under it most
		(defq all (get :masses this) d0 (- (length all) (length ms)) ground (get :ground this))
		(each (lambda ((x0 z0 x1 z1 y0 &ignore))
				(defq me (+ d0 (!)))
				(unless (< (- y0 ground) +plinth_near)
					(defq best :nil most +double_0)
					(each (lambda ((a0 b0 a1 b1 & y1 &ignore))
							(when (< (abs (- y1 y0)) +carry_near)
								(defq w (* (max +double_0 (- (min x1 a1) (max x0 a0))) (max +double_0 (- (min z1 b1) (max z0 b0)))))
								(if (> w most) (setq most w best (+ d0 (!))))))
						ms)
					(elem-set (elem-get all me) 7 best)))
			ms)
		this)

	(defmethod :whole (id b n ms)
		; (. wreck :whole id b n ms) -> wreck
		;a building whole, one object of the world: its masses' boxes fixed,
		;from a metre under their foot to their top, a shed's ridge,
		;(:top), which another meets and a shot hits,
		;(:aim), its block and place in it, (b n id)
		(defq world (get :world this) bodies (list) group (cat "whole " (str id)))
		(each (lambda (m)
				(bind '(x0 z0 x1 z1 y0 &ignore) m)
				(defq y0 (- y0 +double_1) y1 (. this :top m) body (. world :fix group :whole
						(doubles (* (+ x0 x1) +double_1/2) (* (+ y0 y1) +double_1/2) (* (+ z0 z1) +double_1/2))
						(list :box (* (- x1 x0) +double_1/2) (* (- y1 y0) +double_1/2) (* (- z1 z0) +double_1/2)) :type +type_whole))
				(push bodies body)
				(. (get :whole_bodies this) :insert body (list b n id))
				(. (get :whole_tops this) :insert body y1))
			ms)
		(. (get :wholes this) :insert id bodies)
		this)

	(defmethod :plant (id parts)
		; (. wreck :plant id parts) -> wreck
		;a tree standing, fixed, its instances, its trunk first, each (key at
		;inst): its trunk's box and its crown's, which a shot
		;meets and a blast and the walker fell, (:fell)
		(defq world (get :world this) group (cat "tree " (str id)) lo :nil hi :nil)
		(each! (lambda ((& & inst))
				(defq d (nums-convert inst (doubles)) at (slice d 0 3) dims (slice d 8 11) r (* (reduce max dims) +double_1/2)
					c (nums-add at (quat-vec3-rot (doubles (elem-get d 7) (elem-get d 4) (elem-get d 5) (elem-get d 6)) (nums-scale dims +double_1/2)))
					a (nums-sub c (doubles r r r)) b (nums-add c (doubles r r r)))
				(setq lo (if lo (nums-min lo a) a) hi (if hi (nums-max hi b) b)))
			(list parts) 1)
		(defq trunk (nums-convert (third (first parts)) (doubles)) at (slice trunk 0 3) size (slice trunk 8 11)
			bodies (list (. world :fix group :tree (nums-add at (nums-scale size +double_1/2))
					(list :box (* (first size) +double_1/2) (* (second size) +double_1/2) (* (third size) +double_1/2)) :type +type_tree)
				(. world :fix group :tree (nums-scale (nums-add lo hi) +double_1/2)
					(list :box (* (- (first hi) (first lo)) +crown_hold) (* (- (second hi) (second lo)) +crown_hold)
						(* (- (third hi) (third lo)) +crown_hold)) :type +type_tree)))
		(each (# (. (get :tree_bodies this) :insert %0 id)) bodies)
		(. (get :trees this) :insert id (list parts bodies))
		this)

	(defmethod :posts (at r)
		; (. wreck :posts at r) -> ((x z) ...)
		;where the trunks of the trees and the posts of the street lamps
		;standing about a place are, no further off than r, what is over
		;them, crown or arm, gone under
		(defq ids (list) bodies (get :tree_bodies this) trees (get :trees this) out (list))
		(each (lambda ((body &ignore)) (and (defq id (. bodies :find body)) (not (find id ids)) (push ids id)))
			(. (get :world this) :near at r +type_tree))
		(each (lambda (id)
				(defq trunk (third (first (first (. trees :find id)))))
				(push out (list (+ (n2d (first trunk)) (* (n2d (elem-get trunk 8)) +double_1/2))
					(+ (n2d (third trunk)) (* (n2d (elem-get trunk 10)) +double_1/2)))))
			ids)
		out)

	(defmethod :fell (at r &optional way blast)
		; (. wreck :fell at r [way blast]) -> count
		;the trees a ball at a place meets felled, (wreck-fell), away along
		;way if given, else from the place; how many
		(defq ids (list) bodies (get :tree_bodies this))
		(each (lambda ((body &ignore)) (and (defq id (. bodies :find body)) (not (find id ids)) (push ids id)))
			(. (get :world this) :near at r +type_tree))
		(each (# (wreck-fell this %0 at way blast)) ids)
		(length ids))

	(defmethod :felled ()
		; (. wreck :felled) -> (id ...)
		;the trees felled since this was last asked, for the app to leave
		;their stumps
		(defq out (get :felled this))
		(def this :felled (list))
		out)

	(defmethod :unwhole (id &optional b n)
		; (. wreck :unwhole id [b n]) -> wreck
		;a building whole let go of, far off; or broken into its sub-objects,
		;its block and place in it b and n, what lay on its roof asked again
		;what holds it, (wreck-hand)
		(if b (wreck-hand this (wreck-whole-key b n)))
		(when (defq bodies (. (get :wholes this) :find id))
			(. (get :world this) :unfix (cat "whole " (str id)))
			(each (# (. (get :whole_bodies this) :erase %0) (. (get :whole_tops this) :erase %0)) bodies)
			(. (get :wholes this) :erase id))
		this)

	(defmethod :aim (from way far &optional past no_trees)
		; (. wreck :aim from way far [past no_trees]) -> :nil | (along whole)
		;how far along a way the first of the buildings is, a building whole,
		;(b n id), or :nil for the parts of those broken, their ground or a
		;tree; past the small pieces, flying or at rest, if asked, a
		;missile's, (wreck-aim-past); through the trees and posts standing if
		;asked, a shot in flight that was not aimed at one, whose trunk and
		;crown are boxes round them
		(defq world (get :world this)
			hit (. world :cast from way far +double_0 (logand (if past (const (bit-mask +type_ground +type_tree))
					(const (bit-mask +type_part +type_ground +type_tree +type_leafy)))
				(if no_trees (const (lognot +type_tree)) -1)))
			part (if past (wreck-aim-past this from way far))
			hit (if (and part (or (not hit) (< (second part) (second hit)))) part hit)
			whole (. world :cast from way far +double_0 (const (bit-mask +type_whole))))
		;one falling as one nearer than either
		(defq isle (wreck-isles-aim this from way far))
		(cond
			((and isle (or (not hit) (< isle (second hit))) (or (not whole) (< isle (second whole)))) (list isle :nil))
			((and whole (or (not hit) (< (second whole) (second hit))))
				(list (second whole) (. (get :whole_bodies this) :find (first whole))))
			(hit (list (second hit) :nil))))

	(defmethod :crash (at r)
		; (. wreck :crash at r) -> :nil | :t | (b n id)
		;what standing a ball at a place meets: a building whole, (b n id),
		;else :t for a part still held in its cells; what has fallen or come
		;to rest, rubble, :nil, passed through
		(defq world (get :world this) recs (get :recs this) wholes (get :whole_bodies this) got :nil)
		(each (lambda ((thing &ignore)) (setq got (. wholes :find thing)))
			(. world :near at r (const (bit-mask +type_whole))))
		(unless got
			(each (lambda ((thing &ignore))
					(and (defq rec (elem-get recs thing)) (elem-get rec +rec_mass) (setq got :t)))
				(. world :near at r (const (bit-mask +type_part)))))
		got)

	(defmethod :kindle (at r n)
		; (. wreck :kindle at r n) -> ((at key) ...)
		;what a fire may burn on near a place, rubble, moving or at rest,
		;not of leaves nor too small, at most n, spread through what there
		;is: each where it is and the key to ask by, (:burning)
		(defq recs (get :recs this) mover (. (get :world this) :mover)
			got (filter (lambda ((thing &ignore))
					(and (< thing (length recs)) (defq rec (elem-get recs thing)) (<= 3 (first rec) 5) (not (elem-get rec +rec_mass))
						(find (elem-get rec +rec_state) '(:moving :still :shake)) (not (. this :leafy? (elem-get rec +rec_kind)))
						(> (reduce max (elem-get rec +rec_dims)) +kindle_least)))
				(. (get :world this) :near at r +type_part))
			all (length got) n (min n all))
		(if (= n 0) (list)
			(map! (lambda ()
					(defq thing (first (elem-get got (/ (* (!) all) n))))
					(list (cat (. mover :place thing)) (list thing (elem-get recs thing))))
				'() 0 n)))

	(defmethod :burning (key)
		; (. wreck :burning key) -> :nil | (at rests)
		;where what a fire is on is now, its key (:kindle)'s, and if it is
		;at rest, :nil if it is gone, or falling as one with what it lay on
		(bind '(thing rec) key)
		(and (eql (elem-get (get :recs this) thing) rec) (find (elem-get rec +rec_state) '(:moving :still :shake))
			(list (cat (. (. (get :world this) :mover) :place thing)) (nql (elem-get rec +rec_state) :moving))))

	(defmethod :crush (at r)
		; (. wreck :crush at r) -> count
		;what is underfoot crushed: each part a ball at a place meets that
		;no longer stands in its building, rubble, broken a rung down where
		;it is, a piece to dust, (wreck-break); what stands left to (:crash).
		;How many
		(defq world (get :world this) recs (get :recs this) n 0)
		(each (lambda ((thing &ignore))
				(when (and (< thing (length recs)) (defq rec (elem-get recs thing))
						(nql (elem-get rec +rec_state) :gone) (not (elem-get rec +rec_mass)))
					(wreck-break this thing at)
					(++ n)))
			(. world :near at r (const (bit-mask +type_part +type_leafy))))
		n)

	(defmethod :ready (at far time)
		; (. wreck :ready at far time) -> :t | :nil
		;a shot on its way to a place, its blast to reach +blast_reach or as
		;far as asked, :nil not: the wholes there opened as it will have
		;them, nothing seen of it, till time us are gone, so there is the
		;less to do as it lands; :t if there is more of it to do yet
		(def this :blast_reach (ifn far +blast_reach))
		(wreck-room this)
		(defq more (wreck-near-open this at (get :blast_reach this) time))
		(def this :blast_reach +blast_reach)
		more)

	(defmethod :blast (at &optional far)
		; (. wreck :blast at [far]) -> broke
		;a blast at a place, reaching +blast_reach or as far as asked, all of
		;it at once, (wreck-blast-ring). How many it broke
		(defq reach (ifn far +blast_reach))
		(wreck-blast-ring this at reach +double_0 (* reach +blast_shake) :nil))

	(defmethod :wave (at far)
		; (. wreck :wave at far) -> wreck
		;a blast at a place, reaching so far, that goes out from it as one
		;does, the slower the further: its share of the ground it covers
		;each step, +wave_steps of them, the first now, so what a big one
		;does is no one frame's work. What it broke is told once it is done,
		;(:waved)
		(wreck-wave this (defq wave (list at far 0 0 (get :now this) :t)))
		(push (get :waves this) wave)
		this)

	(defmethod :waved ()
		; (. wreck :waved) -> ((at far broke) ...)
		;the blasts gone out as far as they reach, (:wave), since this was
		;last asked, and how many things each broke
		(defq out (get :waved this))
		(def this :waved (list))
		out)

	(defmethod :step (dt now)
		; (. wreck :step dt now) -> wreck
		;what moves moved on: one landed hard a rung down, one at rest a
		;while asleep where it lies; the shaken still again, the shards
		;flown and gone
		(def this :now now)
		(defq world (get :world this) mover (. world :mover) recs (get :recs this))
		;the blasts still going out, (:wave), but one begun since the last
		;step, this frame's work already
		(if (nempty? (get :waves this))
			(def this :waves (filter (# (if (elem-get %0 5) (progn (elem-set %0 5 :nil) :t) (wreck-wave this %0))) (get :waves this))))
		;a piece of the ground round what was opened of late, (wreck-footing)
		(when (defq land (last (get :lands this)))
			(bind '(x0 z0 x1 z1) land)
			(unless (. this :land x0 z0 x1 z1 1) (pop (get :lands this))))
		(defq moving (get :moving this))
		(when (nempty? moving)
			(. world :step dt)
			;each slowed as it rolls, counted as it crashes, turned over
			;toward lying flat as it slows leaning, and told by: broken,
			;come to rest or going on, in VP, (wreck-move), which stops
			;for what is not its to know
			(defq broke (list) rested (list) going (list) turn (get :turn this) state (nums 0 0 0) crash_at (get :crash_at this)
				nums (cat (doubles dt (* (second +gravity) +roll_air dt)
						(max +double_0 (- +double_1 (* +roll_slow dt))) (max +double_0 (- +double_1 (* +roll_turn dt)))
						(- (get :ground this) +lost) now (get :tidy_x this) (get :tidy_z this)
						(min (get :tidy_far this) (get :tidy_behind this)) (. this :steep))
					(const (doubles +crash_jolt +break_piece +break_section +settle_speed +rest_for +rest_speed +rest_lean +rest_rock
						+flat_near +topple_thick (cos +topple_from) (cos +prop_from) +topple_rate +topple_most +prop_rate +prop_most
						+tidy_section +double_1/2 +double_1 +double_0 +double_0 +double_0))))
			(def this :turn (inc turn))
			(while (/= (defq want (wreck-move (get :places mover) (get :vels mover) (get :spins mover) recs moving
						going rested broke turn crash_at state nums)) +want_none)
				(defq thing (elem-get moving (first state)) rec (elem-get recs thing) p (. mover :place thing) gone :nil)
				(case want
					;the ground's height under it, kept till it has gone so far
					;it may not be what it was, (:steep)
					(+want_high (defq track (elem-get rec +rec_track))
						(elem-set track +track_high (. this :height (first p) (third p)))
						(elem-set track +track_hx (first p)) (elem-set track +track_hz (third p)))
					;far from the walker let go of as it moves, as it would
					;be as it came to rest: out of its view a while, or in it
					;once it has landed, never seen to go in the air; each
					;looked at every +far_every steps
					(+want_look
						(if (setq gone (and (wreck-far? this thing rec)
								(or (not (wreck-seen-since? this p))
									(and (> (- (second (. mover :velocity thing)) (elem-get (elem-get rec +rec_track) +track_vy))
											(elem-get nums +mk_air))
										(wreck-seen? this p)))))
							(progn (elem-set rec +rec_state :still) (wreck-sweep this thing rec))
							(elem-set state +move_stage 1)))
					(:t (wreck-gone this thing rec) (setq gone :t)))
				(when gone
					(elem-set state +move_at (inc (first state)))
					(elem-set state +move_stage 0)))
			(def this :crashes (+ (get :crashes this) (elem-get state +move_crashes)))
			(def this :moving going)
			;more moving than +moving_most, a section puffed as it would
			;break, not made more, (wreck-puff); no more than one whole
			;broken a step once +whole_time us are gone, the rest the next, so
			;those landed do not wait their turn for a minute
			(defq wholes 0 whole_began (pii-time))
			(each (lambda (thing)
					(defq rec (elem-get recs thing))
					(cond
						((and (<= 3 (first rec) 4) (>= (length (get :moving this)) +moving_most))
							(wreck-puff this thing rec))
						((and (>= (first rec) 6) (> (++ wholes) 1) (> (- (pii-time) whole_began) +whole_time))
							(push (get :moving this) thing))
						((wreck-break this thing :nil))
						((push (get :moving this) thing)))
					(task-slice))
				broke)
			(each (lambda (thing)
					(defq rec (elem-get recs thing) small (<= 3 (first rec) 5))
					(cond
						;a leaf or a section at rest far from the walker let go
						;of as it comes to rest, never asleep among the rubble
						((and small (wreck-far? this thing rec))
							(elem-set rec +rec_state :still)
							(wreck-sweep this thing rec))
						(:t (defq spin (elem-get (get :spins mover) thing))
							(elem-set spin 0 +double_0) (elem-set spin 1 +double_0) (elem-set spin 2 +double_0)
							(. world :sleep thing)
							(wreck-still this thing rec :tree)
							;looked at itself, (wreck-stands), as what it came
							;to rest on may be moving yet and go on
							(push (get :fresh this) thing)
							;a leaf or a section at rest, let go of when the
							;walker is far; what is bigger kept, the ruin
							(if small (push (get :loose this) thing))))
					(task-slice))
				rested))
		;what falls as one, (wreck-drop)
		(wreck-drops this dt)
		;and what falls together, (wreck-clump)
		(wreck-clumps-drop this dt)
		;no more moving than +moving_most, (wreck-thin)
		(wreck-thin this)
		;the still standing on nothing woken, (wreck-stands)
		(wreck-stands this dt)
		;the shaken, still again
		(def this :shakes (filter (lambda ((thing until))
				(cond ((> until now))
					(:t (defq rec (elem-get recs thing))
						(if (eql (elem-get rec +rec_state) :shake) (wreck-still this thing rec))
						:nil)))
			(get :shakes this)))
		;the shards, flown till they land, gone after a while
		(defq ground (get :ground this))
		(def this :shards (filter (lambda (shard)
				(defq p (first shard) v (second shard))
				(when (< (- now (elem-get shard 5)) +shard_life)
					(cond
						((> (second p) ground)
							(elem-set v 1 (+ (second v) (* (second +gravity) dt)))
							(elem-set p 0 (+ (first p) (* (first v) dt)))
							(elem-set p 1 (+ (second p) (* (second v) dt)))
							(elem-set p 2 (+ (third p) (* (third v) dt))))
						(:t (elem-set p 1 ground) (elem-set shard 4 +double_0)))
					:t))
			(get :shards this)))
		this)

	(defmethod :effects (shards near most)
		; (. wreck :effects shards near most) -> wreck
		;how much of its effects: the most shards a pane bursts into, how
		;near the debris at rest out of the walker's view is let go of, a
		;share of the furthest, 1 as far, and how many at most at a time,
		;(:tidy); in view always as far, so none is seen to go
		(def this :shard_most shards :tidy_near near :tidy_most most
			:tidy_behind (* (get :tidy_far this) +double_1/2 near))
		this)

	(defmethod :sweep (far)
		; (. wreck :sweep far) -> wreck
		;how far from the walker the debris at rest in its view is let go
		;of, as far as the app draws the buildings round in full, and out
		;of view half as far, nearer as (:effects) says
		(def this :tidy_far far :tidy_behind (* far +double_1/2 (get :tidy_near this)))
		this)

	(defmethod :tidy (x z way spread)
		; (. wreck :tidy x z way spread) -> count
		;the loose at rest let go of, so many at most, as if blasted to
		;nothing, and what lay on them woken: a leaf or a section further
		;than so far from the walker at x z, as (:effects) says, nearer if
		;it is out of its view across, way the doubles x z it faces, spread
		;its view's either side at a distance of 1, (wreck-far?); those that
		;have moved since they came to rest no longer looked at. Only so many looked at a call, the
		;next so many the next, round them all, so the time it takes does
		;not grow with them: one far as it comes to rest is let go of then,
		;(:step), so these are those the walker has left. How many
		(def this :tidy_x x :tidy_z z :tidy_way way :tidy_spread spread)
		;the ways it faced of late, one every +seen_every, (wreck-seen-since?)
		(defq now (get :now this) ways (get :tidy_ways this))
		(if (or (empty? ways) (>= (- now (first (last ways))) +seen_every))
			(def this :tidy_ways (push (filter (# (< (- now (first %0)) +seen_for)) ways) (list now way))))
		(defq recs (get :recs this) gone 0 most (get :tidy_most this) loose (get :loose this)
			n (length loose) at (min (get :tidy_at this) n) end (min n (+ at +tidy_look))
			kept (filter! (lambda (thing)
				(defq rec (elem-get recs thing))
				(cond
					((nql (elem-get rec +rec_state) :still) :nil)
					((>= gone most))
					((wreck-far? this thing rec) (wreck-sweep this thing rec) (++ gone) :nil)
					(:t)))
			loose at end))
		(def this :loose (cat (slice loose 0 at) kept (slice loose end n))
			:tidy_at (if (< end n) (+ at (length kept)) 0))
		gone)

	(defmethod :unmesh ()
		; (. wreck :unmesh) -> wreck
		;every mesh of it there is let go of by the render, its box's too: for
		;a wreck done with, as another takes its place
		(when (defq render (get :render this))
			(. (get :meshes this) :each (lambda (id) (. render :unmesh id)))
			(def this :meshes (Fset 101)))
		this)

	(defmethod :batches ()
		; (. wreck :batches) -> wreck
		;this frame's instances, by their meshes: the plinths', each mass's
		;standing, by its leaves' shapes, and the rubble's, each a mesh of
		;the render's made again only as it changes, so the GPU is given it
		;the once; and what moves, shakes and flies, carried by the draw.
		;Each (mesh inst leaf box drop when), box what it is all in, (lo hi),
		;or :nil for what moves, its box not known, and when, :near what is
		;too small to see in a wide map of the light, :wide what is drawn in
		;that alone, else in all. A mass whose square of the ground is all so
		;far off its leaves are brought to nothing, (wreck-morph), is drawn as
		;the square is, (wreck-cell), as every one is in the wide map
		(defq world (get :world this) mover (. world :mover) recs (get :recs this) out (list) render (get :render this) in_use (get :meshes this)
			shape (get :shape this) vertex (get :vertex this)
			;a mesh of instances, its last let go
			mesh_of (lambda (old got vertex)
				(and old render (num? old) (. render :unmesh old) (. in_use :erase old))
				(cond
					((= (length got) 0) :nil)
					(render (defq id (get :next this))
						(def this :next (inc id))
						(. render :mesh id got vertex)
						(. in_use :insert id)
						id)
					(got))))
		(unless (get :standing this)
			(def this :standing (list (mesh_of (first (get :old_standing this))
				(if (nempty? (get :plinths this)) (apply (const cat) (get :plinths this)) (floats)) (first (get :box_files this)))))
			(def this :old_standing (get :standing this))
			;the box round the plinths, each its middle and its size
			(defq lo :nil hi :nil)
			(each (lambda (f)
					(defq d (nums-convert f (doubles)) m (slice d 0 3) e (nums-scale (slice d 8 11) +double_1/2)
						a (nums-sub m e) b (nums-add m e))
					(setq lo (if lo (nums-min lo a) a) hi (if hi (nums-max hi b) b)))
				(get :plinths this))
			(def this :plinths_box (if lo (list lo hi))))
		(if (first (get :standing this)) (push out (list (get :mesh this) (first (get :standing this)) :nil (get :plinths_box this))))
		;each mass's leaves as they stand, a storey changed shown again,
		;(wreck-drawn), and its floors, (wreck-floor)
		(defq masses (get :masses this))
		(. (get :cells this) :each (lambda (k cell)
			(bind '(fars mesh dirty lo hi &ignore) cell)
			(when dirty
				(elem-set cell 1 (setq mesh (mesh_of mesh (apply (const cat) fars) vertex)))
				(elem-set cell 2 :nil))
			(defq box (list lo hi) off (>= (wreck-morph this box) +double_1))
			(if (= (length cell) 5) (push cell off) (elem-set cell 5 off))
			(push out (list (shape "far") mesh :far box :nil (if off :nil :wide)))))
		(each (lambda (det)
			(unless (eql (defq isle (if (> (length det) 24) (elem-get det 24))) :done)
				(defq d (!) rows (elem-get det 4))
				(each (lambda (got) (unless got (wreck-show this d (!)) (elem-set rows (!) :t))) rows)
				(bind '(& keys & & & & & meshes dirty &ignore) det)
				;an island's, (wreck-drop), as far down as it has fallen
				(defq drop (if isle (first isle) +double_0) box (elem-get det 21) fl (elem-get det 22) fm (elem-get det 23)
					cell (elem-get fm 6) when_at (if cell :near))
				(and isle box (setq box (map (# (nums-sub %0 (doubles +double_0 drop +double_0))) box)))
				(unless (and cell (elem-get cell 5))
				(each (lambda (key)
						(defq k (!))
						(when (elem-get dirty k)
							(elem-set meshes k (mesh_of (elem-get meshes k) (wreck-drawn (elem-get (elem-get det 6) k) (elem-get det 10) (elem-get (elem-get det 5) k)) vertex))
							(elem-set dirty k :nil))
						(if (defq m (elem-get meshes k)) (push out (list (shape key) m :t box drop when_at))))
					keys)
				(when (second fm)
					(each (lambda (f) (unless f (elem-set fl (!) (wreck-floor det (elem-get masses d) (!))))) fl)
					(elem-set fm 0 (mesh_of (first fm) (apply (const cat) fl) vertex))
					(elem-set fm 1 :nil))
				(if (first fm) (push out (list (shape (elem-get keys (third fm))) (first fm) :t box drop when_at))))
				;all of it crushed, never drawn again
				(and isle (empty? (elem-get isle 3)) (elem-set det 24 :done)))
				(task-slice))
			(get :details this))
		;the rubble's, each buffer made again as it changes
		(. (get :rubble this) :each (lambda (key parts)
			(each (lambda (c)
					(when (third c)
						(elem-set c 1 (mesh_of (second c) (first c) vertex))
						(elem-set c 2 :nil))
					(if (second c) (push out (list (shape key) (second c) :t (elem-get c 3) :nil :near))))
				parts)))
		;the clumps', each its own meshes, as far down as it has fallen,
		;(wreck-clump); those of one landed let go of
		(each (# (when render (. render :unmesh %0) (. in_use :erase %0))) (get :unmeshed this))
		(def this :unmeshed (list))
		(each (lambda (clump)
				(bind '(dy & & & & parts (lo hi) &ignore) clump)
				(defq fell (doubles +double_0 dy +double_0) box (list (nums-sub lo fell) (nums-sub hi fell)))
				(each (lambda (part)
						(unless (third part) (elem-set part 2 (mesh_of :nil (second part) vertex)))
						(if (third part) (push out (list (shape (first part)) (third part) :t box dy))))
					parts))
			(get :clumps this))
		;what moves and shakes, its leaves placed as it now is, carried
		(defq order (list) now (get :now this) shaken (list) jolts (doubles)
			carry (lambda (things jolts)
				(defq at 0)
				(while (< (setq at (wreck-carry (get :places mover) (get :spins mover) recs things at order jolts)) (length things))
					;one new among them, its leaves not asked for yet
					(wreck-groups this (elem-get recs (elem-get things at))))))
		(carry (get :moving this) :nil)
		(each (lambda ((thing until))
				(when (eql (elem-get (elem-get recs thing) +rec_state) :shake)
					(defq k (* +shake_most (max +double_0 (/ (- until now) +shake_for))))
					(push shaken thing)
					(push jolts (rnd-between (neg k) k) (rnd-between (neg k) k) (rnd-between (neg k) k))))
			(get :shakes this))
		(carry shaken jolts)
		(each (lambda (cell)
				(push out (list (shape (first cell)) (second cell) :t :nil))
				;the next frame's its own, as big as this one's was
				(elem-set cell 1 (cap (length (second cell)) (floats))))
			order)
		;the shards, boxes
		(defq moving_boxes (list))
		(each (lambda ((p v q axis spin born dims kind off))
				(defq turn (quat-mul (quat-axis-angle axis (* spin (- now born))) q))
				(push moving_boxes (nums-convert (cat p (doubles +double_0 (second turn) (third turn) (elem-get turn 3) (first turn))
					dims (doubles kind) off) (floats))))
			(get :shards this))
		(if (nempty? moving_boxes) (push out (list (get :mesh this) (apply (const cat) moving_boxes) :nil :nil)))
		(def this :batches out)
		this)

	(defmethod :draws (vals pvals pics files box_files &optional seen wide)
		; (. wreck :draws vals pvals pics files box_files [seen wide]) -> draws
		;this frame's batches as draws of the render, (:batches), each its
		;mesh and its instances, a mesh's number or carried, the leaves with
		;the shaders of files, the boxes of box_files; only those whose box
		;(seen lo hi) says is seen, if it is given, and those of no box; the
		;leaves in a box each their morph, (wreck-morph); for a wide map of
		;the light if wide, what is far off as all of it is
		(defq out (list))
		(each (lambda ((mesh inst leaf box &optional drop at))
			(defq vals (if (and drop (> drop +double_0)) (cat vals (list (list 'drop drop))) vals))
				(and (nql at (if wide :near :wide)) (or (not seen) (not box) (seen (first box) (second box)))
					(push out (list (list mesh inst)
						(if (and (eql leaf :t) box (> (defq m (wreck-morph this box)) +double_0)) (cat vals (list (list 'morph m))) vals)
						pvals pics (if leaf files box_files)))))
			(get :batches this))
		out)

	(defmethod :dusted ()
		; (. wreck :dusted) -> ((at size vel leafy box) ...)
		;the parts blasted to dust since this was last asked, where each
		;was, how big, how fast it went, if leaves, green dust, and a
		;whole's box, (dims turn), else :nil
		(defq out (get :dusted this))
		(def this :dusted (list))
		out)

	(defmethod :crashed ()
		; (. wreck :crashed) -> :nil | (count at)
		;the things that met what they fell on or into, a jolt over
		;+crash_jolt, since this was last asked, (:step), how many and the
		;middle of where they met it
		(when (> (defq n (get :crashes this)) 0)
			(defq at (nums-scale (get :crash_at this) (/ +double_1 (n2d n))))
			(def this :crashes 0 :crash_at (doubles +double_0 +double_0 +double_0))
			(list n at)))

	(defmethod :swept ()
		; (. wreck :swept) -> ((x z size) ...)
		;the things at rest swept away since this was last asked, (:tidy),
		;where each lay and how big it was
		(defq out (get :swept this))
		(def this :swept (list))
		out)

	)

;module
(export-symbols '(wreck-tile wreck-tiles))
(export-classes '(Wreck))
(env-pop)
