;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; things let go in a world of voxels, that fall, knock each other about and
; come down its stairs. Each is a shape of parts, lib/nest/shape.inc, moved by
; lib/physics, and what is sent of all of them is a nest, lib/nest/nest.inc,
; that ./lit.shader has a ray go through as it does the world.
;
; The world they fall on is its voxels as boxes, a chunk at a time, made as
; the first thing comes near and let go of when none is, so a world of any
; size costs what is about them. None goes on till what is about it is there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/world.inc")
(import "lib/collections/fmap.inc")
(import "lib/math/random.inc")
(import "lib/math/quaternion.inc")
(import "lib/nest/nest.inc")
(import "lib/nest/shape.inc")
(import "./grid.inc")

;what each is to the physics
(bits +tumble 0
	(bit thing wall))
;what is kept of one: its body, how it spins, the numbers of it that never
;change, its shape and how big, and its number among the shapes
(enums +tumbled 0
	(enum body spin shape tail which))

(defq
	;a chunk, voxels each way, the blocks it is looked at in, how many of
	;those to it and to a cell, and how many cells to it
	+chunk 32 +chunk_block 2 +chunk_blocks (/ +chunk +chunk_block) +chunk_cell_blocks (/ (<< 1 +vox_cell_bits) +chunk_block)
	+chunk_cells (/ +chunk_blocks +chunk_cell_blocks) +chunk_scale (recip (n2d +chunk))
	;a key of a chunk, x y z each in so many bits, that many more for one below 0
	+chunk_bits 8 +chunk_over 64
	;how many are kept that nothing is near, for what comes back, and how many
	;at most are let go of at a time
	+chunk_spare 64 +chunk_go 2
	;how many are let go at once, and the most there are; steps a second, the
	;most of them a frame, and how long a frame may make chunks for
	+tumble_drop 40 +tumble_most 400 +tumble_dt (recip (n2d 120)) +tumble_steps 5 +tumble_make 3000
	;how many frames till their order is worked out again, (nest-order)
	+tumble_order 60
	;how far ahead they are let go, how far to each side, how fast; how fast
	;what falls does, a metre 40 voxels; and how far out of a world is gone
	+tumble_ahead (n2d 44) +tumble_wide 16 +tumble_fast (n2d 50) *tumble_falls* (doubles +double_0 (const (n2d -400)) +double_0) *tumble_floats* (doubles +double_0 +double_0 +double_0)
	+tumble_gone (n2d +vox_side) +tumble_side (n2d +vox_side)
	;what bounces and drags, as lib/wreck has it for what is broken off
	+tumble_bounce (n2d 0.15) +tumble_ball_bounce (n2d 0.45) +tumble_grind (n2d 0.6) +tumble_drag (n2d 0.05) +tumble_lean (n2d 0.7)
	+tumble_spin_top (n2d 12) +tumble_margin (n2d 0.05)
	;the shapes there are: a ball of brass, a block of marble, one of walnut with
	;a ball out of a corner and bored through, two balls run into each other,
	;a hollow one with windows, and a baluster
	*tumble_shapes* (list
		(nest-shape (nest-part +nest_kind_ball +vox_mat_brass '(3 0 0)))
		(nest-shape (nest-part +nest_kind_box +vox_mat_marble '(3 3 3) '(0 0 0) :nil :nil :nil 0.4))
		(nest-shape (nest-part +nest_kind_box +vox_mat_walnut '(3 3 3) '(0 0 0) :nil :nil :nil 0.4)
			(nest-part +nest_kind_ball +vox_mat_brass '(3 0 0) '(3 3 3) +nest_join_cut)
			(nest-part +nest_kind_rod +vox_mat_marble '(1.2 5 0) '(0 0 0) +nest_join_cut))
		(nest-shape (nest-part +nest_kind_ball +vox_mat_lacquer '(2.4 0 0) '(-1.8 0 0))
			(nest-part +nest_kind_ball +vox_mat_marble '(2.4 0 0) '(1.8 0 0) +nest_join_melt 1.5))
		(nest-shape (nest-part +nest_kind_ball +vox_mat_chrome '(3.6 0 0))
			(nest-part +nest_kind_ball +vox_mat_brass '(0 0 0) '(0 0 0) +nest_join_shell 0.4)
			(nest-part +nest_kind_box +vox_mat_brass '(1.6 1.6 9) '(0 0 0) +nest_join_cut)
			(nest-part +nest_kind_box +vox_mat_brass '(9 1.6 1.6) '(0 0 0) +nest_join_cut))
		(nest-shape (nest-part +nest_kind_cone +vox_mat_walnut '(1.6 1.2 0.9) '(0 -4.8 0))
			(nest-part +nest_kind_ellipsoid +vox_mat_walnut '(1.7 2.6 1.7) '(0 -2 0) +nest_join_melt 0.8)
			(nest-part +nest_kind_cone +vox_mat_walnut '(0.9 3.5 0.7) '(0 2 0) +nest_join_melt 0.8)
			(nest-part +nest_kind_ring +vox_mat_brass '(0.9 0.35 0) '(0 1.2 0))
			(nest-part +nest_kind_ball +vox_mat_walnut '(1.5 0 0) '(0 6 0) +nest_join_melt 0.5)))
	;those that roll, a ball to the physics; the rest are the box round them
	*tumble_balls* '(0 4))

(defun chunk-solids (world at)
	; (chunk-solids world (x y z)) -> ((middle half) ...)
	;the boxes that have all that is solid of a chunk, at so many voxels,
	;each as long, as deep and as high as it can be made: runs of blocks along
	;x, those the same next to each other in z one, and those in y
	(bind '(x0 y0 z0) at)
	(enum-bind +vox_part world tree)
	(defq out (list) up (Fmap 11)
		;the cells that have any voxels at all
		some_in (map (lambda (i)
				(/= 0 (logand (>> (vox-int tree (* 2 (vox-cell-index (>> (logand (+ x0 (* (% i +chunk_cells) (<< 1 +vox_cell_bits))) +vox_low) +vox_cell_bits)
					(>> (logand (+ y0 (* (% (/ i +chunk_cells) +chunk_cells) (<< 1 +vox_cell_bits))) +vox_low) +vox_cell_bits)
					(>> (logand (+ z0 (* (/ i (* +chunk_cells +chunk_cells)) (<< 1 +vox_cell_bits))) +vox_low) +vox_cell_bits)))) +vox_blocks_at) +vox_byte)))
			(map (lambda (_) (!)) (str-alloc (* +chunk_cells +chunk_cells +chunk_cells)))))
	(when (some (const identity) some_in)
		(times +chunk_blocks
			(defq y (!) along (Fmap 11) rects (list))
			(times +chunk_blocks
				(defq z (!) from :nil runs (list) row (+ (* (/ y +chunk_cell_blocks) +chunk_cells) (* (/ z +chunk_cell_blocks) +chunk_cells +chunk_cells)))
				(times (inc +chunk_blocks)
					(defq x (!) solid (and (< x +chunk_blocks) (elem-get some_in (+ row (/ x +chunk_cell_blocks)))
						(vox-solid? world (+ x0 (* x +chunk_block)) (+ y0 (* y +chunk_block)) (+ z0 (* z +chunk_block)))))
					(cond
						((and solid (not from)) (setq from x))
						((and from (not solid)) (push runs (list from x)) (setq from :nil))))
				(each (lambda (run)
						(defq key (str run) had (. along :find key))
						(cond
							((and had (= (last had) z)) (elem-set had 3 (inc z)))
							(:t (. along :insert key (setq had (cat run (list z (inc z))))) (push rects had))))
					runs))
			(each (lambda (rect)
					(defq key (str rect) had (. up :find key))
					(cond
						((and had (= (second had) y)) (elem-set had 1 (inc y)))
						(:t (. up :insert key (setq had (list y (inc y) rect))) (push out had))))
				rects)))
	(map (lambda ((ya yb (xa xb za zb)))
			(defq half (nums-scale (doubles (n2d (- xb xa)) (n2d (- yb ya)) (n2d (- zb za))) (const (n2d (/ (n2f +chunk_block) (n2f 2))))))
			(list (nums-add (doubles (n2d (+ x0 (* xa +chunk_block))) (n2d (+ y0 (* ya +chunk_block))) (n2d (+ z0 (* za +chunk_block)))) half) half))
		out))

(defun chunk-key (cx cy cz)
	; (chunk-key num num num) -> num
	(+ cx +chunk_over (<< (+ cy +chunk_over) +chunk_bits) (<< (+ cz +chunk_over) (* 2 +chunk_bits))))

(defun tumble-some (n)
	; (tumble-some num) -> double
	;up to so far either way
	(rnd-between (n2d (neg n)) (n2d n)))

(defun tumble-flat (vecs)
	; (tumble-flat (doubles ...)) -> doubles
	(apply (const cat) (cat (list (doubles)) vecs)))

(defclass Tumble () :nil
	; (Tumble) -> tumble
	;nothing let go yet, in no world
	(def this :world :nil :physics :nil :things (list) :made (Fmap 101) :first (list) :later (list) :chunks (list) :keys (nums)
		:left +double_0 :rounds (doubles) :rows :nil :order 0 :gen 0 :shapes_at (list) :shapes :nil :sent :nil)
	(defq all (floats))
	(each (# (push (get :shapes_at this) (length all)) (setq all (cat all %0))) *tumble_shapes*)
	(def this :flat_shapes all :shapes (buf (* (length all) +int_size))
		;as much as the most there may be need, two of them by turns, so the
		;one a frame still being drawn reads is not written
		:sent (map (lambda (_) (buf (* (+ +nest_head_size (* (dec (* 2 +tumble_most)) +nest_size) (* +tumble_most +nest_thing_size)) +int_size))) '(0 1)))
	(unless (every (const identity) (push (cat (get :sent this)) (get :shapes this))) (throw "Voxel, no shared memory for its things !" (length all)))
	(buf-set (get :shapes this) 0 (* (length all) +int_size) all)
	(. this :send (doubles +double_0 +double_0 +double_0))

	(defmethod :world (world rounds falls)
		; (. tumble :world world (:t | :nil ...) :t | :nil) -> tumble
		;another world, which ways it goes round, x y z, and do things fall
		;in it: all of the last are gone
		(defq wrap (apply (const doubles) (map (# (if %0 +tumble_side +double_0)) rounds)) physics (Physics wrap (const (n2d (/ +chunk 2)))))
		(.-> physics (:boxes :thing :thing +tumble_bounce +tumble_grind +tumble_lean +double_3 +double_1)
			(:boxes :thing :wall +tumble_bounce +tumble_grind +tumble_lean +double_3 +double_1)
			(:ground :bounce +tumble_ball_bounce :grind +tumble_grind))
		(def this :world world :physics physics :rounds wrap :falls (if falls *tumble_falls* *tumble_floats*)
			:things (list) :made (Fmap 101) :first (list) :later (list) :chunks (list) :keys (nums) :left +double_0)
		(. this :send (doubles +double_0 +double_0 +double_0)))

	(defmethod :count () (length (get :things this)))

	(defmethod :drop (eye forward right up)
		; (. tumble :drop eye forward right up) -> tumble
		;some more let go ahead of the eye, on their way, the first there
		;were gone if that is too many
		(defq things (get :things this) physics (get :physics this) world (get :world this) at (nums-add eye (nums-scale forward +tumble_ahead)))
		(when world
			(defq over (max 0 (- (+ (length things) +tumble_drop) +tumble_most)))
			(each! (# (. physics :remove (first %0))) (list things) 0 over)
			(def this :things (setq things (slice things over -1)))
			(times +tumble_drop
				(defq which (% (+ (!) (random 2)) (length *tumble_shapes*)) shape (elem-get *tumble_shapes* which) ball (find which *tumble_balls*)
					place (reduce (# (nums-add %0 (nums-scale %1 (tumble-some +tumble_wide)))) (list forward right up) at)
					spin (cat (doubles (tumble-some 3) (tumble-some 3) (tumble-some 3)) (quat-unit (doubles (tumble-some 1) (tumble-some 1) (tumble-some 1) +double_1))))
				(bind '(x y z) (second (nest-shape-box shape)))
				;none in a wall, that is of the world and not round it the ways it ends
				(unless (and (every (# (or (> %1 +double_0) (and (<= +double_0 %0) (< %0 +tumble_side)))) place (get :rounds this))
						(apply (const vox-solid?) (cat (list world) (map (const n2i) (map (const floor) place)))))
					(push things (list
						(. physics :add (if ball :ball :thing) place (if ball (list :sphere x) (list :box x y z)) :type +tumble_thing :mask -1
							:vel (nums-scale forward +tumble_fast) :spin spin :mass (* x y z) :accel (get :falls this) :bounce (if ball +tumble_ball_bounce +tumble_bounce)
							:grind +tumble_grind :drag +tumble_drag :gyre (* (nums-dot (const (doubles +double_1 +double_1 +double_1)) (doubles (* x x) (* y y) (* z z))) +double_1/5)
							:spin_top +tumble_spin_top)
						spin (doubles (n2d (elem-get (get :shapes_at this) which))) (doubles +double_1 (n2d which) +double_0 +double_0) which))))
			(def this :keys (nums) :order 0))
		this)

	(defmethod :places ()
		; (. tumble :places) -> (doubles ...)
		;where each is, the physics' own
		(defq places (get :places (. (get :physics this) :mover)))
		(map (# (elem-get places (first %0))) (get :things this)))

	(defmethod :about (flat)
		; (. tumble :about flat)
		;the chunks about each thing that has come to others, that it can not go on
		;without, and those below them, that it will want
		(defq keys (nums-convert (nums-scale flat +chunk_scale) (nums)) was (get :keys this))
		(unless (eql keys was)
			(def this :keys keys)
			;of each that is wanted, is it only asked for, for :later or for :first,
			;or is it :there
			(defq made (get :made this) seen (Fmap 11) wanted (Fmap 101) wants 0 rounds (map (# (> %0 +double_0)) (get :rounds this)))
			(each (lambda (key)
					(unless (. seen :find key)
						(. seen :insert key :t)
						(each (lambda (off)
								(defq c (map (lambda (k o r) (if r (logand (+ k o) (const (dec (/ +vox_side +chunk)))) (+ k o))) key off rounds) id (apply (const chunk-key) c))
								(unless (. wanted :find id) (. wanted :insert id :t) (++ wants))
								(defq state (. made :find id) when_for (if (< (second off) -1) :later :first))
								;one that could wait may be one that can not by now
								(when (or (not state) (and (eql state :later) (eql when_for :first)))
									(. made :insert id when_for)
									(push (get when_for this) c)))
							'((0 0 0) (-1 0 0) (1 0 0) (0 -1 0) (0 1 0) (0 0 -1) (0 0 1) (-1 -1 0) (1 -1 0) (0 -1 -1) (0 -1 1) (0 -2 0) (0 -3 0)))))
				(partition keys 3))
			(. this :spare wanted wants))
		this)

	(defmethod :spare (wanted wants)
		; (. tumble :spare wanted wants)
		;the oldest of the chunks that none is near let go of, if there are many
		(defq chunks (get :chunks this) gone (list))
		(when (> (length chunks) (+ wants +chunk_spare))
			(some (# (unless (. wanted :find %0) (push gone %0) (>= (length gone) +chunk_go))) chunks)
			(each (# (. (get :physics this) :unfix %0) (. (get :made this) :erase %0)) gone)
			(def this :chunks (filter (# (not (find %0 gone))) chunks))))

	(defmethod :chunk (c)
		; (. tumble :chunk (cx cy cz))
		;one made, its walls what they fall on, none out of a world, unless it
		;is there, asked for both ways
		(defq id (apply (const chunk-key) c) was (. (get :made this) :find id))
		(. (get :made this) :insert id :there)
		(when (and (nql was :there) (every (# (<= 0 %0 (const (dec (/ +vox_side +chunk))))) c))
			(push (get :chunks this) id)
			(each (lambda ((middle half))
					(. (get :physics this) :fix id :wall middle (cat '(:box) (map (const identity) half)) :type +tumble_wall :mask +tumble_thing))
				(chunk-solids (get :world this) (map (# (* %0 +chunk)) c)))))

	(defmethod :step (dt)
		; (. tumble :step dt) -> tumble
		;all on by dt, a double, once what is about them is there
		(when (nempty? (get :things this))
			(defq began (pii-time) first_of (get :first this) later (get :later this) physics (get :physics this))
			(. this :about (tumble-flat (. this :places)))
			(while (and (defq c (ifn (pop first_of) (pop later)))
				(progn (. this :chunk c) (< (- (pii-time) began) +tumble_make))))
			(when (empty? first_of)
				(defq left (+ (get :left this) dt) n (min +tumble_steps (n2i (/ left +tumble_dt))))
				(times n (. physics :step +tumble_dt))
				(def this :left (if (= n +tumble_steps) +double_0 (- left (* (n2d n) +tumble_dt))))
				(. this :lost)))
		this)

	(defmethod :lost ()
		; (. tumble :lost)
		;those a long way out of a world that ends gone
		(defq gone (filter (const identity) (map (# (if (some (# (nand (< (neg +tumble_gone) %0) (< %0 (const (* +double_2 +tumble_gone))))) %0) (!))) (. this :places))))
		(when (nempty? gone)
			(each (# (. (get :physics this) :remove (first (elem-get (get :things this) %0)))) gone)
			(def this :things (filter (lambda (_) (not (find (!) gone))) (get :things this)) :order 0 :keys (nums))))

	(defmethod :send (eye &optional cut)
		; (. tumble :send eye [cut]) -> tumble
		;the nest of them all as they are now put where the GPU reads it, that no
		;frame may be reading, each the nearest to the eye it is, a world that
		;goes round having it many times, but where it is in the cube if that is
		;cut out of its world and looked at from outside
		(defq things (get :things this) n (length things) rows :nil)
		(cond
			((= n 0) (setq rows (nest-sent (nest-rows '()) (doubles))))
			(:t (defq places (. this :places) rounds (get :rounds this))
				(and (not cut) (some (# (> %0 +double_0)) rounds)
					(setq places (map (lambda (at)
							(if (some (lambda (a e r) (and (> r +double_0) (> (abs (- a e)) (const (/ +tumble_side +double_2))))) at eye rounds)
								(apply (const doubles) (map (lambda (a e r) (if (> r +double_0) (- a (* r (floor (+ (/ (- a e) r) +double_1/2)))) a)) at eye rounds)) at))
						places)))
				(defq parts (list) boxes (get :boxes this))
				(each (lambda ((& spin shape tail &ignore) place) (push parts place shape (slice spin +whirl_turn_first +whirl_size) tail)) things places)
				(defq flat (tumble-flat parts))
				(unless (and boxes (= (length boxes) (* n +nest_box_size)))
					(def this :boxes (setq boxes (nums-convert (tumble-flat (map (lambda (_) (const (doubles +double_0 +double_0 +double_0 +double_0 +double_0 +double_0))) things)) (floats))) :order 0))
				(nest-boxes flat (get :flat_shapes this) +tumble_margin boxes)
				(if (= (get :order this) 0) (def this :rows (nest-rows (nest-order boxes)) :order +tumble_order))
				(def this :order (dec (get :order this)))
				(setq rows (nest-sent (nest-fit (get :rows this) boxes) flat))))
		(def this :gen (inc (get :gen this)))
		(buf-set (first (second (. this :reads))) 0 (* (length rows) +int_size) rows)
		this)

	(defmethod :reads ()
		; (. tumble :reads) -> ((buf gen) ...)
		;what a frame reads of them, their shapes and the nest
		(list (list (get :shapes this) 1) (list (elem-get (get :sent this) (logand (get :gen this) 1)) (get :gen this)))))
