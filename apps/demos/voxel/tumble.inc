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
(import "./glass.inc")

;what each is to the physics: what is let go, after what lib/wreck has, a pane's
;pieces parts to it, and what is fixed its ground
(bits +tumble +type_size
	(bit thing))
;what is kept of one: its body, none for one that is only seen; how it spins,
;the numbers of it that never change, its shape and how big; its number among
;the shapes, where it is, half the box round it, how big round one that rolls
;is, else 0; is it the scene's own, that is never let go of for another; and
;how many frames it has been at rest, or +tumble_held for one that is carried,
;+tumble_pane for a pane, +tumble_piece for a piece of one, +tumble_broken gone,
;and where it was when it last came to that; and how many it has fallen as fast
;as it can; and where it was last seen, :nil the nearest to the eye it is
(enums +tumbled 0
	(enum body spin shape tail which at half round own quiet was fell seen))

(defq
	;the ground, and what moves
	+tumble_wall +type_ground +tumble_loose (bit-mask +tumble_thing +type_part)
	;a chunk, voxels each way, the blocks what is solid is kept by, and how many
	;of those to it; and the runs of each row of bits that has been met
	+chunk 32 +chunk_block +vox_solid +chunk_blocks (/ +chunk +chunk_block) +chunk_scale (recip (n2d +chunk)) *row_runs* (Fmap 101)
	;a key of a chunk, x y z each in so many bits, that many more for one below 0
	+chunk_bits 8 +chunk_over 64
	;how many are kept that nothing is near, for what comes back, and how many
	;at most are let go of at a time
	+chunk_spare 64 +chunk_go 2
	;the most there are of those thrown, and of all; steps a second, the
	;most of them a frame
	+thrown_most 400 +tumble_room 1280 +tumble_dt (recip (n2d 120)) +tumble_steps 5
	;how far about a thing what it may touch is, voxels
	+tumble_about +double_8
	;how many frames with any on the move till their order is worked out again, (nest-order)
	+tumble_order 60
	;how fast what falls does, a metre 40 voxels; how much heavier one thrown is;
	;and how far out of a world is gone
	+tumble_fall (n2d 400) *tumble_falls* (doubles +double_0 (neg +tumble_fall) +double_0) *tumble_floats* (doubles +double_0 +double_0 +double_0)
	;the quickest anything goes, as the air would have it, and when it is falling
	;so, and how many frames of that is round a world twice, with nothing in it to
	;land on
	+tumble_top (n2d 500) +tumble_plunge (n2d 400) +tumble_fell 260
	+tumble_shot +double_6 +tumble_gone (n2d +vox_side) +tumble_side (n2d +vox_side)
	;what bounces and drags, as lib/wreck has it for what is broken off
	+tumble_bounce (n2d 0.15) +tumble_ball_bounce (n2d 0.45) +tumble_grind (n2d 0.6) +tumble_slick (n2d 0.1) +tumble_drag (n2d 0.05) +tumble_lean (n2d 0.7)
	;the share a second of what it is owed to be put out of what it is in that one is moved
	+tumble_rate (n2d 60)
	+tumble_spin_top (n2d 12) +tumble_margin (n2d 0.05)
	;how much of its way one that rolls loses to the floor, a step
	+tumble_roll (n2d 0.008)
	;how little of its way one at rest goes, and how fast it may turn, for how many
	;frames till it sleeps, or for how many if all by it are still too: in a heap they tremble, and go nowhere. How fast
	;one goes, or turns, that wakes another, and how near, and after how many
	;frames of going nowhere it is only shaking, and wakes none
	+tumble_stays (n2d 0.7) +tumble_turns +double_6 +tumble_quiet 90 +tumble_sleepy 40 +tumble_held -1 +tumble_pane -2 +tumble_piece -3 +tumble_broken -4 +tumble_wakes +double_6 +tumble_shakes 12 +tumble_wakes_turn (n2d 1.2) +tumble_near (n2d 0.5)
	;how deep in the ground the lowest of one may be, and how far it is put up a frame
	+tumble_sunk (n2d 0.4) +tumble_lifts +double_1)

(defun row-runs (row)
	; (row-runs num) -> ((from to) ...)
	;the runs of a row's bits that are set
	(defq out (list) from :nil)
	(times (inc +chunk_blocks)
		(cond
			((/= (logand (>> row (!)) 1) 0) (unless from (setq from (!))))
			(from (push out (list from (!))) (setq from :nil))))
	out)

(defun chunk-rows (world at)
	; (chunk-rows world (x y z)) -> nums
	;what is solid of a chunk, a row of its blocks along x the bits of each, by z, then y
	(bind '(x y z) (map (# (/ %0 +chunk_block)) at))
	(defq solids (elem-get world +vox_part_solids) from (+ (/ x +vox_int_bits) (* +vox_solid_wide (+ y (* z +vox_solids)))) at_bit (% x +vox_int_bits) out (nums))
	(times +chunk_blocks
		(defq up (+ from (* (!) +vox_solid_wide)))
		(times +chunk_blocks (push out (logand (>> (vox-int solids (+ up (* (!) (const (* +vox_solid_wide +vox_solids))))) at_bit) (const (dec (<< 1 +chunk_blocks)))))))
	out)

(defun chunk-solids (world at)
	; (chunk-solids world (x y z)) -> ((middle half) ...)
	;the boxes that have all that is solid of a chunk, at so many voxels,
	;each as long, as deep and as high as it can be made: runs of blocks along
	;x, those the same next to each other in z one, and those in y
	(bind '(x0 y0 z0) at)
	(defq out (list) rows (chunk-rows world at) was :nil tops (list))
	(when (some (# (/= %0 0)) rows)
		(each (lambda (layer)
				(defq y (!))
				(cond
					;the same as what it is on, all of that is so much higher
					((and was (every (const =) was layer)) (each (# (elem-set %0 1 (inc y))) tops))
					(:t (defq along (Fmap 11) rects (list) under tops)
						(setq tops (list))
						(each (lambda (row)
								(defq z (!))
								(if (/= row 0) (each (lambda (run)
										(defq key (+ (first run) (* (second run) +vox_int_bits)) had (. along :find key))
										(cond
											((and had (= (last had) z)) (elem-set had 3 (inc z)))
											(:t (. along :insert key (setq had (cat run (list z (inc z))))) (push rects had))))
									(. *row_runs* :memoize row (# (row-runs row))))))
							layer)
						(each (lambda (rect)
								(defq had (some (# (if (every (const =) (last %0) rect) %0)) under))
								(if had (elem-set had 1 (inc y)) (push out (setq had (list y (inc y) rect))))
								(push tops had))
							rects)))
				(setq was layer))
			(partition rows +chunk_blocks)))
	(map (lambda ((ya yb (xa xb za zb)))
			(defq half (nums-scale (doubles (n2d (- xb xa)) (n2d (- yb ya)) (n2d (- zb za))) (const (n2d (/ (n2f +chunk_block) (n2f 2))))))
			(list (nums-add (doubles (n2d (+ x0 (* xa +chunk_block))) (n2d (+ y0 (* ya +chunk_block))) (n2d (+ z0 (* za +chunk_block)))) half) half))
		out))

(defun chunks-at (places)
	; (chunks-at doubles) -> nums
	;which chunk each place, three numbers, is in
	(reduce (# (push %0 (n2i (floor (* %1 +chunk_scale))))) places (nums)))

(defun tumble-far? (at)
	; (tumble-far? at) -> :t | :nil
	;is a place so far out of the cube that nothing is kept there
	(some (# (nand (< (neg +tumble_gone) %0) (< %0 (const (* +double_2 +tumble_gone))))) at))

(defun chunk-key (cx cy cz)
	; (chunk-key num num num) -> num
	(+ cx +chunk_over (<< (+ cy +chunk_over) +chunk_bits) (<< (+ cz +chunk_over) (* 2 +chunk_bits))))

(defun tumble-flat (vecs)
	; (tumble-flat (doubles ...)) -> doubles
	(apply (const cat) (cat (list (doubles)) vecs)))

(defclass Tumble (kinds) :nil
	; (Tumble ((shape kind) ...)) -> tumble
	;nothing let go yet, in no world, of the shapes an app has, (nest-shape), and what
	;each is to the physics: a :ball, that rolls, or a :thing, the box round it, or
	;a :tile, one that slides on others of its kind
	(def this :world :nil :physics :nil :things (list) :made (Fmap 101) :chunks (list) :keys (list)
		:rounds (doubles) :eye (doubles +double_0 +double_0 +double_0) :rows :nil :order 0 :stirred :nil :gen 0 :glass :nil :kinds kinds :shapes_at (list) :shapes :nil :sent :nil)
	(defq all (floats))
	(each (# (push (get :shapes_at this) (length all)) (setq all (cat all (first %0)))) (get :kinds this))
	(def this :flat_shapes all :shapes (buf (* (length all) +int_size))
		;as much as the most there may be need, two of them by turns, so the
		;one a frame still being drawn reads is not written
		:sent (map (lambda (_) (buf (* (+ +nest_head_size (* (dec (* 2 +tumble_room)) +nest_size) (* +tumble_room +nest_thing_size)) +int_size))) '(0 1)))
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
			(:boxes :tile :tile +tumble_bounce +tumble_slick +tumble_lean +double_3 +double_1)
			(:boxes :tile :thing +tumble_bounce +tumble_grind +tumble_lean +double_3 +double_1)
			(:boxes :tile :wall +tumble_bounce +tumble_grind +tumble_lean +double_3 +double_1)
			(:boxes :part :part +tumble_bounce +tumble_grind +tumble_lean +double_3 +double_1)
			(:boxes :part :thing +tumble_bounce +tumble_grind +tumble_lean +double_3 +double_1)
			(:boxes :part :tile +tumble_bounce +tumble_grind +tumble_lean +double_3 +double_1)
			(:boxes :part :wall +tumble_bounce +tumble_grind +tumble_lean +double_3 +double_1)
			(:ground :bounce +tumble_ball_bounce :grind +double_0))
		(def this :world world :physics physics :rounds wrap :falls (if falls *tumble_falls* *tumble_floats*)
			:things (list) :made (Fmap 101) :chunks (list) :keys (list) :glass :nil)
		(. this :send (doubles +double_0 +double_0 +double_0)))

	(defmethod :count () (length (get :things this)))

	(defmethod :put (which at &optional turn vel own)
		; (. tumble :put which at [turn vel own]) -> thing
		;one more, of a shape, at a place, held, turned so and on its way; the
		;scene's own if said, there till its world goes
		(bind '(shape kind) (elem-get (get :kinds this) which))
		(defq physics (get :physics this) ball (eql kind :ball) half (second (nest-shape-box shape)) spin (cat (doubles +double_0 +double_0 +double_0) (ifn turn (quat-unity)))
			thing (list :nil spin (doubles (n2d (elem-get (get :shapes_at this) which))) (doubles +double_1 (n2d which) +double_0 +double_0) which at half
				(if ball (first half) +double_0) own 0 (cat at) 0 :nil))
		(bind '(x y z) half)
		(elem-set thing +tumbled_body (. physics :add kind at (if ball (list :sphere x) (list :box x y z)) :type +tumble_thing :mask -1
			:vel (ifn vel (doubles +double_0 +double_0 +double_0)) :spin spin :mass (* x y z) :accel (get :falls this) :bounce (if ball +tumble_ball_bounce +tumble_bounce)
			:grind (if ball +tumble_roll +tumble_grind) :drag +tumble_drag :gyre (sqrt (* (nums-dot half half) (if ball (const (n2d (/ (n2f 2) (n2f 15)))) (const (n2d (/ (n2f 2) (n2f 9))))))) :spin_top +tumble_spin_top :top +tumble_top :rate +tumble_rate :info thing))
		(. this :among thing))

	(defmethod :glaze (kit from)
		; (. tumble :glaze kit from) -> d
		;panes of a kit, (glass-kit), its shapes from that one on, may be put
		(unless (get :glass this)
			(def this :glass (. (Glass (get :physics this) (get :falls this)) :lies_on +tumble_thing)))
		(. (get :glass this) :kit kit from))

	(defmethod :pane (d which at turn id)
		; (. tumble :pane d which at turn id) -> thing
		;a pane of a kit, (:glaze), whose shape is that, at a place, held, turned so,
		;and the number its pieces are known by
		(. this :bodied (. (get :glass this) :loose d at turn id) which +tumble_pane))

	(defmethod :bodied (body which quiet)
		; (. tumble :bodied body which quiet) -> thing
		;one the glass has the body of, the scene's own
		(defq mover (. (get :physics this) :mover) at (. mover :place body) thing (list body (elem-get (get :spins mover) body)
			(doubles (n2d (elem-get (get :shapes_at this) which))) (doubles +double_1 (n2d which) +double_0 +double_0) which at
			(second (nest-shape-box (first (elem-get (get :kinds this) which)))) +double_0 :t quiet at 0 :nil))
		(. (get :physics this) :info body thing)
		;as thin as it is, it would sleep before it was out of the floor
		(. mover :set body :rate +tumble_rate)
		(. this :among thing))

	(defmethod :drop (gone)
		; (. tumble :drop (thing ...))
		;those with no body of their own any more seen no more
		(when (nempty? gone)
			(each (# (elem-set %0 +tumbled_quiet +tumble_broken)) gone)
			(def this :things (filter (# (/= (elem-get %0 +tumbled_quiet) +tumble_broken)) (get :things this)) :order 0 :keys (list))))

	(defmethod :pieces (&optional id)
		; (. tumble :pieces [id]) -> (thing ...)
		;the pieces of glass there are, or those of a pane
		(defq glass (get :glass this))
		(filter (# (and (= (elem-get %0 +tumbled_quiet) +tumble_piece) (or (not id) (= (. glass :of (first %0)) id)))) (get :things this)))

	(defmethod :gather (id)
		; (. tumble :gather id) -> ((thing middle) ...)
		;the pieces of a pane met by nothing any more, their places to be put by
		;whoever has them, and where in the pane each was
		(defq glass (get :glass this) physics (get :physics this))
		(map (lambda (thing)
				(enum-bind +tumbled thing body spin at half)
				;what sleeps on it would hang
				(each (lambda ((other &ignore)) (if (. physics :asleep? other) (. this :rouse (. physics :info other))))
					(. physics :within (cat '(:box) (map (const identity) (nums-add half (const (doubles +double_1 +double_1 +double_1))))) at +tumble_loose :nil
						(slice spin +whirl_turn_first +whirl_size)))
				(defq middle (cat (. glass :middle body)))
				(elem-set thing +tumbled_at (cat at))
				(elem-set thing +tumbled_spin (cat spin))
				(elem-set thing +tumbled_body :nil)
				(elem-set thing +tumbled_quiet 0)
				(. glass :take_out body)
				(list thing middle))
			(. this :pieces id)))

	(defmethod :broken (panes)
		; (. tumble :broken (thing ...))
		;what is there of the glass as the glass has it: those panes broken, what they
		;and their pieces have come to seen, and what is gone not
		(when (defq glass (get :glass this))
			(defq physics (get :physics this))
			(each (# (. glass :break (first %0))) panes)
			(. this :drop (cat panes (filter (# (nql (. physics :info (first %0)) %0)) (. this :pieces))))
			(each (# (unless (. physics :info %0) (. this :bodied %0 (. glass :which %0) +tumble_piece))) (get :moving glass))))

	(defmethod :stir (thing dt)
		; (. tumble :stir thing dt) -> (thing ...)
		;what sleeps by one that is quick, or will be in dt, woken, and the panes
		;it breaks
		(enum-bind +tumbled thing body spin at half)
		(defq physics (get :physics this) glass (get :glass this) vel (. this :vel thing) more (+ +tumble_near (* (vec-length vel) dt)) turn (slice spin +whirl_turn_first +whirl_size) panes (list))
		(bind '(x y z) half)
		(each (lambda ((other &ignore))
				(when (. physics :asleep? other)
					(defq it (. physics :info other))
					(if (= (elem-get it +tumbled_quiet) +tumble_pane)
						(if (. glass :struck? other at vel (nest-turned-half turn half) dt) (push panes it))
						(. this :rouse it))))
			(. physics :within (list :box (+ x more) (+ y more) (+ z more)) at +tumble_loose :nil turn))
		panes)

	(defmethod :show (which at &optional turn)
		; (. tumble :show which at [turn]) -> thing
		;one that is only seen, the scene's own, where its place and its spin,
		;held, are put by whoever has it
		(. this :among (list :nil (cat (doubles +double_0 +double_0 +double_0) (ifn turn (quat-unity))) (doubles (n2d (elem-get (get :shapes_at this) which)))
			(doubles +double_1 (n2d which) +double_0 +double_0) which at :nil +double_0 :t 0 at 0 :nil)))

	(defmethod :among (thing)
		; (. tumble :among thing) -> thing
		(if (>= (length (get :things this)) +tumble_room) (throw "Voxel, too many things !" +tumble_room))
		(push (get :things this) thing)
		(def this :keys (list) :order 0)
		thing)

	(defmethod :wall (middle half &optional turn)
		; (. tumble :wall middle half [turn])
		;a box of the scene's own that never moves, met but not seen
		(. (get :physics this) :fix :scene :wall middle (cat '(:box) (map (const identity) half)) :type +tumble_wall :mask +tumble_loose :turn turn))

	(defmethod :drive (which at boxes &optional turn)
		; (. tumble :drive which at ((half turn at) ...) [turn]) -> thing
		;one of the scene's own that is put where it goes, and how it is turned, by whoever
		;has it, and moves what it meets, which is met as boxes that are fast to it
		(defq thing (. this :show which at turn) physics (get :physics this) spin (elem-get thing +tumbled_spin)
			id (. physics :add :thing at :nil :spin spin :type +tumble_wall :mask +tumble_loose :kinematic :t :info thing))
		(each (lambda ((half turn off)) (. physics :part id (cat '(:box) (map (const identity) half)) turn off)) boxes)
		thing)

	(defmethod :vel (thing)
		; (. tumble :vel thing) -> doubles
		(. (. (get :physics this) :mover) :vel (elem-get thing +tumbled_body)))

	(defmethod :hold (thing on)
		; (. tumble :hold thing :t | :nil)
		;one carried, its place put by whoever has it and met by nothing, or let go of
		(enum-bind +tumbled thing body half round quiet)
		(defq physics (get :physics this) vel (. this :vel thing))
		(when (nql on (= quiet +tumble_held))
			(. physics :wake body)
			(nums-sub vel vel vel)
			(. physics :shape body (cond (on :nil) ((> round +double_0) (list :sphere round)) ((cat '(:box) (map (const identity) half)))))
			(. (. physics :mover) :set body :kinematic on)
			(elem-set thing +tumbled_quiet (if on +tumble_held 0))
			(def this :keys (list))))

	(defmethod :rest (thing)
		; (. tumble :rest thing)
		;one put to sleep as it is, till something is on it
		(elem-set thing +tumbled_quiet +tumble_quiet)
		(. (get :physics this) :sleep (elem-get thing +tumbled_body)))

	(defmethod :rouse (thing)
		; (. tumble :rouse thing)
		;one that sleeps on the move again, a piece of glass as those go, but never a pane
		(enum-bind +tumbled thing body at quiet)
		(case quiet
			(+tumble_pane)
			(+tumble_piece (. (get :glass this) :stir body))
			(:t (elem-set thing +tumbled_quiet 0)
				(elem-set thing +tumbled_was (cat at))
				(. (get :physics this) :wake body))))

	(defmethod :resting? (thing)
		; (. tumble :resting? thing) -> :t | :nil
		(>= (elem-get thing +tumbled_quiet) +tumble_quiet))

	(defmethod :make_room (n)
		; (. tumble :make_room n)
		;the first of those let go gone, if so many more is too many
		(defq loose (filter (# (not (elem-get %0 +tumbled_own))) (get :things this)) over (- (+ (length loose) n) +thrown_most))
		(when (> over 0)
			(defq gone (slice loose 0 (min over (length loose))))
			(each (# (. (get :physics this) :remove (first %0))) gone)
			(def this :things (filter (lambda (thing) (notany (# (= (ifn (first %0) -1) (ifn (first thing) -2))) gone)) (get :things this)))))

	(defmethod :open? (at)
		; (. tumble :open? at) -> :t | :nil
		;is a place none of the world's, that is of it and not round it the ways it ends
		(nand (every (# (or (> %1 +double_0) (and (<= +double_0 %0) (< %0 +tumble_side)))) at (get :rounds this))
			(apply (const vox-solid?) (cat (list (get :world this)) (map (const n2i) (map (const floor) at))))))

	(defmethod :fire (which from vel &optional down)
		; (. tumble :fire which from vel [down]) -> tumble
		;one thrown, if there is room for it there, heavier than one let go, that
		;falls that way if said, not as the world has it
		(when (and (get :world this) (. this :open? from))
			(. this :make_room 1)
			(bind '(body & & & & & (x y z) &ignore) (. this :put which from :nil vel))
			(defq mover (. (get :physics this) :mover))
			(. mover :set body :mass (* x y z +tumble_shot))
			(if down (. mover :set body :accel (nums-scale down +tumble_fall))))
		this)

	(defmethod :places ()
		; (. tumble :places) -> (doubles ...)
		;where each is, the physics' own
		(map (# (elem-get %0 +tumbled_at)) (get :things this)))

	(defmethod :lift (thing)
		; (. tumble :lift thing)
		;one whose lowest corner is in the ground put up out of it, a little a frame: where
		;two of the ground's boxes meet each would have it out sideways, into the other,
		;and one a heap presses on goes down, and once past half way is put out below
		(enum-bind +tumbled thing body spin at half round)
		(defq world (get :world this) low (if (> round +double_0) (nums-sub at (doubles +double_0 round +double_0))
				(reduce! (# (nums-add-scaled %0 %1 (if (> (second %1) +double_0) (neg %2) %2))) (list (quat-axes (slice spin +whirl_turn_first +whirl_size)) half) at))
			under? (lambda (up)
				(bind '(x y z) (map (# (n2i (floor %0))) low))
				(and (<= 0 (++ y up)) (vox-block? world x y z))) n 0)
		(when (under? 0)
			;up to the top of the block it is in, and those on that
			(defq top (* (/ (n2i (floor (second low))) +chunk_block) +chunk_block))
			(while (and (<= (++ n +chunk_block) +chunk) (under? n)))
			(defq deep (- (n2d (+ top n)) (second low)))
			(when (> deep +tumble_sunk)
				(elem-set at 1 (+ (second at) (min deep +tumble_lifts)))
				(defq vel (. this :vel thing))
				(elem-set vel 1 (max +double_0 (second vel))))))

	(defmethod :awake (dt)
		; (. tumble :awake dt) -> ((at vel reach) ...)
		;where those are that move, how they go, and how far each reaches: what is quick wakes what it is on or will be
		;in dt, what rolls turns as it goes, and what has been at rest a while
		;sleeps, as a stack left to itself creeps, and would be down in the end
		(defq physics (get :physics this) falls (eql (get :falls this) *tumble_falls*) out (list) panes (list)
			reaches (lambda (spin half)
				(nums-max (const (doubles +tumble_about +tumble_about +tumble_about))
					(reduce! (# (nums-add-scaled %0 (nums-abs %1) %2)) (list (quat-axes (slice spin +whirl_turn_first +whirl_size)) half) (const (doubles +tumble_near +tumble_near +tumble_near))))))
		(each (lambda (thing)
				(enum-bind +tumbled thing body spin at half round quiet was)
				(when (and body (<= 0 quiet) (< quiet +tumble_quiet))
					(defq vel (. this :vel thing) speed (vec-length vel))
					(push out (list at vel (reaches spin half)))
					(defq fell (elem-get thing +tumbled_fell))
					;one that is to go, by this or by (:send), is so still
					(elem-set thing +tumbled_fell (cond ((> fell +tumble_fell) fell) ((> speed +tumble_plunge) (inc fell)) (0)))
					(when falls
						(if (< speed +tumble_wakes) (. this :lift thing))
						(when (> round +double_0)
							(elem-set spin +whirl_x (/ (third vel) round))
							(elem-set spin +whirl_z (/ (neg (first vel)) round)))
						(defq turning (vec-length (slice spin 0 +whirl_turn_first)))
						(and (< quiet +tumble_shakes) (or (> speed +tumble_wakes) (> turning +tumble_wakes_turn))
							(each (# (unless (find %0 panes) (push panes %0))) (. this :stir thing dt)))
						(cond
							;how fast one goes says little in a heap, that kicks what is wedged in it to and
							;fro: it is on the move if it got so far
							((or (> (vec-dist at was) +tumble_stays) (> turning +tumble_turns))
								(elem-set thing +tumbled_quiet 0)
								(elem-set thing +tumbled_was (cat at)))
							;asleep it can not be moved, so what is on the move by it would
							;be pushed into the floor: it waits for that, but not for ever
							((or (>= (++ quiet) +tumble_quiet) (and (>= quiet +tumble_sleepy) (every (lambda ((other &ignore)) (>= (elem-get (. physics :info other) +tumbled_quiet) +tumble_shakes))
									(. physics :within (cat '(:box) (map (const identity) half)) at +tumble_thing :nil (slice spin +whirl_turn_first +whirl_size)))))
								(. this :rest thing))
							(:t (elem-set thing +tumbled_quiet quiet))))))
			(get :things this))
		(. this :broken panes)
		;and the pieces on the move
		(if (defq glass (get :glass this))
			(each (lambda (body)
					(defq thing (. physics :info body) vel (. this :vel thing))
					(enum-bind +tumbled thing spin at half)
					(and falls (< (vec-length vel) +tumble_wakes) (. this :lift thing))
					(push out (list at vel (reaches spin half))))
				(get :moving glass)))
		out)

	(defmethod :about (flat vels reaches dt)
		; (. tumble :about flat vels reaches dt)
		;the chunks each thing at those places, going so fast and as big as that, may
		;touch in dt made, those that are not there yet
		(defq next (nums-add flat (nums-scale vels dt)) was (get :keys this)
			keys (list (chunks-at (nums-sub (nums-min flat next) reaches)) (chunks-at (nums-add (nums-max flat next) reaches))))
		(unless (every (const eql) keys (if (nempty? was) was '(:nil :nil)))
			(def this :keys keys)
			(defq made (get :made this) wanted (Fmap 101) wants 0 rounds (map (# (> %0 +double_0)) (get :rounds this)))
			(each (lambda ((x0 y0 z0) (x1 y1 z1))
					(times (inc (- x1 x0)) (defq x (+ x0 (!)))
						(times (inc (- y1 y0)) (defq y (+ y0 (!)))
							(times (inc (- z1 z0))
								(defq c (map (lambda (k r) (if r (logand k (const (dec (/ +vox_side +chunk)))) k)) (list x y (+ z0 (!))) rounds) id (apply (const chunk-key) c))
								;none out of a world, that a key may not tell from one in it
								(when (every (# (<= 0 %0 (const (dec (/ +vox_side +chunk))))) c)
									(unless (. wanted :find id) (. wanted :insert id :t) (++ wants))
									(unless (. made :find id) (. this :chunk c id)))))))
				(partition (first keys) 3) (partition (second keys) 3))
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

	(defmethod :chunk (c id)
		; (. tumble :chunk (cx cy cz) id)
		;one made, its walls what they fall on
		(. (get :made this) :insert id :t)
		(push (get :chunks this) id)
		(each (lambda ((middle half))
				(. (get :physics this) :fix id :wall middle (cat '(:box) (map (const identity) half)) :type +tumble_wall :mask +tumble_loose))
			(chunk-solids (get :world this) (map (# (* %0 +chunk)) c))))

	(defmethod :step (dt)
		; (. tumble :step dt) -> tumble
		;all on by dt, a double, once what is about them is there, by as many
		;steps as it takes of no more than +tumble_dt, that end as it does: a
		;frame that is a step short, or has one over, is seen as a jolt. Held, no time
		;goes by, and none of it counts as rest
		(when (and (> dt +double_0) (nempty? (get :things this)))
			(defq dt (min dt (const (* (n2d +tumble_steps) +tumble_dt))) physics (get :physics this))
			(when (nempty? (defq moving (. this :awake dt)))
				(def this :stirred :t)
				(. this :about (tumble-flat (map (const first) moving)) (tumble-flat (map (const second) moving)) (tumble-flat (map (const third) moving)) dt))
			(defq n (max 1 (n2i (ceil (/ dt +tumble_dt)))) each_dt (/ dt (n2d n)))
			(times n (if (defq glass (get :glass this)) (. glass :on each_dt) (. physics :step each_dt)))
			(. this :broken '())
			(. this :lost))
		this)

	(defmethod :lost ()
		; (. tumble :lost)
		;those a long way out of a world that ends gone, and those that fall and
		;fall round one that does not
		;but for the scene's own, that it has a use for
		(defq gone (list))
		(each (lambda (thing)
				(enum-bind +tumbled thing at own fell)
				(and (not own) (or (> fell +tumble_fell) (tumble-far? at)) (push gone (!))))
			(get :things this))
		(when (nempty? gone)
			(each (# (. (get :physics this) :remove (first (elem-get (get :things this) %0)))) gone)
			(def this :things (filter (lambda (_) (not (find (!) gone))) (get :things this)) :order 0 :keys (list))))

	(defmethod :send (eye &optional cut)
		; (. tumble :send eye [cut]) -> tumble
		;the nest of them all as they are now put where the GPU reads it, that no
		;frame may be reading, each the nearest to the eye it is, a world that
		;goes round having it many times, but where it is in the cube if that is
		;cut out of its world and looked at from outside. One thrown and still on
		;its way stays the one it was, so it goes off into the air and does not
		;come round, and is let go of when the air has it
		(defq things (get :things this) n (length things) rows :nil)
		(cond
			((= n 0) (setq rows (nest-sent (nest-rows '()) (doubles))))
			(:t (defq places (. this :places) rounds (get :rounds this)
					;how many times round the eye has just been put
					jump (map (lambda (e w) (* +tumble_side (floor (+ (/ (- e w) +tumble_side) +double_1/2)))) eye (get :eye this)))
				(def this :eye (cat eye))
				;where one was seen is of no use once it has been seen in the cube
				(if cut (each (# (unless (elem-get %0 +tumbled_own) (elem-set %0 +tumbled_seen :nil))) things))
				(and (not cut) (some (# (> %0 +double_0)) rounds)
					(setq places (map (lambda (at thing)
							(defq by eye)
							(enum-bind +tumbled thing own quiet seen)
							(cond
								((or own (>= quiet +tumble_quiet)) (elem-set thing +tumbled_seen :nil))
								(:t (if seen (setq by (map (const +) seen jump)))
									(elem-set thing +tumbled_seen (setq by (apply (const doubles) (map (lambda (a e r) (if (> r +double_0) (- a (* r (floor (+ (/ (- a e) r) +double_1/2)))) a)) at by rounds))))
									(if (> (vec-dist by eye) (const (n2d +vox_far))) (elem-set thing +tumbled_fell (inc +tumble_fell)))))
							(if (elem-get thing +tumbled_seen) by (if (some (lambda (a e r) (and (> r +double_0) (> (abs (- a e)) (const (/ +tumble_side +double_2))))) at eye rounds)
								(apply (const doubles) (map (lambda (a e r) (if (> r +double_0) (- a (* r (floor (+ (/ (- a e) r) +double_1/2)))) a)) at eye rounds)) at)))
						places things)))
				(defq parts (list) boxes (get :boxes this))
				(each (lambda ((& spin shape tail &ignore) place) (push parts place shape (slice spin +whirl_turn_first +whirl_size) tail)) things places)
				(defq flat (tumble-flat parts))
				(unless (and boxes (= (length boxes) (* n +nest_box_size)))
					(def this :boxes (setq boxes (nums-convert (tumble-flat (map (lambda (_) (const (doubles +double_0 +double_0 +double_0 +double_0 +double_0 +double_0))) things)) (floats))) :order 0))
				(nest-boxes flat (get :flat_shapes this) +tumble_margin boxes)
				(if (= (get :order this) 0) (def this :rows (nest-rows (nest-order boxes)) :order +tumble_order))
				(if (get :stirred this) (def this :order (dec (get :order this)) :stirred :nil))
				(setq rows (nest-sent (nest-fit (get :rows this) boxes) flat))))
		(def this :gen (inc (get :gen this)))
		(buf-set (first (second (. this :reads))) 0 (* (length rows) +int_size) rows)
		this)

	(defmethod :reads ()
		; (. tumble :reads) -> ((buf gen) ...)
		;what a frame reads of them, their shapes and the nest
		(list (list (get :shapes this) 1) (list (elem-get (get :sent this) (logand (get :gen this) 1)) (get :gen this)))))
