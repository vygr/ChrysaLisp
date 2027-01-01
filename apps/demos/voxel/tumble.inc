;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what is loose in a world of leaves, that falls, knocks other things about
; and comes to rest. Each is a shape of parts, lib/nest/shape.inc, moved by
; lib/physics, and all of them are a run of the same tree what stands still
; is in, lib/nest/scenery.inc, that ./lit.shader has a ray go through. What
; they fall on is the boxes and balls of that, (. scenery :solids).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./heard.inc")
(import "lib/physics/world.inc")
(import "lib/math/random.inc")
(import "lib/math/quaternion.inc")
(import "lib/nest/scenery.inc")
(import "class/buf/lisp.inc")
(import "lib/nest/lit_names.inc")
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
;and where it was when it last came to that; how far round one is that is
;turned by whoever has it; and where one was last seen that is on its way through a
;world that goes round, so it is not seen to come round; and the way it went when last
;looked at, so that it met something is known
(enums +tumbled 0
	(enum body spin shape tail which at half round own quiet was angle seen went))

(defq
	;the ground, and what moves
	+tumble_wall +type_ground +tumble_loose (bit-mask +tumble_thing +type_part)
	;how big a cell of the physics is, how small what is cut is cut up for what it
	;is met by, how far out of all there is a thing is gone, and how near nothing may be where one is let go
	+tumble_cell (n2d 16) +tumble_solid 4 +tumble_gone (n2d 256) +tumble_free +double_4
	;the most there are of those thrown, and of all; steps a second, the
	;most of them a frame
	+thrown_most 400 +tumble_room 1536 +tumble_dt (recip (n2d 120)) +tumble_steps 5
	;how many frames with any on the move till their order is worked out again, (nest-cut)
	+tumble_order 60
	;how fast what falls does, a metre 40 units
	+tumble_fall (n2d 400) *tumble_falls* (doubles +double_0 (neg +tumble_fall) +double_0) *tumble_floats* (doubles +double_0 +double_0 +double_0)
	;the quickest anything goes, as the air would have it, and how much heavier one thrown is
	+tumble_top (n2d 500) +tumble_shot +double_6
	;what bounces and drags, as lib/wreck has it for what is broken off
	+tumble_bounce (n2d 0.15) +tumble_ball_bounce (n2d 0.45) +tumble_grind (n2d 0.6) +tumble_slick (n2d 0.1) +tumble_drag (n2d 0.05) +tumble_lean (n2d 0.7)
	;the share a second of what it is owed to be put out of what it is in that one is moved
	+tumble_rate (n2d 60)
	+tumble_spin_top (n2d 12) +tumble_margin (n2d 0.05)
	;how much of its way one that rolls loses, a step, to the floor or to what is loose: a hit takes
	;the more of the two's, and one that does not roll has its own of each kind it meets, (:boxes)
	+tumble_roll (n2d 0.008)
	;how little of its way one at rest goes, and how fast it may turn, for how many
	;frames till it sleeps, or for how many if all by it are still too: in a heap they tremble, and go nowhere. How fast
	;one goes, or turns, that wakes another, and how near, and after how many
	;frames of going nowhere it is only shaking, and wakes none
	+tumble_stays (n2d 0.7) +tumble_turns +double_6 +tumble_quiet 90 +tumble_sleepy 40 +tumble_held -1 +tumble_pane -2 +tumble_piece -3 +tumble_broken -4 +tumble_wakes +double_6 +tumble_shakes 12 +tumble_wakes_turn (n2d 1.2) +tumble_near (n2d 0.5)
	;how much smaller each way the box of one is that nothing may be in as it is let go of
	+tumble_inside (n2d -1.0)
	;how much the way of one changes in a frame, over what falling does, that is a knock,
	;and how hard a one a pane that breaks is
	+tumble_knock (n2d 24) +tumble_shatter (n2d 400)
	;how far off the middle of its box a loose one may be, as that is what is met
	+tumble_even (n2d 0.05))

(defun tumble-flat (vecs)
	; (tumble-flat (doubles ...)) -> doubles
	(apply (const cat) (cat (list (doubles)) vecs)))

(defun tumble-nearest (at by round)
	; (tumble-nearest at by round) -> doubles
	;the place nearest to another of all a place is at, in a world that goes round
	(nums-add by (collide-near-of (nums-sub at by) round)))

(defclass Tumble (kinds) :nil
	; (Tumble ((shape kind) ...)) -> tumble
	;nothing let go yet, in no world, of the shapes an app has, (nest-shape), and what
	;each is to the physics: a :ball, that rolls, or a :thing, the box round it, or
	;a :tile, one that slides on others of its kind, or a :solid, all that its shape is made of, (nest-solids)
	(def this :physics :nil :low :nil :high :nil :things (list) :rows :nil :links :nil :boxes :nil :order 0 :stirred :nil :gen 0 :worlds 0
		:knocks (list) :glass :nil :kinds kinds :shapes_at (list) :shapes :nil :sent :nil :sent_at 0 :round (doubles +double_0 +double_0 +double_0) :eye (doubles +double_0 +double_0 +double_0))
	(defq all (floats))
	(each (# (push (get :shapes_at this) (length all)) (setq all (cat all (first %0)))) (get :kinds this))
	(def this :flat_shapes all)

	(defmethod :scenery (&optional round)
		; (. tumble :scenery [(x y z)]) -> scenery
		;a new one, empty, to be filled with what stands still in a world, (:world), that
		;goes round so far each way, if it does
		(Scenery (length (get :flat_shapes this)) round))

	(defmethod :world (scenery falls)
		; (. tumble :world scenery :t | :nil) -> tumble
		;another world, and do things fall in it: all of the last are gone
		(defq physics (Physics (get :round scenery) +tumble_cell) shapes (cat (get :flat_shapes this) (get :shapes scenery)) sent (. scenery :sent)
			;as much as the most there may be need, two of them by turns, so the
			;one a frame still being drawn reads is not written
			room (+ (length sent) (* (dec (* 2 +tumble_room)) (+ +nest_size +nest_link_size)) (* +tumble_room +nest_thing_size))
			bufs (map (# (buf (* %0 +int_size))) (list (length shapes) room room)))
		(unless (every (const identity) bufs) (throw "Voxel, no shared memory for its things !" (length shapes)))
		(each (# (buf-set %0 0 (* (length %1) +int_size) %1)) bufs (list shapes sent sent))
		(bind '(low high) (ifn (. scenery :box) (list (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0))))
		(defq out (const (doubles +tumble_gone +tumble_gone +tumble_gone)))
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
		(def this :physics physics :falls (if falls *tumble_falls* *tumble_floats*) :low (nums-sub low out) :high (nums-add high out)
			:things (list) :knocks (list) :glass :nil :boxes :nil :order 0 :shapes (first bufs) :sent (rest bufs) :sent_at (length sent) :round (get :round scenery) :worlds (inc (get :worlds this)))
		;(this) is the scenery as it calls back
		(defq tumble this)
		(. scenery :solids +tumble_solid (# (. tumble :met %0 %1 %2)))
		(. this :send (get :eye this)))

	(defmethod :met (region at &optional turn)
		; (. tumble :met region at [turn])
		;a box or a ball of what never moves, that is not seen by this
		(. (get :physics this) :fix :scene :wall at region :type +tumble_wall :mask +tumble_loose :turn turn))

	(defmethod :count () (length (get :things this)))

	(defmethod :put (which at &optional turn vel own)
		; (. tumble :put which at [turn vel own]) -> thing
		;one more, of a shape, at a place, held, turned so and on its way; the
		;scene's own if said, there till its world goes
		(bind '(shape kind) (elem-get (get :kinds this) which))
		(defq physics (get :physics this) ball (eql kind :ball) box (nest-shape-box shape) half (second box) solid (eql kind :solid) spin (cat (doubles +double_0 +double_0 +double_0) (ifn turn (quat-unity)))
			thing (list :nil spin (doubles (n2d (elem-get (get :shapes_at this) which))) (doubles +double_1 (n2d which) +double_0 +double_0) which at half
				(if ball (first half) +double_0) own 0 (cat at) :nil :nil :nil))
		(if (> (vec-length (first box)) +tumble_even) (throw "Voxel, a loose thing is not about its middle !" (first box)))
		(bind '(x y z) half)
		(elem-set thing +tumbled_body (. physics :add (if solid :thing kind) at (cond (solid :nil) (ball (list :sphere x)) ((list :box x y z))) :type +tumble_thing :mask -1
			:vel (ifn vel (doubles +double_0 +double_0 +double_0)) :spin spin :mass (* x y z) :accel (get :falls this) :bounce (if ball +tumble_ball_bounce +tumble_bounce)
			:grind +tumble_roll :drag +tumble_drag :gyre (sqrt (* (nums-dot half half) (if ball (const (n2d (/ (n2f 2) (n2f 15)))) (const (n2d (/ (n2f 2) (n2f 9))))))) :spin_top +tumble_spin_top :top +tumble_top :rate +tumble_rate :info thing))
		(if solid (. this :solid thing))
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
			;of the box that is met, what is seen reaches a little out of that
			(apply (const doubles) (rest (. (get :physics this) :bound body))) +double_0 :t quiet at :nil :nil :nil))
		(. (get :physics this) :info body thing)
		;as thin as it is, it would sleep before it was out of the floor
		(. mover :set body :rate +tumble_rate)
		(. this :among thing))

	(defmethod :drop (gone)
		; (. tumble :drop (thing ...))
		;those with no body of their own any more seen no more
		(when (nempty? gone)
			(each (# (elem-set %0 +tumbled_quiet +tumble_broken)) gone)
			(def this :things (filter (# (/= (elem-get %0 +tumbled_quiet) +tumble_broken)) (get :things this)) :order 0)))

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
				(enum-bind +tumbled thing body spin at)
				(. this :rouse_by thing)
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
			(each (lambda (pane)
					(. this :sound +tumble_shatter (elem-get pane +tumbled_at) :glass (vec-length (elem-get pane +tumbled_half)))
					(. glass :break (first pane)))
				panes)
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
			(doubles +double_1 (n2d which) +double_0 +double_0) which at :nil +double_0 :t 0 at :nil :nil :nil)))

	(defmethod :among (thing)
		; (. tumble :among thing) -> thing
		(if (>= (length (get :things this)) +tumble_room) (throw "Voxel, too many things !" +tumble_room))
		(push (get :things this) thing)
		(def this :order 0)
		thing)

	(defmethod :wall (middle half &optional turn)
		; (. tumble :wall middle half [turn])
		;a box of the scene's own that never moves, met but not seen
		(. this :met (cat '(:box) (map (const identity) half)) middle turn))

	(defmethod :seen_as (thing which)
		; (. tumble :seen_as thing which)
		;one that is only seen, seen as another shape
		(elem-set (elem-get thing +tumbled_shape) 0 (n2d (elem-get (get :shapes_at this) which)))
		(elem-set (elem-get thing +tumbled_tail) 1 (n2d which))
		(elem-set thing +tumbled_which which))

	(defmethod :carried ()
		; (. tumble :carried)
		;some are carried about by whoever has them, further than a wheel turns: which box is by which is
		;to be worked out again as often as for what falls
		(def this :stirred :t))

	(defmethod :rouse_in (thing &optional turn grow)
		; (. tumble :rouse_in thing [turn grow])
		;all that sleeps in the box round one that is driven, turned so and so much bigger, woken, as
		;it would go through it
		(defq physics (get :physics this))
		(bind '(mid half) (nest-shape-box (first (elem-get (get :kinds this) (elem-get thing +tumbled_which)))))
		(each (lambda ((other &ignore))
				(if (. physics :asleep? other) (. this :rouse (. physics :info other))))
			(. physics :within (cat '(:box) (map (# (+ %0 (ifn grow +double_0))) half))
				(nums-add (elem-get thing +tumbled_at) (if turn (quat-vec3-rot turn mid) mid)) +tumble_loose :nil turn)))

	(defmethod :drive (which at boxes &optional turn vel)
		; (. tumble :drive which at ((half turn at) ...) [turn vel]) -> thing
		;one of the scene's own that is put where it goes, and how it is turned, by whoever
		;has it, and moves what it meets, which is met as boxes that are fast to it; how fast it goes
		;is held, and the same one's to put
		(defq thing (. this :show which at turn) physics (get :physics this) spin (elem-get thing +tumbled_spin)
			id (. physics :add :thing at :nil :vel (ifn vel (doubles +double_0 +double_0 +double_0)) :spin spin :type +tumble_wall :mask +tumble_loose :kinematic :t :info thing))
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
			(if on (. this :rouse_by thing))
			(cond
				((nql (second (elem-get (get :kinds this) (elem-get thing +tumbled_which))) :solid)
					(. physics :shape body (cond (on :nil) ((> round +double_0) (list :sphere round)) ((cat '(:box) (map (const identity) half))))))
				(on (each (# (. physics :unpart %0)) (cat (. (. physics :collide) :bodies body))))
				((. this :solid thing)))
			(. (. physics :mover) :set body :kinematic on)
			(elem-set thing +tumbled_went :nil)
			(elem-set thing +tumbled_quiet (if on +tumble_held 0))))

	(defmethod :solid (thing)
		; (. tumble :solid thing)
		;one met by all that its shape is made of, each fixed to it
		(enum-bind +tumbled thing body spin shape tail which)
		(each (lambda ((region mid turn)) (. (get :physics this) :part body region turn mid))
			(nest-solids (first (elem-get (get :kinds this) which)) +tumble_solid)))

	(defmethod :rest (thing)
		; (. tumble :rest thing)
		;one put to sleep as it is, till something is on it
		(elem-set thing +tumbled_quiet +tumble_quiet)
		(elem-set thing +tumbled_went (doubles +double_0 +double_0 +double_0))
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

	(defmethod :meets (thing grow)
		; (. tumble :meets thing grow) -> ((body depth way) ...)
		;what is loose that the box of one meets where it is, that much bigger each way
		(enum-bind +tumbled thing spin at half)
		(. (get :physics this) :within (cat '(:box) (map (const identity) (nums-add half (doubles grow grow grow)))) at +tumble_loose :nil
			(slice spin +whirl_turn_first +whirl_size)))

	(defmethod :rouse_by (thing)
		; (. tumble :rouse_by thing)
		;what sleeps on one that is to be taken away on the move again, or it would hang
		(defq physics (get :physics this))
		(each (lambda ((other &ignore))
				(and (. physics :asleep? other) (/= other (ifn (first thing) -1)) (. this :rouse (. physics :info other))))
			(. this :meets thing +double_1)))

	(defmethod :clear? (thing)
		; (. tumble :clear? thing) -> :t | :nil
		;is none of the scene's own in where one is, that is held: they would burst
		;apart as it was let go of
		(notany (lambda ((other &ignore)) (elem-get (. (get :physics this) :info other) +tumbled_own)) (. this :meets thing +tumble_inside)))

	(defmethod :resting? (thing)
		; (. tumble :resting? thing) -> :t | :nil
		(>= (elem-get thing +tumbled_quiet) +tumble_quiet))

	(defmethod :make_room (n)
		; (. tumble :make_room n)
		;the first of those let go gone, if so many more is too many
		(defq loose (filter (# (not (elem-get %0 +tumbled_own))) (get :things this)) over (- (+ (length loose) n) +thrown_most))
		(when (> over 0)
			(defq gone (slice loose 0 (min over (length loose))))
			(each (# (. this :rouse_by %0) (. (get :physics this) :remove (first %0))) gone)
			(def this :things (filter (lambda (thing) (notany (# (= (ifn (first %0) -1) (ifn (first thing) -2))) gone)) (get :things this)))))

	(defmethod :open? (at)
		; (. tumble :open? at) -> :t | :nil
		;is there none of the world at a place
		(empty? (. (get :physics this) :near at +tumble_free +tumble_wall)))

	(defmethod :fire (which from vel &optional down)
		; (. tumble :fire which from vel [down]) -> tumble
		;one thrown, if there is room for it there, heavier than one let go, that
		;falls that way if said, not as the world has it
		(when (and (get :physics this) (. this :open? from))
			(. this :make_room 1)
			(bind '(body & & & & & (x y z) &ignore) (. this :put which from :nil vel))
			(defq mover (. (get :physics this) :mover))
			(. mover :set body :mass (* x y z +tumble_shot))
			(if down (. mover :set body :accel (nums-scale down +tumble_fall))))
		this)

	(defmethod :knock (thing vel dt)
		; (. tumble :knock thing vel dt)
		;is it going another way than it was dt ago, by more than it falls: it met something, so
		;hard, and that is to be heard
		(enum-bind +tumbled thing body spin shape tail which at half round own quiet was angle seen went)
		(when went
			(defq hard (- (vec-dist vel went) (* dt +tumble_fall)))
			(if (> hard +tumble_knock) (. this :sound hard at (heard-kind (heard-stuff (first (elem-get (get :kinds this) which)))) (vec-length half))))
		(elem-set thing +tumbled_went (cat vel)))

	(defmethod :heard ()
		; (. tumble :heard) -> ((hard at kind big) ...)
		;what is to be heard since this was last asked, each at its place nearest the eye
		(defq knocks (get :knocks this) eye (get :eye this) round (get :round this))
		(def this :knocks (list))
		(each (# (elem-set %0 1 (tumble-nearest (second %0) eye round))) knocks)
		knocks)

	(defmethod :sound (hard at kind big)
		; (. tumble :sound hard at kind big)
		;something heard at a place, as hard as that, what kind it is, ./heard.inc, and how big
		(push (get :knocks this) (list hard (cat at) kind big)))

	(defmethod :awake (dt)
		; (. tumble :awake dt) -> :t | :nil
		;does any move: what is quick wakes what it is on or will be in dt, what rolls
		;turns as it goes, and what has been at rest a while sleeps, as a stack
		;left to itself creeps, and would be down in the end
		(defq physics (get :physics this) falls (eql (get :falls this) *tumble_falls*) any :nil panes (list) vel :nil)
		(each (lambda (thing)
				(enum-bind +tumbled thing body spin at half round quiet was)
				(when (and body (<= 0 quiet) (< quiet +tumble_quiet))
					(defq vel (. this :vel thing) speed (vec-length vel))
					(setq any :t)
					(. this :knock thing vel dt)
					(when falls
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
		;and the pieces on the move, that break no pane
		(if (defq glass (get :glass this))
			(each (lambda (body)
					(defq thing (. physics :info body))
					(setq any :t vel (. this :vel thing))
					(. this :knock thing vel dt)
					(and falls (>= (vec-length vel) +tumble_wakes) (. this :stir thing dt)))
				(cat (get :moving glass))))
		any)

	(defmethod :step (dt)
		; (. tumble :step dt) -> tumble
		;all on by dt, a double, by as many
		;steps as it takes of no more than +tumble_dt, that end as it does: a
		;frame that is a step short, or has one over, is seen as a jolt. Held, no time
		;goes by, and none of it counts as rest
		(when (and (> dt +double_0) (nempty? (get :things this)))
			(defq dt (min dt (const (* (n2d +tumble_steps) +tumble_dt))) physics (get :physics this))
			(if (. this :awake dt) (def this :stirred :t))
			(defq n (max 1 (n2i (ceil (/ dt +tumble_dt)))) each_dt (/ dt (n2d n)))
			(times n (if (defq glass (get :glass this)) (. glass :on each_dt) (. physics :step each_dt)))
			(. this :broken '())
			(. this :lost))
		this)

	(defmethod :lost ()
		; (. tumble :lost)
		;those a long way out of the world gone, or that the air of one with no end has, but
		;for the scene's own, that it has a use for
		(defq low (get :low this) high (get :high this) eye (get :eye this) gone (list))
		(each (lambda (thing)
				(enum-bind +tumbled thing at own seen)
				(unless (or own (and (every (const <) low at high) (or (not seen) (< (vec-dist seen eye) (const (n2d +vox_far_round)))))) (push gone (!))))
			(get :things this))
		(when (nempty? gone)
			(each (# (. (get :physics this) :remove (first (elem-get (get :things this) %0)))) gone)
			(def this :things (filter (lambda (_) (not (find (!) gone))) (get :things this)) :order 0)))

	(defmethod :places (eye)
		; (. tumble :places eye) -> (doubles ...)
		;where each is seen to be: in a world that goes round the nearest to the eye it is,
		;but one on its way goes on from where it was seen last, off into the air
		(defq round (get :round this) things (get :things this))
		(cond
			((every (# (= %0 +double_0)) round) (map (# (elem-get %0 +tumbled_at)) things))
			;how many times round the eye has just been put
			(:t (defq was (get :eye this) jump (nums-sub (nums-sub eye was) (collide-near-of (nums-sub eye was) round)))
				(map (lambda (thing)
						(enum-bind +tumbled thing at own quiet seen)
						(cond
							((or own (>= quiet +tumble_quiet)) (elem-set thing +tumbled_seen :nil) (tumble-nearest at eye round))
							(:t (elem-set thing +tumbled_seen (setq seen (tumble-nearest at (if seen (nums-add seen jump) eye) round)))
								seen)))
					things))))

	(defmethod :send (eye)
		; (. tumble :send eye) -> tumble
		;the run of what moves as it is now put where the GPU reads it, after what
		;does not, in the one of the two no frame may be reading
		(defq things (get :things this) n (length things) head :nil places (. this :places eye))
		(def this :eye (cat eye))
		(def this :gen (inc (get :gen this)))
		(defq to (first (second (. this :reads))) at (get :sent_at this))
		(cond
			((= n 0) (setq head (floats +float_0 +float_0 +float_0 +float_0)))
			(:t (defq parts (list) boxes (get :boxes this))
				(each (lambda ((& spin shape tail &ignore) place) (push parts place shape (slice spin +whirl_turn_first +whirl_size) tail)) things places)
				(defq flat (tumble-flat parts))
				(unless (and boxes (= (length boxes) (* n +nest_box_size)))
					(def this :boxes (setq boxes (nums-convert (tumble-flat (map (lambda (_) (const (doubles +double_0 +double_0 +double_0 +double_0 +double_0 +double_0))) things)) (floats))) :order 0))
				(nest-boxes flat (get :flat_shapes this) +tumble_margin boxes)
				;which box is by which is worked out now and then, as it is as right for a while after
				(when (<= (get :order this) 0)
					(defq rows (nest-fit (apply (const nest-rows) (nest-cut boxes)) boxes))
					(def this :rows rows :links (nest-links rows) :order +tumble_order))
				(if (get :stirred this) (def this :order (dec (get :order this)) :stirred :nil))
				(bind '(run body) (nest-run at (nest-fit (get :rows this) boxes) (get :links this) flat))
				(setq head run)
				(buf-set to (* at +int_size) (* (length body) +int_size) body)))
		(buf-set to (const (* +nest_in_moves +nest_run_size +int_size)) (const (* +nest_run_size +int_size)) head)
		this)

	(defmethod :reads ()
		; (. tumble :reads) -> ((buf gen) ...)
		;what a frame reads of them, their shapes and the nest
		(list (list (get :shapes this) (get :worlds this)) (list (elem-get (get :sent this) (logand (get :gen this) 1)) (get :gen this)))))
