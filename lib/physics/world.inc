;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Physics, an author's world of things: what each is made of, its mesh,
; baked to its bound the once; where it is, how it moves and tumbles, a
; Mover's body, lib/physics/move.inc; and what it meets, a Collide's,
; lib/physics/collide.inc, the world keeping each bound and box square to
; the world as things move and turn. Not a solver: what two things do as
; they meet is the author's, a handler of each two kinds, answering by
; kicks and shoves; a bounce and a shove apart, the Mover's hit, if none:
;
;	(defq world (Physics (doubles 1000.0 1000.0 1000.0) 16.0))
;	(defq rock_shape (. world :bake verts 7))
;	(defq rock (. world :add :rock place rock_shape :scale 3.0 :vel vel :tumble :t :mass 27.0))
;	(. world :on :rock :ship (lambda (rock ship way depth stands) ...))
;	(. world :step dt)
;
; A sense is a ball round a thing that says what is in it, told to a
; handler, gathered, all the pairs of two kinds in one nums, or kept, a
; nums of what is in it now; a thing of no shape with one, and what the
; author has it carry, is a place that knows what is near it:
;
;	(defq pull (. world :sense rock :pull reach) pulled (. world :gather :pull :rock))
;	(defq held (. world :keep (. world :sense middle :heap reach)))
;	(. world :info middle heap)
;
; A static environment is fixed things, in groups, a chunk of it made as
; it is wanted and let go of together:
;
;	(. world :fix chunk :stone place stone_shape :scale 2.0 :turn q)
;	(. world :unfix chunk)
;	(. world :ground :bounce b)
;
; A thing may sleep, still where it is, never due, met only by what
; moves, till it is woken, a building's parts till a blast reaches them:
;
;	(. world :sleep part)
;	(. world :wake part)
;
; and looks when it wants, by the things' numbers: (:near) (:within)
; (:cast) give the things met, (:view) those an eye sees, (:aabb) (:bound)
; (:kind) of each, and the Mover and the Collide themselves, (:mover)
; (:collide), for all else. docs/lisp/physics.md
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./move.inc")
(import "./collide.inc")

;module
(env-push)

(defun physics-things (physics met)
	; (physics-things physics met) -> ((thing depth way) ...)
	;what the Collide met, by the things it is of, a fixed thing its own
	;number, (:fix), as a handler, (:view) and (:keep) say it
	(defq things (get :things physics))
	(map (lambda ((id &rest more)) (cat (list (elem-get things id)) more)) met))

(defun physics-table (physics)
	; (physics-table physics)
	;the handlers by the numbers of their two kinds, each way round, (fnc
	;swap), swap if its kinds are the other way about
	(defq names (get :names physics) nk (length names) table (list) routes (fill (nums) (* nk nk) +route_none)
		gathers (get :gathers physics))
	(times (* nk nk) (push table :nil))
	(each (lambda ((ka kb fnc &optional gathered boxes))
			(defq a (find ka names) b (find kb names))
			(and a b
				(cond
					;two boxes, the sweep's own to kick apart, fnc which rule of
					;them, (. collide :boxes)
					(boxes (defq route (- +route_boxes (* fnc +route_way_size)))
						(elem-set routes (+ (* b nk) a) (- route +route_way_other))
						(elem-set routes (+ (* a nk) b) route))
					;a gather, the sweep's own to fill, fnc which of them
					(gathered (defq route (+ +route_gather (* fnc +route_way_size)))
						(elem-set routes (+ (* b nk) a) (+ route +route_way_other))
						(elem-set routes (+ (* a nk) b) route))
					;a handler: its pairs listed, a sense's too, to be told
					(:t (elem-set table (+ (* b nk) a) (if fnc (list fnc :t)))
						(elem-set table (+ (* a nk) b) (if fnc (list fnc :nil)))
						(elem-set routes (+ (* b nk) a) (if fnc +route_told +route_none))
						(elem-set routes (+ (* a nk) b) (if fnc +route_told +route_none))))))
		(get :handlers physics))
	(def physics :table table)
	(. (get :collide physics) :routes (get :body_kinds physics) nk routes gathers (get :things physics)))

(defun physics-kind (physics kind)
	; (physics-kind physics kind) -> num
	;a kind's number, the next if it is new, the table of the handlers
	;made again for one more kind: a pair's handler is then one look up,
	;by the numbers of what its two bodies are
	(defq names (get :names physics))
	(unless (defq k (find kind names))
		(push names kind)
		(setq k (dec (length names)))
		(physics-table physics))
	k)

(defun physics-body-kind (physics body k thing &optional mover_body)
	; (physics-body-kind physics body k thing [mover_body])
	;what kind a body of the Collide is of, by its number, a thing's, a
	;sense's or a fixed thing's, and the thing it is of, a fixed thing its
	;own body's number; and its body of the Mover, the thing if not said,
	;a fixed thing's the ground
	(defq body_kinds (get :body_kinds physics) things (get :things physics) movers (get :movers physics))
	(while (<= (length body_kinds) body) (push body_kinds 0) (push things 0) (push movers 0))
	(elem-set body_kinds body k)
	(elem-set things body thing)
	(elem-set movers body (ifn mover_body thing)))

(defun physics-body (physics thing)
	; (physics-body physics thing) -> id
	;a thing's body in the Collide made, of its shape, so big, as it is
	;turned, its number kept and what kind it is
	(enum-bind +form (elem-get (get :forms physics) thing) shape scale mask turn follow type every)
	(defq mover (get :mover physics) spin (ifn follow (elem-get (get :spins mover) thing))
		body (if spin
			(. (get :collide physics) :add_shape thing (. mover :place thing) shape :scale scale :spin spin :type type :mask mask)
			(. (get :collide physics) :add_shape thing (. mover :place thing) shape :scale scale :turn turn :type type :mask mask))
		)
	(if every (. (get :collide physics) :every body every))
	(physics-body-kind physics body (elem-get (get :kinds physics) thing) thing)
	(unless (elem-get (get :bodies physics) thing) (def physics :bodied (inc (get :bodied physics))))
	(elem-set (get :bodies physics) thing body)
	body)

(defun physics-still (physics thing still)
	; (physics-still physics thing still)
	;a thing's bodies and parts still, or not, (. collide :still), its
	;senses as they were, a sense sensing on round a thing asleep
	(defq collide (get :collide physics))
	(each (lambda (id) (unless (. collide :sensor? id) (. collide :still id still))) (. collide :bodies thing)))

(defun physics-ground (physics)
	; (physics-ground physics) -> id
	;the body of the mover that stands for every fixed thing, kinematic,
	;so what meets one is bounced and shoved off it all of the way; made
	;the first time it is wanted
	(unless (defq ground (get :ground physics))
		(defq mover (get :mover physics))
		(def physics :ground (setq ground (. mover :add (doubles +double_0 +double_0 +double_0))))
		(elem-set (get :ground_body physics) 0 ground)
		(. mover :set ground :kinematic :t))
	ground)

(defclass Physics (wrap cell &optional every roam) :nil
	; (Physics wrap cell [every roam]) -> physics
	;a world round so far each way, a vec3, 0 a way it does not, of cells
	;of a grid so big; its things met every so many steps, 1 if not said,
	;a part of them a step, and filed in the grid again as often, for a
	;world of many slow things; roam, its things go on past the box and are
	;not brought back into it, only met round it, an endless world whose
	;chunks come round again
	(def this :mover (Mover (if roam :nil wrap)) :collide (Collide cell wrap) :kinds (list) :bodies (list) :bodied 0
		:forms (list) :handlers (list) :names (list) :table (list) :body_kinds (nums) :things (nums)
		:fixed (Fmap 31) :ground :nil :gathers (list) :every (ifn every 1) :steps 0
		;what the author has a thing carry, (:info); each body's body of the
		;Mover, for the sweep to bounce what meets with no handler
		:infos (list) :movers (nums)
		;each thing's kinematic as it went to sleep, (:sleep)
		:asleep (nums)
		;the rules of the kinds that are boxes, (:boxes), and the ground's
		;body, none yet
		:rules (doubles) :ground_body (nums -1)
		;the two bodies of the Collide a handler is being told of, (:met)
		:met (nums 0 0))
	(.-> (get :collide this) (:every_new (get :every this)) (:bounces (. (get :mover this) :block) (get :movers this))
		(:boxes (get :places (get :mover this)) (get :rules this) (get :ground_body this)))

	(defmethod :mover () (get :mover this))
	(defmethod :collide () (get :collide this))

	(defmethod :bake (verts &optional stride)
		; (. physics :bake verts [stride]) -> shape
		;the shape of a mesh, its bound, (bound-bake), to give the things of
		;it; a mesh made by a child of a farm is baked there, (bake-mesh)
		(bound-bake verts stride))

	(defmethod :add (kind place shape &rest props)
		; (. physics :add kind place shape :type t [:mask m :every n :scale s :vel v :tumble :t :spin spin :shove d :turn q :follow q :mass m :info x ...]) -> thing
		;a thing of a kind, the author's, at its place, held, of a shape,
		;(:bake), or a bound alone, (:sphere r) or (:box hx hy hz), or of
		;none, :nil, one that only moves, and meets nothing:
		;:scale its size, 1 if not said; :vel its velocity; :tumble :t to
		;turn as it spins, the world following it, or :spin its tumble, the
		;author's own to share, as :vel and :shove may be; or :follow a
		;quaternion of the author's it is turned as, held, turned in place by
		;the author; else :turn still, or not turned; :type what it is, the
		;author's bits, always said, and :mask the types it meets, all if not
		;said, -1, never 0, as the Collide has them; :every how many steps
		;between its tests, the world's if not said, 1 a thing met every
		;step in a world of slow things met a part a step, a player: the
		;one of two tested more often is the one whose being due tests
		;them, (. collide :every); :info what the author
		;has it carry, (:info); and any of the
		;Mover's numbers, :mass :drag :bounce :grind :grip :gyre and the rest,
		;(. mover :set). Its number, the Mover's body's
		(defq scale +double_1 vel :nil spin :nil shove :nil turn :nil follow :nil type :nil mask +collide_all info :nil every :nil sets (list))
		(each (lambda ((key val))
				(case key
					(:scale (setq scale val))
					(:info (setq info val))
					(:vel (setq vel val))
					(:tumble (if val (setq spin (doubles +double_0 +double_0 +double_0
						+double_1 +double_0 +double_0 +double_0))))
					(:spin (setq spin val))
					(:shove (setq shove val))
					(:turn (setq turn val))
					(:follow (setq follow val))
					(:type (setq type val))
					(:mask (setq mask val))
					(:every (setq every val))
					(:t (push sets key val))))
			(partition props 2))
		(collide-bits type)
		(collide-bits mask)
		(defq mover (get :mover this) thing (. mover :add place vel spin shove))
		(each (lambda ((key val)) (. mover :set thing key val)) (partition sets 2))
		(each (lambda (key v)
				(defq l (get key this))
				(while (<= (length l) thing) (push l :nil))
				(elem-set l thing v))
			'(:kinds :bodies :forms :infos) (list (physics-kind this kind) :nil (list shape scale mask turn follow type every) info))
		(if shape (physics-body this thing))
		thing)

	(defmethod :remove (thing)
		; (. physics :remove thing) -> physics
		;its body, its parts and its senses no longer of those that are swept
		(def this :bodied (- (get :bodied this) (length (. (get :collide this) :bodies thing))))
		(. (get :collide this) :detach thing)
		(. (get :mover this) :remove thing)
		(elem-set (get :kinds this) thing :nil)
		(elem-set (get :bodies this) thing :nil)
		(elem-set (get :forms this) thing :nil)
		(elem-set (get :infos this) thing :nil)
		this)

	(defmethod :info (thing &optional info)
		; (. physics :info thing [info]) -> info
		;what the author has a thing carry, anything, :nil if nothing: given
		;as it is made, (:add) :info, or here, from now. A thing need not be
		;an object: one of no shape with a sense round it is a place that
		;knows what is near it, (:sense) (:keep), a cluster's middle, a
		;station, and this what it is to the author
		(if info (elem-set (get :infos this) thing info) (elem-get (get :infos this) thing)))

	(defmethod :shape (thing shape &optional scale)
		; (. physics :shape thing shape [scale]) -> physics
		;a thing of another shape from now, its mesh come, or as big as scale,
		;as it was if not said; its body made again of it, what it senses
		;kept; or of none, :nil, its parts, (:part), all there is of it
		(defq form (elem-get (get :forms this) thing))
		(elem-set form +form_shape shape)
		(if scale (elem-set form +form_scale scale))
		(if (defq body (elem-get (get :bodies this) thing)) (. (get :collide this) :remove body))
		(cond
			(shape (physics-body this thing))
			(body (def this :bodied (dec (get :bodied this)))
				(elem-set (get :bodies this) thing :nil)))
		this)

	(defmethod :follow (thing q)
		; (. physics :follow thing q) -> physics
		;a thing turned as a quaternion of the author's is from now, held
		(defq form (elem-get (get :forms this) thing))
		(elem-set form +form_follow q)
		(. this :shape thing (elem-get form +form_shape)))

	(defmethod :mask (thing mask)
		; (. physics :mask thing mask) -> physics
		;a thing that meets the types of another mask from now, all of its
		;bodies: what comes apart from inside another, till it is clear
		(elem-set (elem-get (get :forms this) thing) +form_mask mask)
		(defq world (get :collide this))
		(each (# (unless (. world :sensor? %0) (. world :mask %0 mask))) (. world :bodies thing))
		this)

	(defmethod :scale (thing scale)
		; (. physics :scale thing scale) -> physics
		;a thing so big from now, its shape as it was: its bound made so in
		;place, a shape about the thing's middle, else its body made again
		(defq form (elem-get (get :forms this) thing) shape (elem-get form +form_shape)
			bound (cond ((sym? (first shape)) shape)
				((= (nums-dot (first shape) (first shape)) +double_0) (third shape))))
		(cond
			(bound
				(elem-set form +form_scale scale)
				(. (get :collide this) :reshape (elem-get (get :bodies this) thing)
					(cat (list (first bound)) (map! (# (* %0 scale)) (list bound) 1 -1))))
			((. this :shape thing shape scale)))
		this)

	(defmethod :part (thing bound &optional turn offset)
		; (. physics :part thing bound [turn offset]) -> part
		;one more body of a thing, a bound, (:sphere r) or (:box hx hy hz),
		;turned if said, that the author places, (:part_at): a thing of
		;several shapes that move within it, a craft's hull and its rings,
		;each where its own matrix has it, the thing itself of no shape,
		;:nil, or of one. Of the thing's kind, type, mask and every: what
		;meets a part meets the thing, the handler of its kind told, and
		;which part it was is (:met), for a hit off the thing's middle to
		;turn it; its parts never meet each other. At the thing's place
		;till it is placed. Or, offset said, a vec3 in the thing's own frame,
		;it is there on it for good, moved and turned as the thing is, by the
		;world, each step, nothing to place: a thing of several boxes, an L of
		;two. Two such of kinds that are boxes, (:boxes), are kicked and turned
		;about their things' middles, not their own, as hard to turn as a
		;thing's :gyre says, if it has one. Its body's number, to
		;place it by and (:unpart)
		(enum-bind +form (elem-get (get :forms this) thing) mask follow type every)
		(defq world (get :collide this) mover (get :mover this) place (. mover :place thing)
			;what it is turned as, if it goes with the thing
			spin (if offset (ifn follow (elem-get (get :spins mover) thing)))
			id (cond
				(spin (. world :attach thing place :nil bound type :nil :nil :nil mask))
				(offset (. world :attach thing (cat place) offset bound type :nil turn :nil mask))
				((. world :attach thing (cat place) :nil bound type :nil turn :nil mask))))
		(if spin (. world :hold id spin turn offset))
		(if every (. world :every id every))
		(physics-body-kind this id (elem-get (get :kinds this) thing) thing)
		(def this :bodied (inc (get :bodied this)))
		id)

	(defmethod :part_at (part centre &optional turn bound)
		; (. physics :part_at part centre [turn bound]) -> physics
		;a part where it is now, its middle, held, and its turn, a
		;quaternion, if it has one, and of another bound, if said: placed
		;by the author each step it moves, as its matrix has it
		(defq world (get :collide this))
		(if bound (. world :reshape part bound))
		(if turn (. world :turn part turn))
		(. world :move part centre)
		this)

	(defmethod :unpart (part)
		; (. physics :unpart part) -> physics
		;a part let go of, its body's number as (:part) gave it
		(. (get :collide this) :remove part)
		(def this :bodied (dec (get :bodied this)))
		this)

	(defmethod :met ()
		; (. physics :met) -> nums
		;asked by a handler, (:on), as it is told: the two bodies of the
		;Collide that met, its first thing's first, a thing's own, a
		;sense's, or a part's, (:part), to tell which part of a thing it
		;was, and where it is, (. collide :centre), and how far it
		;reaches, (. collide :reach). The same nums each time
		(get :met this))

	(defmethod :sense (thing kind reach &optional mask every)
		; (. physics :sense thing kind reach [mask every]) -> id
		;a sense round a thing, a ball as far as reach, of a kind of its own:
		;what is in it is told to the handler of its kind and the other's,
		;(:on), the thing first, nothing bounced; a pull, a field, a beam's
		;reach. Of the thing's type; mask the types it senses, all if not
		;said, -1; every, how many steps between its looks, the world's if
		;not said. Its body's number, to (:unsense) it by
		(defq world (get :collide this)
			id (. world :attach thing (. (get :mover this) :place thing) :nil (list :sphere reach)
				(elem-get (elem-get (get :forms this) thing) +form_type) :t :nil :nil mask))
		(if every (. world :every id every))
		(physics-body-kind this id (physics-kind this kind) thing)
		;a sense is swept as a body is, round a thing of no shape too
		(def this :bodied (inc (get :bodied this)))
		id)

	(defmethod :keep (sense)
		; (. physics :keep sense) -> nums
		;what a sense has in it kept from now, a volume whose contents are
		;always to hand: the nums given holds the things in it, a fixed thing
		;its own number, as of the last step the sense looked, its every;
		;the sweep itself empties and fills it, in VP, no handler run, though
		;its pairs are told or gathered too if their kinds have one. The
		;same nums if asked again
		(. (get :collide this) :keep sense))

	(defmethod :flock (thing kept near)
		; (. physics :flock thing kept near) -> :nil | (n middle velocity push)
		;what a flock steers by, of the things kept, (:keep), of a sense of
		;thing's whose mask senses only things that move: how many, thing
		;itself not one of them, the middle of them, their mean velocity,
		;and the push away from those nearer than near, each the more the
		;nearer, near at a touch. :nil with none. A boid turns to the mean
		;velocity, toward the middle, and along the push, by weights its
		;own. All of it in VP, (move-flock)
		(defq mover (get :mover this) middle (doubles +double_0 +double_0 +double_0)
			velocity (doubles +double_0 +double_0 +double_0) away (doubles +double_0 +double_0 +double_0)
			n (move-flock kept thing near (get :places mover) (get :vels mover) middle velocity away))
		(if (> n 0) (list n middle velocity away)))

	(defmethod :sleep (thing)
		; (. physics :sleep thing) -> physics
		;a thing asleep, where it is, at rest: not moved, as heavy as can be
		;to what meets it, its bodies still, (. collide :still), so never
		;due nor filed again each step, met only by what moves, and two
		;asleep never meeting: a building's parts till they are wanted, the
		;rubble that has come to rest. Woken by (:wake)
		(defq mover (get :mover this) live (get :live mover) asleep (get :asleep this))
		(when (and (elem-get (get :kinds this) thing) (= (elem-get live thing) 1))
			(while (<= (length asleep) thing) (push asleep 0))
			(elem-set asleep thing (elem-get (get :kinematic mover) thing))
			(elem-set (get :kinematic mover) thing 1)
			(elem-set live thing 2)
			(defq v (elem-get (get :vels mover) thing))
			(nums-sub v v v)
			(physics-still this thing :t))
		this)

	(defmethod :wake (thing)
		; (. physics :wake thing) -> physics
		;a thing asleep, (:sleep), woken where it is, at rest, moved and met
		;from the next step as before it slept
		(defq mover (get :mover this) live (get :live mover))
		(when (and (elem-get (get :kinds this) thing) (= (elem-get live thing) 2))
			(elem-set (get :kinematic mover) thing (elem-get (get :asleep this) thing))
			(elem-set live thing 1)
			(physics-still this thing :nil))
		this)

	(defmethod :asleep? (thing)
		; (. physics :asleep? thing) -> :t | :nil
		(= (elem-get (get :live (get :mover this)) thing) 2))

	(defmethod :fix (group kind place shape &rest props)
		; (. physics :fix group kind place shape :type t [:mask m :scale s :turn q :spin spin :still :nil :of thing]) -> id
		;a thing that never moves, of the world's static environment, a
		;stone, a wall: a body, no more, of a kind, at its place, of a shape
		;as (:add) takes, :scale so big, :turn turned, of a :type and a :mask
		;as (:add) has them; or turned as the last four of :spin are, a
		;doubles held, as its place is, so walls that are of one thing the
		;author moves go as it does, each where its shape's middle is in it,
		;told so by :still :nil, or by (. collide :still) from when it does,
		;the author's to change in place before a step; and of a
		;:of a thing, one with no body of its own the author moves, a ship its
		;hull's walls are, what meets it, by (:boxes) or the Mover's hit,
		;knocks that thing by its mass, about its middle, by its :gyre, not
		;nothing at all, the author's to look at after a step; and of a
		;group, the author's key, a chunk of an environment made as it is
		;wanted and let go of together, (:unfix). Fixed things never meet
		;each other. A thing that meets one, with no handler of their kinds,
		;is bounced and shoved off it, all of the way. Its number, its body's
		;in the Collide, what a handler is given for it, and what (. collide
		;:near) and :cast say of it
		(defq scale +double_1 turn :nil type :nil mask :nil spin :nil still :t of :nil)
		(each (lambda ((key val))
				(case key
					(:scale (setq scale val))
					(:turn (setq turn val))
					(:spin (setq spin val))
					(:still (setq still val))
					(:of (setq of val))
					(:type (setq type val))
					(:mask (setq mask val))))
			(partition props 2))
		(defq id (. (get :collide this) :add_shape :fixed place shape :scale scale :turn turn :spin spin :type type :mask mask :still still))
		;one that is moved never the one that looks, what is loose does
		(if spin (. (get :collide this) :every id +collide_every_most))
		(physics-body-kind this id (physics-kind this kind) id (ifn of (physics-ground this)))
		(push (. (get :fixed this) :memoize group (const list)) id)
		id)

	(defmethod :ground (&rest pairs)
		; (. physics :ground key val ...) -> physics
		;the numbers of what never moves, (:fix), all that is not :of a thing
		;alike, as (. mover :set) has them: two that meet bounce by the less
		;of their bounce, so for a wall to give more back than the Mover's
		;little, both are to be told
		(apply (const .) (cat (list (get :mover this) :set (physics-ground this)) pairs))
		this)

	(defmethod :unfix (group)
		; (. physics :unfix group) -> physics
		;all the fixed things of a group gone, a chunk let go of
		(when (defq ids (. (get :fixed this) :find group))
			(defq world (get :collide this))
			(each (# (. world :remove %0)) ids)
			(. (get :fixed this) :erase group))
		this)

	(defmethod :unsense (sense)
		; (. physics :unsense sense) -> physics
		;a sense let go of, its body's number as (:sense) gave it
		(. (get :collide this) :remove sense)
		(def this :bodied (dec (get :bodied this)))
		this)

	(defmethod :senses (thing)
		; (. physics :senses thing) -> (id ...)
		;the senses round a thing
		(filter (# (. (get :collide this) :sensor? %0)) (. (get :collide this) :bodies thing)))

	(defmethod :on (kind_a kind_b fnc)
		; (. physics :on kind_a kind_b fnc) -> physics
		;what a thing of kind_a and one of kind_b do as they meet,
		;(fnc a b way depth stands), a of kind_a, way from a to b, how deep,
		;and how many steps the test stands for, the author's kicks and
		;shoves; :nil the Mover's hit, a bounce and a shove apart, as for two
		;kinds with no handler. A kind may be a sense's
		(push (get :handlers this) (list kind_a kind_b fnc))
		(physics-kind this kind_a)
		(physics-kind this kind_b)
		(physics-table this)
		this)

	(defmethod :boxes (kind_a kind_b bounce grind &optional lean bias most)
		; (. physics :boxes kind_a kind_b bounce grind [lean bias most]) -> physics
		;each two of two kinds that meet, boxes, a pile's, a wall's and what
		;hits it, kicked apart at their corners and shoved out by the sweep
		;itself, the Mover's (:boxes), no handler run: kind_b may be fixed,
		;kind_a not. And if lean is said, two whose way apart leans more from
		;up and down than that, its up or down less than lean, that close
		;more up and down than across, and are in each other up and down
		;less than bias times as far as that way, are parted up and down, the
		;one higher up, no deeper than most: so one that lands on another is
		;held up by it, not pushed out across it and slid down past. A ball
		;has the Mover's hit. Done as the sweep finds them, before any handler
		;of other kinds is told
		(defq rules (get :rules this))
		(push (get :handlers this) (list kind_a kind_b (/ (length rules) +box_rule_size) :nil :t))
		(push rules bounce grind (ifn lean +double_0) (ifn bias +double_0) (ifn most +double_0))
		(physics-kind this kind_a)
		(physics-kind this kind_b)
		(physics-table this)
		this)

	(defmethod :gather (kind_a kind_b)
		; (. physics :gather kind_a kind_b) -> nums
		;the pairs of two kinds that meet not told one at a time, (:on), but
		;gathered: each (:meet) the nums given here holds them, three numbers
		;a pair, a of kind_a, b of kind_b, and how many steps the test stands
		;for, for the author to act on together after it, by a native of the
		;library's, (. mover :attract), or its own. Nothing bounced. The sweep
		;itself puts them there, in VP, no list made of a pair nor any Lisp
		;run for it, (. collide :routes)
		(defq pairs (nums))
		(push (get :gathers this) pairs)
		(push (get :handlers this) (list kind_a kind_b (dec (length (get :gathers this))) :t))
		(physics-kind this kind_a)
		(physics-kind this kind_b)
		(physics-table this)
		pairs)

	(defmethod :move (dt &optional caller)
		; (. physics :move dt [caller]) -> physics
		;all moved on by dt, and the world's bounds kept as they move and
		;turn, turned again every so many steps as the world was made, if any
		;thing that moves has a body or a sense. The Mover's :flow_fn is run in
		;the env of who asked
		(. (get :mover this) :step dt (ifn caller (penv)))
		(when (> (get :bodied this) 0)
			(if (= (% (get :steps this) (get :every this)) 0) (. (get :collide this) :refile)
				(. (get :collide this) :stale)))
		(def this :steps (inc (get :steps this)))
		this)

	(defmethod :meet (&optional caller)
		; (. physics :meet [caller]) -> physics
		;each two that meet this step handed to the handler of their kinds,
		;or gathered, (:gather), or bounced and shoved apart, the Mover's hit,
		;if neither, off a fixed thing all of the way, the ground a body of
		;the Mover's nothing moves; what a sense has in it only told, or
		;gathered, or kept, (:keep). The sweep itself gathers, keeps and
		;bounces, in VP, (. collide :routes) (:keep) (:bounces): only what a
		;handler is to be told comes back to be told here. Nothing to meet,
		;with no thing that moves of a body or a sense: the fixed never meet
		;each other. A handler is run in the env of who asked, caller, the
		;caller's if not said, (callback), so it sees its own, not these.
		;The other tasks of the node given a turn between pairs,
		;(task-slice): a heap of thousands meeting is many each step
		(setd caller (penv))
		(defq table (get :table this) body_kinds (get :body_kinds this) things (get :things this)
			nk (length (get :names this)) met (get :met this))
		(each (const clear) (get :gathers this))
		(each (lambda ((a b depth way stands))
				;each by its thing, a fixed thing its own number, its body's;
				;and the bodies themselves kept, the handler's first first,
				;for one that asks which part of a thing it was, (:met)
				(bind '(fnc other) (elem-get table (+ (* (elem-get body_kinds a) nk) (elem-get body_kinds b))))
				(cond
					(other (elem-set met 0 b) (elem-set met 1 a)
						(callback fnc caller (elem-get things b) (elem-get things a) (nums-scale way +double_-1) depth stands))
					(:t (elem-set met 0 a) (elem-set met 1 b)
						(callback fnc caller (elem-get things a) (elem-get things b) way depth stands)))
				(task-slice))
			(if (> (get :bodied this) 0) (. (get :collide this) :pairs :nil caller) '()))
		this)

	(defmethod :step (dt)
		; (. physics :step dt) -> physics
		;all moved on by dt, (:move), and each two things that meet handed to
		;the handler of their kinds, (:meet), in the caller's env
		(defq caller (penv))
		(. this :move dt caller)
		(. this :meet caller))

	(defmethod :kind (thing)
		; (. physics :kind thing) -> kind
		(elem-get (get :names this) (elem-get (get :kinds this) thing)))


	(defmethod :body (thing)
		; (. physics :body thing) -> id
		;its body in the Collide
		(elem-get (get :bodies this) thing))

	(defmethod :bound (thing)
		; (. physics :bound thing) -> bound
		(. (get :collide this) :bound (elem-get (get :bodies this) thing)))

	(defmethod :reach (thing)
		; (. physics :reach thing) -> double
		;how far a thing's bound reaches round its middle at most, however
		;it is turned: what a handler gives the Mover's hit of each
		(. (get :collide this) :reach (elem-get (get :bodies this) thing)))

	(defmethod :aabb (thing)
		; (. physics :aabb thing) -> (lo hi)
		;its body's, or of a thing of none all its parts'
		(defq collide (get :collide this))
		(if (defq body (elem-get (get :bodies this) thing)) (. collide :aabb body) (. collide :aabb_owner thing)))

	(defmethod :near (p r &optional mask)
		; (. physics :near p r [mask]) -> ((thing depth way) ...)
		;the things a ball meets, each by its number, a fixed thing the number
		;(:fix) gave: a look that may meet both kinds of thing is told which
		;by its mask
		(physics-things this (. (get :collide this) :near p r mask)))

	(defmethod :within (region p &optional mask sensors turn)
		; (. physics :within region p [mask sensors turn]) -> ((thing depth way) ...)
		(physics-things this (. (get :collide this) :within region p mask sensors turn)))

	(defmethod :view (eye sides far &optional mask sensors p half)
		; (. physics :view eye sides far [mask sensors p half]) -> nums
		;the things an eye sees any of, no further than far and not out past
		;any of the sides, (. collide :view): each thing's number, a fixed
		;thing its own, a thing of several bodies once for each seen; the
		;same nums each time, and where each is from the eye, (:ways)
		(. (get :collide this) :view eye sides far mask sensors (get :things this) p half))

	(defmethod :ways ()
		; (. physics :ways) -> doubles
		;of the last (:view), where each thing it saw is from the eye and how
		;far, four numbers each, in their order: the offset, x y z in the
		;world's units, not of length 1, then its length
		(. (get :collide this) :ways))

	(defmethod :cast (from way far &optional r mask skip)
		; (. physics :cast from way far [r mask skip]) -> :nil | (thing t)
		;skip, if said, not met: a thing that moves, its body and its parts,
		;or a list of things that are fixed, each its own body's number
		(defq world (get :collide this))
		(if (defq hit (. world :cast from way far r mask (if (num? skip) (. world :bodies skip) skip)))
			(list (elem-get (get :things this) (first hit)) (second hit))))
	)

;module
(export-classes '(Physics))
(env-pop)
