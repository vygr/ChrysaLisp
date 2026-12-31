;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Collide, the bodies of a world in a grid of space: what is in a region,
; what a way meets first, and which touch, and which have begun or ended
; touching. A body is only an id, a centre, a bound and a turn: a ball,
; (:sphere r), or a box, (:box hx hy hz) its half sizes, turned by a
; quaternion, lib/math/quaternion.inc, or square to the world; and its
; type, the app's bits of what it is, and its mask, the types it meets.
; Two bodies meet if each is of a type the other's mask has; a sense meets
; what its mask has and is met by nothing. A scan finds the bodies of the
; types its mask has, all if not said, -1. A type or a mask is never 0.
; How it moves and what a touch does are the app's. A touch can be made exact by a function of the app's, its
; true shape.
;
; Each body's box square to the world is kept, made again only as it moves,
; turns or changes, and the app may ask it, (:aabb): two bodies whose boxes
; do not meet do not, the first test of a pair, the cheapest.
;
; A thing of the app's can have many bodies, its owner's, each at its own
; offset from the owner's centre, turned and moved with it, never meeting
; each other: a tight one to collide with, a wide one for what is near it.
; A body may be a sensor, a region that says what is in it and never
; pushes: two sensors do not meet, a ray goes through one, and a sensor's
; touches begun and ended are things come into it and gone out of it.
;
; Each body may have a narrow test, a plugin of the app's: (fn collide a b)
; -> :t | :nil, do two bodies whose bounds meet really touch, the app's own
; exact test of its own shapes, with what it keeps for that, the body's
; shape, (:shape). :nil, the bound is the answer. The depth and the way
; are the bounds', the plugin says only yes or no. A body's bound holds all
; its shape, so the boxes and bounds are still the first tests, and the
; cheap ones.
;
; The touches of a world can be spread over calls, as a world of many
; bodies must: each body is tested every so many calls, (:every), the
; player's every call, a drifting rock every few, staggered by its id so
; each call has its share. A pair is tested when the one of it tested more
; often is due, once, and says how many calls its test stands for, its
; every, so the app scales what it does by it. It is one more cull, in time, on those of
; space, the cells, and of the bounds, the boxes square to the world, the
; bounds, then the narrow tests.
;
; The grid is cells of a size the app gives, kept in a map by their place,
; so it has no edge; a world that wraps, as a field that goes on round,
; gives how far round it is each way, 0 not that way. A body small for a
; cell, its reach no more than half of one, is in the cell of its centre,
; and meets only those of the cells round it; a bigger one is on a list of
; its own, met with all
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/quaternion.inc")
(import "././collections/fmap.inc")
(import "./consts.inc")
(import "./bake.inc")

;the box square to the world a bound is in, do two bounds meet, and the
;pairs of a world whose bounds meet, each body due with those the sweep
;finds it leads: lib/physics/lisp.vp
(ffi (path-to-absolute "./extent") collide-extent)
; (collide-extent bound q [frame]) -> doubles
(ffi (path-to-absolute "./meet") collide-meet)
; (collide-meet ba qa bb qb d) -> :nil | (depth way)
(ffi (path-to-absolute "./pairs") collide-pairs)
;the grid of the broad phase made, and what may be in a box by it, in VP
(ffi (path-to-absolute "./file") collide-file)
; (collide-file grid centres sizes ranks) -> :nil
(ffi (path-to-absolute "./look") collide-look)
; (collide-look grid p half ranks fresh cands) -> cands
;what an eye sees, all of the broad phase's candidates in one go, in VP
(ffi (path-to-absolute "./view") collide-view)
; (collide-view cands eye sides far mask senses centres reaches halfs ranks types wrap things out ways) -> out
;the bodies held turned as what they follow is now, in VP, lib/physics/lisp.vp
(ffi (path-to-absolute "./turns") collide-turns)
;the look of a world, all of its candidates in one go, in VP
(ffi (path-to-absolute "./within") collide-within)
; (collide-within cands region turn extent p mask senses centres sizes reaches ranks types halfs turns turned wrap)
;	-> ((id depth way) ...)
;the cast of a world, all of its candidates in one go, in VP
(ffi (path-to-absolute "./cast") collide-cast)
; (collide-cast cands from way far r mask centres reaches ranks types halfs turns turned wrap) -> :nil | (id t)
; (collide-pairs centres sizes reaches ranks wrap call types owners halfs turns turned hits
;	kinds nk routes gathers things grid kept block movers masks still) -> ((a b depth way stands) ...)

;module
(env-push)

(defun collide-bits (given)
	; (collide-bits given) -> given
	;a type or a mask as given, of a bit at least, never none or 0
	(if (and (num? given) (/= given 0)) given (throw "Collide, a type or a mask, not none or 0 !" given)))

(defq +collide_none (doubles +double_0 +double_0 +double_0)
	;the least a world's width is taken as, of a way it does not wrap
	+collide_width_least (doubles (/ +double_1 (* (n2d 1000000000) (n2d 1000000000)))
		(/ +double_1 (* (n2d 1000000000) (n2d 1000000000))) (/ +double_1 (* (n2d 1000000000) (n2d 1000000000))))
	;the half sizes of a body gone, so no box meets it
	+collide_gone (neg (n2d 1000000000))
	;the most cells a body is filed in, one that covers more is with the
	;wide ones, looked at by every look: past it the filing costs more than
	;the looking, a pull as wide as half a world; the most bodies made or
	;moved one by one that a look takes as they are, more and the grid is
	;made again; the most cells a way of a world whose cells may each have
	;a slot of their own, and the least slots of the grid's table, a power
	;of two
	+collide_wide_cells 125 +collide_fresh_most 64 +collide_count_most 0x100000 +collide_slots_least 1024
	;how many cells long each piece of a cast is
	+collide_cast_cells (n2d 4))

(defun collide-reach (bound)
	; (collide-reach bound) -> double
	;how far from its centre a bound reaches at most, however turned
	(if (eql (first bound) :sphere)
		(second bound)
		(sqrt (nums-dot (defq h (apply (const doubles) (rest bound))) h))))

(defun collide-near-of (d wrap)
	; (collide-near-of d wrap) -> doubles
	;a way from one place to another, the shortest round a world that
	;wraps, in place: each number less the nearest whole of the world's
	;widths, a way it does not wrap, a width of 0, as it is
	(nums-sub d (nums-mul (doubles-quant (nums-div d (nums-max wrap +collide_width_least)) +double_1) wrap) d))

(defun collide-local (q v)
	; (collide-local q v) -> doubles
	;a way of the world as it is to a thing turned by q
	(if q (quat-vec3-rot (quat-conj q) v) v))

(defun collide-world (q v)
	; (collide-world q v) -> doubles
	;a way of a thing turned by q as it is to the world
	(if q (quat-vec3-rot q v) v))

(defun collide-holds (region qr b qb d)
	; (collide-holds region qr b qb d) -> :t | :nil
	;is a bound b turned by qb, d from the middle of a region turned by qr,
	;a bound too, all in it
	(cond
		((eql (first region) :sphere)
			(<= (+ (sqrt (nums-dot d d)) (collide-reach b)) (second region)))
		(:t (defq out :t)
			(each (lambda (h v e) (if (> (+ (abs v) e) h) (setq out :nil)))
				(rest region) (collide-local qr d) (collide-extent b qb qr))
			out)))

(defun collide-slots (grid cells n)
	; (collide-slots grid cells n) -> grid
	;as many slots as twice the bodies it holds, a power of two the cells
	;are hashed to; a slot a cell if the world wraps every way and has no
	;more cells than that
	(defq slots +collide_slots_least)
	(while (< slots (* 2 n)) (setq slots (* slots 2)))
	(elem-set (elem-get grid +grid_dims) +grid_dim_slots (if (and cells (<= cells slots)) cells slots))
	grid)

(defun collide-broad (collide all)
	; (collide-broad collide all) -> grid
	;the grid of the broad phase, made again if it is old, in VP,
	;collide-file: the bodies were moved in place, (:refile) (:stale), or
	;more were made or moved one by one than a look takes as fresh; or, the
	;sweep's, all, every time, as every body must be in it where it is.
	;With still bodies, (:add_shape) :still, it holds only the rest, and
	;the still ones are in a grid of their own, (:broad_still), made again
	;only as more are made or moved than go with its wide ones; one let go of is not taken again till
	;then, as that grid still has its number
	(defq grid (get :broad collide) still_n (get :still_n collide) dirty_still (get :dirty_still collide))
	(when (or all dirty_still (get :dirty collide))
		(defq centres (get :flat_centres collide))
		(elem-set (elem-get grid +grid_dims) +grid_dim_holds (if (> still_n 0) +grid_holds_moving +grid_holds_all))
		(collide-file (collide-slots grid (get :direct collide) (- (length centres) still_n))
			(def collide :flat (if (empty? centres) (doubles) (apply (const cat) centres)))
			(get :flat_sizes collide) (get :flat_ranks collide))
		(clear (get :fresh collide))
		(def collide :dirty :nil))
	(when dirty_still
		(collide-file (collide-slots (get :broad_still collide) (get :direct collide) still_n)
			(get :flat collide) (get :flat_sizes collide) (get :flat_ranks collide))
		(defq free (get :free collide))
		(each (# (push free %0)) (get :free_still collide))
		(clear (get :free_still collide))
		(def collide :dirty_still :nil :still_new 0))
	grid)

(defun collide-cands (this p half)
	; (collide-cands collide p half) -> nums
	;the bodies that may be in a box square to the world, p its centre and
	;half its half sizes, by the grid, and the grid of the still ones if
	;there are any, collide-look
	(defq ranks (get :flat_ranks this)
		cands (collide-look (collide-broad this :nil) p half ranks (get :fresh this) (get :cands this)))
	(if (> (get :still_n this) 0)
		(cat cands (collide-look (get :broad_still this) p half ranks (const (nums)) (get :cands_still this)))
		cands))

(defun collide-after (turn fit)
	; (collide-after turn fit) -> :nil | quaternion
	;a turn of its own, fit, after another, either :nil for none
	(cond ((not fit) turn) ((not turn) fit) ((quat-mul turn fit))))

(defun collide-fresh (this id)
	; (collide-fresh collide id)
	;a body the grid does not have where it is: a look takes it as it is,
	;till there are too many, then the grid is made again
	(cond
		((or (get :dirty this) (find id (defq fresh (get :fresh this)))))
		((> (length (push fresh id)) +collide_fresh_most) (def this :dirty :t))))

(defun collide-still (this id)
	; (collide-still collide id)
	;a still body the still grid does not have where it is, put with the
	;wide ones of it, which every look and every body due has, till there
	;are too many, or no grid yet, then that grid is made again. Making it
	;is of every still one, so never for one: a wreck opening puts dozens
	;in and looks about each
	(defq grid (get :broad_still this) wide (elem-get grid +grid_wide))
	(cond
		((or (get :dirty_still this) (find id wide)))
		((or (empty? (elem-get grid +grid_flags)) (>= (get :still_new this) +collide_fresh_most)) (def this :dirty_still :t))
		(:t (def this :still_new (inc (get :still_new this))) (push wide id))))

(defun collide-body (this centre bound type sensor turn mask)
	; (collide-body collide centre bound type sensor turn mask) -> id
	;a body made, (:add), not yet filed for the sweep: what makes it files
	;it the once, (:reflat), when all of it is said
	(defq id (if (nempty? (get :free this)) (pop (get :free this))
			(each (# (push (get %0 this) :nil))
				'(:centres :bounds :turns :extents :types :masks :owners :offsets :sensors :stills :narrows :shapes :everys :fits :srcs :bases :kept :held_at))
			(dec (length (get :centres this)))))
	(elem-set (get :centres this) id centre)
	(elem-set (get :bounds this) id bound)
	(elem-set (get :turns this) id turn)
	(elem-set (get :extents this) id (collide-extent bound turn))
	(elem-set (get :types this) id (collide-bits type))
	(elem-set (get :masks this) id (collide-bits (ifn mask +collide_all)))
	(elem-set (get :sensors this) id sensor)
	(elem-set (get :stills this) id :nil)
	(elem-set (get :narrows this) id :nil)
	(elem-set (get :shapes this) id :nil)
	(elem-set (get :everys this) id (get :every this))
	id)

(defun collide-held (this id held)
	; (collide-held collide id held)
	;a body among those turned as it refiles, :t, or not, :nil: each held
	;one awake, where it is in them kept, so it comes and goes at once
	(defq at (get :held_at this) i (elem-get at id))
	(cond
		((and held (not i))
			(elem-set at id (length (get :held this)))
			(push (get :held this) id))
		((and i (not held))
			(defq ids (get :held this) moved (last ids))
			(elem-set ids i moved)
			(elem-set at moved i)
			(pop ids)
			(elem-set at id :nil))))

(defun collide-rank (this id)
	; (collide-rank collide id) -> num
	;a body's rank: a leads b, its being due testing the pair, if a's is
	;the less: a sensor first, then the one tested more often, then a big
	;one, then the less; a still one last of all, never due, as the one it
	;meets leads
	(+ (<< (+ (<< (+ (<< (+ (if (elem-get (get :stills this) id) 2 0)
			(if (elem-get (get :sensors this) id) 0 1)) +collide_every_bits)
			(min (elem-get (get :everys this) id) +collide_every_most)) 1)
		(if (. this :big? id) 0 1)) +collide_id_bits) id))

(defun collide-attach (this owner centre offset bound type sensor turn fit mask)
	; (collide-attach collide owner centre offset bound type sensor turn fit mask) -> id
	;a body of an owner made, (:attach), not yet filed for the sweep
	(defq id (collide-body this (if offset (nums-add centre (collide-world turn offset)) centre) bound type sensor
		(collide-after turn fit) mask))
	(elem-set (get :owners this) id owner)
	(elem-set (get :offsets this) id (if offset (cat offset)))
	(elem-set (get :fits this) id fit)
	(if turn (. (get :owner_turns this) :insert owner turn))
	(defq owned (get :owned this) ids (get :owner_ids this))
	(push (. owned :memoize owner (const list)) id)
	(unless (. ids :find owner) (. ids :insert owner (def this :owner_next (inc (get :owner_next this)))))
	id)

(defclass Collide (cell &optional wrap) :nil
	; (Collide cell [wrap]) -> collide
	;a world with a grid of cells so big, round so far each way if it wraps
	(def this :cell cell :wrap (ifn wrap +collide_none) :free (list)
		:owned (Fmap 31)
		;the broad phase, a grid of cells the bodies are filed in, each in
		;every cell its box square to the world covers, all of it in VP,
		;lib/physics/lisp.vp: made in one go, collide-file, by the sweep each
		;time, and by a look if it is old, :dirty; the bodies made or moved
		;one by one since, :fresh, that a look takes as they are; what a look
		;finds, reused; and the centres as one doubles, as it was made of
		:dirty :t :fresh (nums) :cands (nums) :flat (doubles)
		;how many still bodies, is their grid old, and those of them let go
		;of, not taken again till it is made again
		:still_n 0 :still_new 0 :dirty_still :nil :free_still (list) :cands_still (nums)
		;what the last view saw, (:view), and where each is, reused
		:seen (nums) :seen_ways (doubles)
		;each body's nums of what it meets, kept by the sweep, (:keep), :nil
		;one that is not kept
		:kept (list)
		;a Mover's own and each body's body of it, of a world whose sweep
		;bounces what meets with no handler, (:bounces), :nil none
		:bounce_block :nil :bounce_boxes :nil :bounce_movers :nil
		;each body's centre, bound, turn, the half sizes of its box square to
		;the world, type, mask, owner, offset from it, is it a sensor, and is
		;it still, one that never moves of itself, so never due, (:add_shape)
		:centres (list) :bounds (list) :turns (list) :extents (list) :types (list) :masks (list)
		:owners (list) :offsets (list) :sensors (list) :stills (list) :narrows (list) :shapes (list) :everys (list)
		;each part's own turn in its owner, its fit, :nil none, and each
		;owner's turn; each body's held turn, what it follows, :nil none, and
		;the numbers of those held
		:fits (list) :owner_turns (Fmap 31) :srcs (list) :held (nums) :held_at (list) :bases (list)
		;how many calls apart a new body is tested, and the calls so far
		:every 1 :call 0
		;for the native pairs, collide-pairs: each body's centre, held, and
		;the half sizes of its box square to the world, flat, three a body;
		;its reach if it is a ball, -1 if not,
		;and how far its bound reaches round its middle, (:reach); its rank, which leads; its
		;type and mask, 0 one gone; its owner's number, 0 none; a box's half
		;sizes, three; its turn, four, and is it turned; and what the sweep
		;finds, reused
		:flat_centres (list) :flat_sizes (doubles) :flat_reaches (doubles) :flat_rounds (doubles) :flat_ranks (nums)
		:flat_types (nums) :flat_masks (nums) :flat_owners (nums) :flat_halfs (doubles) :flat_turns (doubles) :flat_turned (nums)
		:hits (nums) :owner_ids (Fmap 31) :owner_next 0
		;the routes of a world of kinds, (:routes): each body's kind, how
		;many kinds, 0 none, where a pair of two kinds goes, the nums of
		;those gathered, and each body's thing
		:route_kinds (nums) :route_nk 0 :routes (nums) :route_gathers (list) :route_things (nums))
	;the grid, a +grid: its cell; its dims, a +grid_dim; then its own. The
	;cells of a world that wraps every way, :direct, :nil one that does not
	(bind '(nx ny nz) (map (lambda (w) (if (> w +double_0) (max 1 (n2i (/ w cell))) 0)) (get :wrap this)))
	(def this :direct (and (> nx 0) (> ny 0) (> nz 0) (<= (max nx ny nz) +collide_count_most) (* nx ny nz)))
	;the last look none yet, and which it holds
	(def this :broad (list (doubles cell) (nums nx ny nz +collide_slots_least +collide_wide_cells 0 +grid_holds_all)
			(nums) (nums) (nums) (nums) (nums) (nums) (nums))
		:broad_still (list (doubles cell) (nums nx ny nz +collide_slots_least +collide_wide_cells 0 +grid_holds_still)
			(nums) (nums) (nums) (nums) (nums) (nums) (nums)))

	(defmethod :reflat (id)
		; (. collide :reflat id) -> collide
		;a body's centre and half sizes for the native sweep as they are now,
		;one gone no box meets
		(defq src (get :flat_centres this) sizes (get :flat_sizes this) reaches (get :flat_reaches this)
			rounds (get :flat_rounds this)
			ranks (get :flat_ranks this) types (get :flat_types this) masks (get :flat_masks this) owners (get :flat_owners this)
			halfs (get :flat_halfs this) turns (get :flat_turns this) turned (get :flat_turned this)
			c (elem-get (get :centres this) id) e (elem-get (get :extents this) id)
			bound (elem-get (get :bounds this) id) turn (elem-get (get :turns this) id)
			owner (elem-get (get :owners this) id))
		(while (<= (length src) id)
			(push src +collide_none)
			(push sizes +collide_gone +collide_gone +collide_gone)
			(push reaches +double_-1)
			(push rounds +double_0)
			(push ranks 0)
			(push types 0)
			(push masks 0)
			(push owners 0)
			(push halfs +double_0 +double_0 +double_0)
			(push turns +double_1 +double_0 +double_0 +double_0)
			(push turned 0))
		(elem-set types id (if c (elem-get (get :types this) id) 0))
		(elem-set masks id (if c (elem-get (get :masks this) id) 0))
		(elem-set owners id (if (and c owner) (. (get :owner_ids this) :find owner) 0))
		(each! (lambda (v) (elem-set halfs (+ (* id 3) (!)) v))
			(list (if (and c (eql (first bound) :box)) (apply (const doubles) (rest bound)) +collide_none)))
		(each! (lambda (v) (elem-set turns (+ (* id 4) (!)) v))
			(list (if (and c turn) turn (const (doubles +double_1 +double_0 +double_0 +double_0)))))
		(elem-set turned id (if (and c turn) 1 0))
		(elem-set src id (ifn c +collide_none))
		(elem-set reaches id (if (and c (eql (first bound) :sphere)) (second bound) +double_-1))
		(elem-set rounds id (if c (collide-reach bound) +double_0))
		;its rank, (collide-rank), one gone none
		(elem-set ranks id (if c (collide-rank this id) 0))
		(each! (lambda (v) (elem-set sizes (+ (* id 3) (!)) (if c v +collide_gone))) (list (ifn e +collide_none)))
		;what the grid has of it is old: a look takes it as fresh, till there
		;are too many, then the grid is; a still one goes with the wide ones
		;of the still grid so, (collide-still)
		(if (elem-get (get :stills this) id) (collide-still this id) (collide-fresh this id))
		this)

	(defmethod :still (id still)
		; (. collide :still id still) -> collide
		;a body still from now, :t, asleep, or not, :nil, woken, where it
		;is: its rank so, (collide-rank), each grid passing over one it no
		;longer holds. One gone to sleep is looked at by every body due
		;with the wide ones of the still grid, till there are too many, then
		;that grid is made again; one woken a look takes as fresh, and is in
		;the grid as the next sweep makes it again
		(defq stills (get :stills this) still (if still :t :nil))
		(when (and (elem-get (get :centres this) id) (nql still (elem-get stills id)))
			(elem-set stills id still)
			;a held one asleep not turned as the world refiles, nor did what
			;it follows turn; woken, turned as that is now, and so on
			(when (elem-get (get :srcs this) id)
				(collide-held this id (not still))
				(unless still (. this :turn_held (nums id))))
			(elem-set (get :flat_ranks this) id (collide-rank this id))
			(cond
				(still
					;the first still one, the grid that held all holds the rest
					(if (= (get :still_n this) 0) (def this :dirty :t))
					(def this :still_n (inc (get :still_n this)))
					(collide-still this id))
				(:t (def this :still_n (dec (get :still_n this)))
					(collide-fresh this id))))
		this)

	(defmethod :big? (id)
		; (. collide :big? id) -> :t | :nil
		;does a body reach more than half a cell: a big one leads a pair
		;with a small one tested as often, by its rank
		(> (elem-get (get :flat_rounds this) id) (* (get :cell this) +double_1/2)))

	(defmethod :reach (id)
		; (. collide :reach id) -> double
		;how far from its centre a body's bound reaches at most, however
		;turned, kept as it is shaped, (collide-reach) of its bound
		(elem-get (get :flat_rounds this) id))

	(defmethod :add (centre bound type &optional sensor turn mask)
		; (. collide :add centre bound type [sensor turn mask]) -> id
		;a body, its centre, its bound, (:sphere r) or (:box hx hy hz), its
		;type; is it a sensor, a box's turn, a quaternion, square to the
		;world if not said, and its mask, the types it meets, all if not
		;said, -1. The centre is held, not copied: an app may move it in
		;place, then (:refile)
		(. this :reflat (defq id (collide-body this centre bound type sensor turn mask)))
		id)

	(defmethod :attach (owner centre offset bound type &optional sensor turn fit mask)
		; (. collide :attach owner centre offset bound type [sensor turn fit mask]) -> id
		;a body of an owner, the app's, whose centre is centre and turn turn,
		;so far from it, turned with it; moved with it, (:move_owner), never
		;meeting its others; a box of a turn of its own in the owner, fit, as
		;(bound-bake) gives, after the owner's. Of no offset, :nil, its centre
		;is the owner's, held as it is
		(. this :reflat (defq id (collide-attach this owner centre offset bound type sensor turn fit mask)))
		id)

	(defmethod :remove (id)
		; (. collide :remove id) -> collide
		(when (defq owner (elem-get (get :owners this) id))
			(defq l (. (get :owned this) :find owner))
			(elem-erase l (find id l))
			(if (empty? l) (. (get :owned this) :erase owner)))
		(defq still (elem-get (get :stills this) id))
		(collide-held this id :nil)
		(each (# (elem-set (get %0 this) id :nil)) '(:centres :turns :extents :owners :offsets :sensors :stills :narrows :shapes :everys :fits :srcs :bases :kept))
		(. this :reflat id)
		;a still one's number not taken again till its grid is made again
		(cond
			(still (def this :still_n (dec (get :still_n this)))
				(push (get :free_still this) id))
			((push (get :free this) id)))
		this)

	(defmethod :detach (owner)
		; (. collide :detach owner) -> collide
		;all the bodies of an owner gone
		(if (defq l (. (get :owned this) :find owner)) (each (# (. this :remove %0)) (cat l)))
		this)

	(defmethod :bodies (owner)
		; (. collide :bodies owner) -> (id ...)
		(ifn (. (get :owned this) :find owner) (list)))

	(defmethod :owner (id)
		; (. collide :owner id) -> :nil | owner
		(elem-get (get :owners this) id))

	(defmethod :sensor? (id)
		; (. collide :sensor? id) -> :t | :nil
		(elem-get (get :sensors this) id))

	(defmethod :move (id centre)
		; (. collide :move id centre) -> collide
		;a body moved, its centre now that one, held
		(elem-set (get :centres this) id centre)
		(. this :reflat id))

	(defmethod :refile ()
		; (. collide :refile) -> collide
		;after bodies were moved in place: each body held and awake turned
		;as what it follows is now, (:hold) (:still), and the grid old,
		;(:stale)
		(. this :turn_held (get :held this))
		(def this :dirty :t)
		this)

	(defmethod :stale ()
		; (. collide :stale) -> collide
		;bodies were moved in place: the grid of the broad phase is old, and
		;is made again before the next look. The sweep makes it every time
		(def this :dirty :t)
		this)

	(defmethod :hold (id src &optional fit offset)
		; (. collide :hold id src [fit offset]) -> collide
		;a body turned as the thing it follows is, src a doubles whose last
		;four are its quaternion, held as it is, as a Mover's spin is: what
		;turns it turns the body, the world keeping its box square to the
		;world as it refiles; fit a turn of its own after it, as
		;(bound-bake) gives; and offset, of a bound whose middle is not the
		;thing's, where it is in the thing, its centre then the thing's place,
		;held, and that turned as the thing is. One still is turned once
		;here, and again as it wakes, (:still)
		(elem-set (get :srcs this) id src)
		(elem-set (get :fits this) id fit)
		(elem-set (get :turns this) id (doubles +double_1 +double_0 +double_0 +double_0))
		(when offset
			(defq centres (get :centres this))
			(elem-set (get :bases this) id (elem-get centres id))
			(elem-set centres id (cat (elem-get centres id)))
			(elem-set (get :offsets this) id (cat offset)))
		(collide-held this id (not (elem-get (get :stills this) id)))
		(. this :reflat id)
		(. this :turn_held (nums id)))

	(defmethod :turn_held (ids)
		; (. collide :turn_held ids) -> collide
		;the bodies held of those numbers turned as what they follow is now
		(if (nempty? ids)
			(collide-turns ids (get :srcs this) (get :fits this) (get :bounds this) (get :turns this)
				(get :extents this) (get :flat_turns this) (get :flat_sizes this)
				(get :offsets this) (get :bases this) (get :centres this)))
		this)

	(defmethod :bake (verts &optional stride)
		; (. collide :bake verts [stride]) -> shape
		;the shape of a mesh, its bound baked the once, (bound-bake), to give
		;each thing of it, (:add_shape); stride the numbers of a vertex, its
		;x y z first, 3 if not said
		(bound-bake verts stride))

	(defmethod :add_shape (owner place shape &rest props)
		; (. collide :add_shape owner place shape :type t [:scale s :spin spin :turn q :mask m :sensor :t :still :t]) -> id
		;a thing of a shape, (:bake), its body an owner's, at its place,
		;held: its bound the shape's, scaled by :scale, 1 if not said; turned
		;as :spin is, a Mover's spin held, (:hold), a box or a bound off the
		;thing's middle, or by :turn, still, or not at all; its :type, its
		;:mask, all if not said, is it a :sensor, as (:add), and is it :still,
		;never moving of itself, so never due in the sweep, what it meets
		;leading the pair, and two still ones never meeting. The world
		;keeps its bound and its box square to the world from then on. A
		;shape may be a bound alone, (:sphere r) or (:box hx hy hz), about
		;the thing's place, not turned in it
		(defq scale +double_1 spin :nil turn :nil type :nil mask :nil sensor :nil still :nil)
		(if (sym? (first shape)) (setq shape (list (const (doubles +double_0 +double_0 +double_0)) :nil shape)))
		(each (lambda ((key val))
				(case key
					(:scale (setq scale val))
					(:spin (setq spin val))
					(:turn (setq turn val))
					(:type (setq type val))
					(:mask (setq mask val))
					(:sensor (setq sensor val))
					(:still (setq still val))))
			(partition props 2))
		(bind '(mid fit bound) shape)
		(defq off (nums-scale mid scale) bound (cat (list (first bound)) (map! (# (* %0 scale)) (list bound) 1 -1))
			off (if (> (nums-dot off off) +double_0) off))
		;a ball about the thing's middle is the same however it is turned,
		;and is not held; filed the once, all of it said
		(defq held (and spin (or off (eql (first bound) :box)))
			id (if held (collide-attach this owner place :nil bound type sensor :nil :nil mask)
				(collide-attach this owner place off bound type sensor turn fit mask)))
		(when still
			(elem-set (get :stills this) id :t)
			(def this :still_n (inc (get :still_n this))))
		(if held (. this :hold id spin fit off) (. this :reflat id))
		id)

	(defmethod :turn (id turn)
		; (. collide :turn id turn) -> collide
		;a body turned, a quaternion, or square to the world, :nil
		(elem-set (get :turns this) id turn)
		(elem-set (get :extents this) id (collide-extent (elem-get (get :bounds this) id) turn))
		(. this :reflat id))

	(defmethod :move_owner (owner centre &optional turn)
		; (. collide :move_owner owner centre [turn]) -> collide
		;an owner moved, and turned if said, all its bodies with it, each at
		;its offset turned as the owner is, and each its fit after the owner's
		(defq offsets (get :offsets this) fits (get :fits this) turns (get :owner_turns this))
		(if turn (. turns :insert owner turn) (setq turn (. turns :find owner)))
		(each (lambda (id)
				(if turn (. this :turn id (collide-after turn (elem-get fits id))))
				(. this :move id (if (defq offset (elem-get offsets id))
					(nums-add centre (collide-world turn offset)) centre)))
			(. this :bodies owner))
		this)

	(defmethod :narrow (id fnc &optional shape)
		; (. collide :narrow id fnc [shape]) -> collide
		;a body's narrow test, (fnc collide a b) -> :t | :nil, the app's own,
		;and what it keeps for it, its shape; :nil, the bound is the answer
		(elem-set (get :narrows this) id fnc)
		(elem-set (get :shapes this) id shape)
		this)

	(defmethod :every (id n)
		; (. collide :every id n) -> collide
		;a body tested every n calls of :pairs, 1 each call
		(elem-set (get :everys this) id n)
		(. this :reflat id))

	(defmethod :mask (id mask)
		; (. collide :mask id mask) -> collide
		;a body of another mask from now, the types it meets
		(elem-set (get :masks this) id (collide-bits mask))
		(. this :reflat id))

	(defmethod :every_new (n)
		; (. collide :every_new n) -> collide
		;bodies added from now tested every n calls
		(def this :every n)
		this)

	(defmethod :shape (id)
		; (. collide :shape id) -> :nil | shape
		(elem-get (get :shapes this) id))

	(defmethod :exact? (a b &optional caller)
		; (. collide :exact? a b [caller]) -> :t | :nil
		;do two bodies whose bounds meet really touch: the first's narrow test
		;says, else the second's, else yes. A test is run in the env of who
		;asked, (callback), so it sees its own names, not these
		(setd caller (penv))
		(cond
			((defq fnc (elem-get (get :narrows this) a)) (callback fnc caller this a b))
			((defq fnc (elem-get (get :narrows this) b)) (callback fnc caller this a b))
			(:t)))

	(defmethod :reshape (id bound)
		; (. collide :reshape id bound) -> collide
		(elem-set (get :bounds this) id bound)
		(elem-set (get :extents this) id (collide-extent bound (elem-get (get :turns this) id)))
		(. this :reflat id))

	(defmethod :centre (id)
		; (. collide :centre id) -> :nil | doubles
		(elem-get (get :centres this) id))

	(defmethod :bound (id)
		; (. collide :bound id) -> :nil | bound
		(elem-get (get :bounds this) id))

	(defmethod :turned (id)
		; (. collide :turned id) -> :nil | quaternion
		(elem-get (get :turns this) id))

	(defmethod :aabb (id)
		; (. collide :aabb id) -> (lo hi)
		;the box square to the world a body is in, its least and most corners
		(defq c (elem-get (get :centres this) id) e (elem-get (get :extents this) id))
		(list (nums-sub c e) (nums-add c e)))

	(defmethod :aabb_owner (owner)
		; (. collide :aabb_owner owner) -> :nil | (lo hi)
		;the box square to the world all an owner's bodies are in
		(when (nempty? (defq ids (. this :bodies owner)))
			(reduce (lambda (box id)
					(bind '(lo hi) (. this :aabb id))
					(list (nums-min (first box) lo) (nums-max (second box) hi)))
				ids (. this :aabb (first ids)))))

	(defmethod :apart (a b)
		; (. collide :apart a b) -> doubles
		;the way from one place to another, the shortest round the world
		(collide-near-of (nums-sub b a) (get :wrap this)))

	(defmethod :within (region p &optional mask sensors turn)
		; (. collide :within region p [mask sensors turn]) -> ((id depth way) ...)
		;the bodies a region meets, a bound at a place turned by turn, of
		;those of a type mask has, all if not said, -1, and not
		;sensors unless asked: each how deep, and the way from the place to
		;it. What a buoy has near it, what a blast reaches. All in VP: the
		;broad phase gives the few that may, collide-look, those in the cells
		;of the grid the region's box covers; then the boxes square to the
		;world and the bounds, collide-within
		(defq extent (collide-extent region turn))
		(collide-within (collide-cands this p extent)
			region turn extent p (collide-bits (ifn mask +collide_all)) sensors
			(get :flat_centres this) (get :flat_sizes this) (get :flat_reaches this) (get :flat_ranks this)
			(get :flat_types this) (get :flat_halfs this) (get :flat_turns this) (get :flat_turned this)
			(get :wrap this)))

	(defmethod :view (eye sides far &optional mask sensors things p half)
		; (. collide :view eye sides far [mask sensors things p half]) -> nums
		;the bodies an eye sees any of, each as far as it reaches, a ball its
		;reach, a box to its corner: no further than far, if over 0, and not
		;out past any of the sides, as (frustum-sides) gives them, or a doubles,
		;three numbers each, the way in
		;of a plane through the eye, of length 1; of those of a type mask
		;has, all if not said, -1, and not sensors unless asked. Each
		;body's number, or its thing's, of things, a nums, if given; the same
		;nums each time, and where each is from the eye and how far, four
		;numbers, (:ways). All in VP: the broad phase gives those in the cells of the
		;grid a box round all that is no further than far covers, or the box
		;given, p its middle and half its half sizes, of a view that is less
		;of it, collide-look; then each against the view, collide-view
		(defq far_out (if (> far +double_0) far (neg +collide_gone)))
		(collide-view (collide-cands this (ifn p eye) (ifn half (doubles far_out far_out far_out)))
			eye (if (nums? sides) sides (apply (const cat) sides)) far (collide-bits (ifn mask +collide_all)) sensors (get :flat_centres this) (get :flat_reaches this) (get :flat_halfs this)
			(get :flat_ranks this) (get :flat_types this) (get :wrap this) things (get :seen this) (get :seen_ways this)))

	(defmethod :ways ()
		; (. collide :ways) -> doubles
		;of the last (:view), where each body it saw is from the eye, round
		;the world, and how far, four numbers each, in their order: the
		;offset, x y z, not of length 1, then its length
		(get :seen_ways this))

	(defmethod :keep (id)
		; (. collide :keep id) -> nums
		;what a sense has in it kept from now, a volume whose contents are
		;always to hand: the nums given holds the bodies in it, their things
		;in a world of kinds, lib/physics/world.inc, as of the last call of
		;(:pairs) it was due, (:every); the sweep itself empties and fills
		;it, in VP, whatever else is done with its pairs. The same nums if
		;asked again; a sense gone, its nums is left as it was
		(unless (defq held (elem-get (get :kept this) id)) (elem-set (get :kept this) id (setq held (nums))))
		held)

	(defmethod :holds? (region p id &optional turn)
		; (. collide :holds? region p id [turn]) -> :t | :nil
		;is a body all in a region, a bound at a place turned by turn, not
		;only met by it
		(collide-holds region turn (elem-get (get :bounds this) id) (elem-get (get :turns this) id)
			(collide-near-of (nums-sub (elem-get (get :centres this) id) p) (get :wrap this))))

	(defmethod :near (p r &optional mask)
		; (. collide :near p r [mask]) -> ((id depth way) ...)
		;the bodies a ball of r at a place meets, :within
		(. this :within (list :sphere r) p mask))

	(defmethod :cast (from way far &optional r mask skip)
		; (. collide :cast from way far [r mask skip]) -> :nil | (id t)
		;what a ball of r, 0 if not said, going a way of length 1 from a place
		;meets first, no further than far, and how far along: a ray, or a
		;thing of a size swept along it, of those of a type mask has, all if
		;not said, -1. Sensors it passes through, and the bodies of skip, a
		;list of their numbers, (:bodies), if said: the one that casts, from
		;inside itself, or one a shot has gone through. In pieces of the way, the
		;nearest first, each +collide_cast_cells long: the broad phase gives
		;those in the cells of the grid a box round the piece covers,
		;collide-look, and their bounds are met in VP, collide-cast; done at
		;the first piece the best yet is met in, as what is met nearer is
		;in a piece before it
		(defq r (ifn r +double_0) mask (collide-bits (ifn mask +collide_all)) piece (* (get :cell this) +collide_cast_cells)
			across (nums-abs way) grow (doubles r r r) best :nil at +double_0
			ranks (get :flat_ranks this))
		(while (< at far)
			(defq end (min far (+ at piece)) half (* (- end at) +double_1/2)
				cands (collide-cands this (nums-add from (nums-scale way (+ at half)))
					(nums-add (nums-scale across half) grow))
				hit (collide-cast (progn
						(each (lambda (id) (while (defq i (find id cands))
							(setq cands (cat (slice cands 0 i) (slice cands (inc i) -1))))) (ifn skip '()))
						cands)
					from way (if best (second best) far) r mask (get :flat_centres this) (get :flat_reaches this)
					ranks (get :flat_types this) (get :flat_halfs this) (get :flat_turns this) (get :flat_turned this)
					(get :wrap this)))
			(if hit (setq best hit))
			(setq at (if (and best (<= (second best) end)) far end)))
		best)

	(defmethod :pairs (&optional narrow_fn caller)
		; (. collide :pairs [narrow_fn caller]) -> ((a b depth way stands) ...)
		;the bodies that touch, of the pairs whose leader is due this call,
		;by their ranks, each pair once, a the less, how deep, the way from a to b,
		;and how many calls its test stands for, its leader's :every; of
		;those that may meet: each of a type the other's mask has, a sense's
		;alone, not of one owner, not both sensors. The grid of the broad phase made of
		;the bodies as they are, collide-file; then each body due, the bodies
		;in its own cells of the grid and the wide ones, those it leads whose
		;boxes square to the world meet its, then their bounds, all in VP,
		;collide-pairs; then their narrow tests, (:exact?), and (narrow_fn
		;collide a b depth way) -> :nil | (depth way), of all pairs, if
		;given, both run in the env of who asked. The next call after
		(setd caller (penv))
		(defq grid (collide-broad this :t)
			out (collide-pairs (get :flat this) (get :flat_sizes this)
				(get :flat_reaches this) (get :flat_ranks this) (get :wrap this) (get :call this)
				(get :flat_types this) (get :flat_owners this) (get :flat_halfs this) (get :flat_turns this)
				(get :flat_turned this) (get :hits this)
				(get :route_kinds this) (get :route_nk this) (get :routes this) (get :route_gathers this)
				(get :route_things this) grid (get :kept this) (get :bounce_block this) (get :bounce_movers this)
				(get :flat_masks this) (if (> (get :still_n this) 0) (get :broad_still this)) (get :bounce_boxes this))
			narrows (get :narrows this))
		(def this :call (inc (get :call this)))
		(if (or narrow_fn (some (const identity) narrows))
			(reduce (lambda (kept (a b depth way stands))
					(and (or (nor (elem-get narrows a) (elem-get narrows b)) (. this :exact? a b caller))
						(defq m (if narrow_fn (callback narrow_fn caller this a b depth way) (list depth way)))
						(push kept (list a b (first m) (second m) stands)))
					kept)
				out (list))
			out))

	(defmethod :routes (kinds nk routes gathers things)
		; (. collide :routes kinds nk routes gathers things) -> collide
		;a world of kinds, lib/physics/world.inc, has some pairs gathered,
		;not listed, by the sweep itself: kinds a nums, each body's kind, of
		;nk kinds, 0 for none; routes nk by nk, by the kinds of a pair's
		;lesser and greater body, a +route, lib/physics/consts.inc:
		;+route_none one that (:pairs) lists, or lets go of if it is of a
		;sense, +route_told one it lists that has a handler, else from
		;+route_gather on, which nums of gathers and is it the other way
		;round; to that nums go three numbers a pair, the things of the two,
		;of things, each body's, and how many calls the pair stands for. No
		;list is made of one gathered, nor is its narrow test asked. The
		;kinds and things at the least as many as the bodies
		(def this :route_kinds kinds :route_nk nk :routes routes :route_gathers gathers :route_things things)
		this)

	(defmethod :bounces (block movers)
		; (. collide :bounces block movers) -> collide
		;a world of kinds with a Mover, lib/physics/world.inc, has the sweep
		;itself bounce and shove apart each two that meet of +route_none,
		;no handler nor gather of their kinds, neither a sense: the Mover's
		;hit, (. mover :hit), in VP, no list made of them nor any Lisp run.
		;block the Mover's own, (. mover :block), movers a nums, each body's
		;body of the Mover, as many as the bodies at the least. A narrow test
		;is not asked of them
		(def this :bounce_block block :bounce_movers movers)
		this)

	(defmethod :boxes (places rules ground)
		; (. collide :boxes places rules ground) -> collide
		;and has it kick apart at their corners each two that meet of a route
		;of boxes, (. physics :boxes), the Mover's (:boxes), in VP: places the
		;Mover's, a list; rules a doubles, a +box_rule each; ground a nums of
		;one, the Mover's body that stands for what is fixed. A route of one
		;is from +route_boxes down, which rule and is it the other way round
		(def this :bounce_boxes (list places rules ground))
		this))

;module
(export-classes '(Collide))
(export-symbols
	'(collide-bits collide-after collide-reach collide-near-of collide-local collide-world collide-holds))
(env-pop)
