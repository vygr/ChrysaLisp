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
;	(defq rock (. world :add :rock place rock_shape :scale 3.0 :drift vel :tumble :t :mass 27.0))
;	(. world :on :rock :ship (lambda (rock ship way depth) ...))
;	(. world :step dt)
;
; A static environment is fixed things, in groups, a chunk of it made as
; it is wanted and let go of together:
;
;	(. world :fix chunk :stone place stone_shape :scale 2.0 :turn q)
;	(. world :unfix chunk)
;
; and looks when it wants, by the things' numbers: (:near) (:within)
; (:cast) give the things met, (:aabb) (:bound) (:kind) of each, and the
; Mover and the Collide themselves, (:mover) (:collide), for all else
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./move.inc")
(import "./collide.inc")

;module
(env-push)

(defun physics-things (physics met)
	; (physics-things physics met) -> ((thing depth way all) ...)
	;what the Collide met, by the things it is of
	(defq owners (get :owners (get :collide physics)))
	(map (lambda ((id &rest more)) (cat (list (elem-get owners id)) more)) met))

(defun physics-table (physics)
	; (physics-table physics)
	;the handlers by the numbers of their two kinds, each way round, (fnc
	;swap), swap if its kinds are the other way about
	(defq names (get :names physics) nk (length names) table (list))
	(times (* nk nk) (push table :nil))
	(each (lambda ((ka kb fnc))
			(defq a (find ka names) b (find kb names))
			(when (and a b)
				(elem-set table (+ (* b nk) a) (if fnc (list fnc :t)))
				(elem-set table (+ (* a nk) b) (if fnc (list fnc :nil)))))
		(get :handlers physics))
	(def physics :table table))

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

(defun physics-body-kind (physics body k)
	; (physics-body-kind physics body k)
	;what kind a body of the Collide is of, by its number, a thing's, a
	;sense's or a fixed thing's
	(defq body_kinds (get :body_kinds physics))
	(while (<= (length body_kinds) body) (push body_kinds 0))
	(elem-set body_kinds body k))

(defun physics-body (physics thing)
	; (physics-body physics thing) -> id
	;a thing's body in the Collide made, of its shape, so big, as it is
	;turned, its number kept and what kind it is
	(bind '(shape scale mask turn follow) (elem-get (get :forms physics) thing))
	(defq mover (get :mover physics) spin (ifn follow (elem-get (get :spins mover) thing))
		body (if spin
			(. (get :collide physics) :add_shape thing (. mover :place thing) shape :scale scale :spin spin :mask mask)
			(. (get :collide physics) :add_shape thing (. mover :place thing) shape :scale scale :turn turn :mask mask))
		)
	(physics-body-kind physics body (elem-get (get :kinds physics) thing))
	(unless (elem-get (get :bodies physics) thing) (def physics :bodied (inc (get :bodied physics))))
	(elem-set (get :bodies physics) thing body)
	body)

(defun physics-ground (physics)
	; (physics-ground physics) -> id
	;the body of the mover that stands for every fixed thing, kinematic,
	;so what meets one is bounced and shoved off it all of the way; made
	;the first time it is wanted
	(unless (defq ground (get :ground physics))
		(defq mover (get :mover physics))
		(def physics :ground (setq ground (. mover :add (doubles +double_0 +double_0 +double_0))))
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
		:forms (list) :handlers (list) :names (list) :table (list) :body_kinds (list)
		:fixed (Fmap 31) :ground :nil :every (ifn every 1) :steps 0)
	(. (get :collide this) :every_new (get :every this))

	(defmethod :mover () (get :mover this))
	(defmethod :collide () (get :collide this))

	(defmethod :bake (verts &optional stride)
		; (. physics :bake verts [stride]) -> shape
		;the shape of a mesh, its bound, (bound-bake), to give the things of
		;it; a mesh made by a child of a farm is baked there, (bake-mesh)
		(bound-bake verts stride))

	(defmethod :add (kind place shape &rest props)
		; (. physics :add kind place shape [:scale s :drift v :tumble :t :spin spin :shove d :turn q :follow q :mass m :mask n ...]) -> thing
		;a thing of a kind, the author's, at its place, held, of a shape,
		;(:bake), or a bound alone, (:sphere r) or (:box hx hy hz), or of
		;none, :nil, one that only moves, and meets nothing:
		;:scale its size, 1 if not said; :drift its velocity; :tumble :t to
		;turn as it spins, the world following it, or :spin its tumble, the
		;author's own to share, as :drift and :shove may be; or :follow a
		;quaternion of the author's it is turned as, held, turned in place by
		;the author; else :turn still, or not turned; :mask what it meets, 1
		;if not said; and any of the
		;Mover's numbers, :mass :drag :bounce :grind :grip :gyre and the rest,
		;(. mover :set). Its number, the Mover's body's
		(defq scale +double_1 drift :nil spin :nil shove :nil turn :nil follow :nil mask 1 sets (list))
		(each (lambda ((key val))
				(case key
					(:scale (setq scale val))
					(:drift (setq drift val))
					(:tumble (if val (setq spin (doubles +double_0 +double_0 +double_0
						+double_1 +double_0 +double_0 +double_0))))
					(:spin (setq spin val))
					(:shove (setq shove val))
					(:turn (setq turn val))
					(:follow (setq follow val))
					(:mask (setq mask val))
					(:t (push sets key val))))
			(partition props 2))
		(defq mover (get :mover this) thing (. mover :add place drift spin shove))
		(each (lambda ((key val)) (. mover :set thing key val)) (partition sets 2))
		(each (lambda (key v)
				(defq l (get key this))
				(while (<= (length l) thing) (push l :nil))
				(elem-set l thing v))
			'(:kinds :bodies :forms) (list (physics-kind this kind) :nil (list shape scale mask turn follow)))
		(if shape (physics-body this thing))
		thing)

	(defmethod :remove (thing)
		; (. physics :remove thing) -> physics
		(. (get :collide this) :detach thing)
		(. (get :mover this) :remove thing)
		(if (elem-get (get :bodies this) thing) (def this :bodied (dec (get :bodied this))))
		(elem-set (get :kinds this) thing :nil)
		(elem-set (get :bodies this) thing :nil)
		(elem-set (get :forms this) thing :nil)
		this)

	(defmethod :shape (thing shape &optional scale)
		; (. physics :shape thing shape [scale]) -> physics
		;a thing of another shape from now, its mesh come, or as big as scale,
		;as it was if not said; its body made again of it, what it senses kept
		(defq form (elem-get (get :forms this) thing))
		(elem-set form 0 shape)
		(if scale (elem-set form 1 scale))
		(if (defq body (elem-get (get :bodies this) thing)) (. (get :collide this) :remove body))
		(physics-body this thing)
		this)

	(defmethod :follow (thing q)
		; (. physics :follow thing q) -> physics
		;a thing turned as a quaternion of the author's is from now, held
		(elem-set (elem-get (get :forms this) thing) 4 q)
		(. this :shape thing (first (elem-get (get :forms this) thing))))

	(defmethod :scale (thing scale)
		; (. physics :scale thing scale) -> physics
		;a thing so big from now, its shape as it was: its bound made so in
		;place, a shape about the thing's middle, else its body made again
		(defq form (elem-get (get :forms this) thing) shape (first form)
			bound (cond ((sym? (first shape)) shape)
				((= (nums-dot (first shape) (first shape)) +double_0) (third shape))))
		(cond
			(bound
				(elem-set form 1 scale)
				(. (get :collide this) :reshape (elem-get (get :bodies this) thing)
					(cat (list (first bound)) (map! (# (* %0 scale)) (list bound) 1 -1))))
			((. this :shape thing shape scale)))
		this)

	(defmethod :sense (thing kind reach &optional mask every)
		; (. physics :sense thing kind reach [mask every]) -> id
		;a sense round a thing, a ball as far as reach, of a kind of its own:
		;what is in it is told to the handler of its kind and the other's,
		;(:on), the thing first, nothing bounced; a pull, a field, a beam's
		;reach. :mask what it senses, 1 if not said; every, how many steps
		;between its looks, the world's if not said. Its body's number, to
		;(:mask) it by
		(defq world (get :collide this)
			id (. world :attach thing (. (get :mover this) :place thing) :nil (list :sphere reach) (ifn mask 1) :t))
		(if every (. world :every id every))
		(physics-body-kind this id (physics-kind this kind))
		id)

	(defmethod :fix (group kind place shape &rest props)
		; (. physics :fix group kind place shape [:scale s :turn q :mask m]) -> id
		;a thing that never moves, of the world's static environment, a
		;stone, a wall: a body, no more, of a kind, at its place, of a shape
		;as (:add) takes, :scale so big, :turn turned, of a :mask; and of a
		;group, the author's key, a chunk of an environment made as it is
		;wanted and let go of together, (:unfix). Fixed things never meet
		;each other. A thing that meets one, with no handler of their kinds,
		;is bounced and shoved off it, all of the way. Its number, its body's
		;in the Collide, what a handler is given for it, and what (. collide
		;:near) and :cast say of it
		(defq scale +double_1 turn :nil mask 1)
		(each (lambda ((key val))
				(case key
					(:scale (setq scale val))
					(:turn (setq turn val))
					(:mask (setq mask val))))
			(partition props 2))
		(defq id (. (get :collide this) :add_shape :fixed place shape :scale scale :turn turn :mask mask))
		(physics-body-kind this id (physics-kind this kind))
		(push (. (get :fixed this) :memoize group (const list)) id)
		id)

	(defmethod :unfix (group)
		; (. physics :unfix group) -> physics
		;all the fixed things of a group gone, a chunk let go of
		(when (defq ids (. (get :fixed this) :find group))
			(defq world (get :collide this))
			(each (# (. world :remove %0)) ids)
			(. (get :fixed this) :erase group))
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

	(defmethod :move (dt)
		; (. physics :move dt) -> physics
		;all moved on by dt, and the world's bounds kept as they move and
		;turn, filed again every so many steps as the world was made, if any
		;thing that moves has a body
		(. (get :mover this) :step dt)
		(and (> (get :bodied this) 0) (= (% (get :steps this) (get :every this)) 0) (. (get :collide this) :refile))
		(def this :steps (inc (get :steps this)))
		this)

	(defmethod :meet ()
		; (. physics :meet) -> physics
		;each two that meet this step handed to the handler of their kinds,
		;or bounced and shoved apart, the Mover's hit, if none; what a sense
		;has in it only told. Nothing to meet, with no thing that moves of a
		;body: the fixed never meet each other
		(defq mover (get :mover this) world (get :collide this) owners (get :owners world)
			table (get :table this) body_kinds (get :body_kinds this) nk (length (get :names this))
			bounds (get :bounds world) sensors (get :sensors world))
		(each (lambda ((a b depth way stands))
				;a fixed thing by its own number, its body's
				(defq ta (elem-get owners a) tb (elem-get owners b) fa (eql ta :fixed) fb (eql tb :fixed))
				(cond
					((defq handler (elem-get table (+ (* (elem-get body_kinds a) nk) (elem-get body_kinds b))))
						(bind '(fnc swap) handler)
						(if swap (fnc (if fb b tb) (if fa a ta) (nums-scale way +double_-1) depth stands)
							(fnc (if fa a ta) (if fb b tb) way depth stands)))
					((or (elem-get sensors a) (elem-get sensors b)))
					;off a fixed thing, all of the way: the ground a body of the
					;mover's nothing moves
					((or fa fb)
						(. mover :hit (if fa (physics-ground this) ta) (if fb (physics-ground this) tb) way depth
							(collide-reach (elem-get bounds a)) (collide-reach (elem-get bounds b))))
					((. mover :hit ta tb way depth
						(collide-reach (elem-get bounds a)) (collide-reach (elem-get bounds b))))))
			(if (> (get :bodied this) 0) (. world :pairs) '()))
		this)

	(defmethod :step (dt)
		; (. physics :step dt) -> physics
		;all moved on by dt, (:move), and each two things that meet handed to
		;the handler of their kinds, (:meet)
		(.-> this (:move dt) :meet))

	(defmethod :kind (thing)
		; (. physics :kind thing) -> kind
		(elem-get (get :names this) (elem-get (get :kinds this) thing)))

	(defmethod :mask (thing mask)
		; (. physics :mask thing mask) -> physics
		;what a thing meets from now: those whose mask shares a bit with it,
		;0 nothing, so one that is away for a while
		(elem-set (elem-get (get :forms this) thing) 2 mask)
		(. (get :collide this) :mask (elem-get (get :bodies this) thing) mask)
		this)

	(defmethod :body (thing)
		; (. physics :body thing) -> id
		;its body in the Collide
		(elem-get (get :bodies this) thing))

	(defmethod :bound (thing)
		; (. physics :bound thing) -> bound
		(. (get :collide this) :bound (elem-get (get :bodies this) thing)))

	(defmethod :aabb (thing)
		; (. physics :aabb thing) -> (lo hi)
		(. (get :collide this) :aabb (elem-get (get :bodies this) thing)))

	(defmethod :near (p r &optional mask)
		; (. physics :near p r [mask]) -> ((thing depth way all) ...)
		(physics-things this (. (get :collide this) :near p r mask)))

	(defmethod :within (region p &optional mask sensors turn)
		; (. physics :within region p [mask sensors turn]) -> ((thing depth way all) ...)
		(physics-things this (. (get :collide this) :within region p mask sensors turn)))

	(defmethod :cast (from way far &optional r mask)
		; (. physics :cast from way far [r mask]) -> :nil | (thing t)
		(if (defq hit (. (get :collide this) :cast from way far r mask))
			(list (elem-get (get :owners (get :collide this)) (first hit)) (second hit))))
	)

;module
(export-classes '(Physics))
(env-pop)
