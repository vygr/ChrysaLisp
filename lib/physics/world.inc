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

(defun physics-handler (handlers ka kb)
	; (physics-handler handlers ka kb) -> :nil | (fnc swap)
	;the handler of two kinds, and is it of them the other way round
	(some (lambda ((x y f))
			(cond
				((and (eql x ka) (eql y kb)) (list f :nil))
				((and (eql x kb) (eql y ka)) (list f :t))))
		handlers))

(defclass Physics (wrap cell) :nil
	; (Physics wrap cell) -> physics
	;a world round so far each way, a vec3, 0 a way it does not, of cells
	;of a grid so big
	(def this :mover (Mover wrap) :collide (Collide cell wrap) :kinds (list) :bodies (list)
		:handlers (list))

	(defmethod :mover () (get :mover this))
	(defmethod :collide () (get :collide this))

	(defmethod :bake (verts &optional stride)
		; (. physics :bake verts [stride]) -> shape
		;the shape of a mesh, its bound, (bound-bake), to give the things of it
		(bound-bake verts stride))

	(defmethod :add (kind place shape &rest props)
		; (. physics :add kind place shape [:scale s :drift v :tumble :t :turn q :mass m :mask n ...]) -> thing
		;a thing of a kind, the author's, at its place, held, of a shape:
		;:scale its size, 1 if not said; :drift its velocity; :tumble :t to
		;turn as it spins, the world following it, else :turn still, or not
		;turned; :mask what it meets, 1 if not said; and any of the Mover's
		;numbers, :mass :drag :bounce :grind :grip :gyre and the rest,
		;(. mover :set). Its number, the Mover's body's
		(defq scale +double_1 drift :nil tumble :nil turn :nil mask 1 sets (list))
		(each (lambda ((key val))
				(case key
					(:scale (setq scale val))
					(:drift (setq drift val))
					(:tumble (setq tumble val))
					(:turn (setq turn val))
					(:mask (setq mask val))
					(:t (push sets key val))))
			(partition props 2))
		(defq mover (get :mover this) spin (if tumble (doubles +double_0 +double_0 +double_0
				+double_1 +double_0 +double_0 +double_0))
			thing (. mover :add place drift spin))
		(each (lambda ((key val)) (. mover :set thing key val)) (partition sets 2))
		(defq body (if tumble
				(. (get :collide this) :add_shape thing place shape :scale scale :spin spin :mask mask)
				(. (get :collide this) :add_shape thing place shape :scale scale :turn turn :mask mask)))
		(each (lambda (key v)
				(defq l (get key this))
				(while (<= (length l) thing) (push l :nil))
				(elem-set l thing v))
			'(:kinds :bodies) (list kind body))
		thing)

	(defmethod :remove (thing)
		; (. physics :remove thing) -> physics
		(. (get :collide this) :detach thing)
		(. (get :mover this) :remove thing)
		(elem-set (get :kinds this) thing :nil)
		(elem-set (get :bodies this) thing :nil)
		this)

	(defmethod :on (kind_a kind_b fnc)
		; (. physics :on kind_a kind_b fnc) -> physics
		;what a thing of kind_a and one of kind_b do as they meet,
		;(fnc a b way depth), a of kind_a, way from a to b, how deep, the
		;author's kicks and shoves; :nil the Mover's hit, a bounce and a
		;shove apart, as for two kinds with no handler
		(push (get :handlers this) (list kind_a kind_b fnc))
		this)

	(defmethod :step (dt)
		; (. physics :step dt) -> physics
		;all moved on by dt, the world's bounds kept as they move and turn,
		;and each two things that meet handed to the handler of their kinds
		(defq mover (get :mover this) world (get :collide this) owners (get :owners world)
			kinds (get :kinds this) handlers (get :handlers this) bounds (get :bounds world))
		(. mover :step dt)
		(. world :refile)
		(each (lambda ((a b depth way &ignore))
				(defq ta (elem-get owners a) tb (elem-get owners b)
					handler (physics-handler handlers (elem-get kinds ta) (elem-get kinds tb)))
				(cond
					((and handler (first handler))
						(bind '(fnc swap) handler)
						(if swap (fnc tb ta (nums-scale way +double_-1) depth) (fnc ta tb way depth)))
					((. mover :hit ta tb way depth (collide-reach (elem-get bounds a)) (collide-reach (elem-get bounds b))))))
			(. world :pairs))
		this)

	(defmethod :kind (thing)
		; (. physics :kind thing) -> kind
		(elem-get (get :kinds this) thing))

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
