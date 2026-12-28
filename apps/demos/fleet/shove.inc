;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the big things that meet: ships, the station's parts and what has
; come away from a ship, each one body of the world, the box of all of it,
; its sections' boxes in a space of its own, in its own frame, (Collide), so
; they are only looked at where two bodies meet, and it is moved by the one.
; A section one box is a poor fit of, a bow, is of a few, in a space of
; their own, only looked at where its box is touched.
; Two that come together are knocked apart where they
; meet, the lighter the more, and one knocked off its middle turns. What is
; no freer than a wall is not moved by it. A part just cut off is inside
; what it was cut from, by its box, so the two do not meet till they have
; once been clear of each other, or have had time to be.
; What moves them is the app's: it says where each is and how it goes,
; (:place), and asks how it goes after, (:going).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/math/quaternion.inc")
(import "lib/physics/collide.inc")
(import "./frame.inc")

;two that met, (:meet): their keys, where, and how fast they closed there
(enums +met 0
	(enum key_a key_b at closing))

;module
(env-push)

;two that were in each other as one was made: their keys, and for how long
;yet they are let out, seconds
(enums +let_out 0
	(enum key_a key_b left))
(enums +big 0
	;its middle in the frame its boxes are in, and in the world, its turn,
	;how it goes and turns, a way as long as how fast; one over its mass and
	;over how hard it is to turn, 0 one that is not moved; its boxes'
	;bodies, by their number, :nil one gone, and its half size squared; and
	;its space they are in, about its middle, its own body in the world,
	;:nil with nothing left, and the middle of that from its own; and of a
	;section that is of boxes of its own, by its body's number, the space
	;they are in, as its own is, and their bodies; and how heavy it is to
	;what is loose, by the size of its boxes, (:lend)
	(enum mid at turn vel spin light loose ids round own body off parts heavy))

(defq ;how much of how fast two close they part at, how fast two in each
	;other part at least, metres a second, of how deep and the most, and
	;how big a cell of the sweep is
	+shove_bounce (n2d 0.35) +shove_part (n2d 0.2) +shove_part_most (n2d 0.6) +shove_cell (n2d 80) +shove_type 1
	;how long one cut off is let out of what it was in, seconds; how heavy
	;a box is to what is loose, as lib/wreck has that, by its half sizes;
	;and the least change to how one goes that is one, (:felt)
	+shove_let +double_4 +shove_dense (n2d 16) +shove_least (/ +double_1 (n2d 1000000))
	+shove_still (doubles +double_0 +double_0 +double_0))

(defun shove-nearest (collide p id)
	; (shove-nearest collide p id) -> doubles
	;the place in a body, a box or a ball, nearest a place
	(bind '(kind hx &optional hy hz) (. collide :bound id))
	(defq centre (. collide :centre id) turn (ifn (. collide :turned id) (const (quat-unity))) in (quat-vec3-rot (quat-conj turn) (nums-sub p centre)))
	(nums-add centre (quat-vec3-rot turn (cond
		((eql kind :box) (defq half (doubles hx hy hz)) (nums-max (nums-scale half +double_-1) (nums-min half in)))
		((nums-scale in (min +double_1 (/ hx (max +double_1/20 (vec-length in))))))))))

(defun shove-ease (big arm way)
	; (shove-ease big arm way) -> double
	;how much faster a body goes along a way at the end of an arm from its
	;middle, for a knock of 1 along it there
	(defq across (vec-cross-3d arm way))
	(+ (elem-get big +big_light) (* (elem-get big +big_loose) (nums-dot across across))))

(defun shove-knock (big arm knock)
	; (shove-knock big arm knock)
	;a body knocked at the end of an arm from its middle
	(when (> (elem-get big +big_light) +double_0)
		(elem-set big +big_vel (nums-add (elem-get big +big_vel) (nums-scale knock (elem-get big +big_light))))
		(elem-set big +big_spin (nums-add (elem-get big +big_spin) (nums-scale (vec-cross-3d arm knock) (elem-get big +big_loose))))))

(defun shove-speed (big arm)
	; (shove-speed big arm) -> doubles
	;how a body goes at the end of an arm from its middle
	(nums-add (elem-get big +big_vel) (vec-cross-3d (elem-get big +big_spin) arm)))

(defun shove-bulk (big)
	; (shove-bulk big) -> double
	;how heavy a big thing is to what is loose, by all the boxes it is of
	(defq own (elem-get big +big_own) size (# (reduce! (const *) (list (. %0 :bound %1)) +shove_dense 1)))
	(reduce (lambda (sum id)
			(bind '(space ids) (ifn (. (elem-get big +big_parts) :find id) (list own (list id))))
			(reduce (# (+ %0 (size space %1))) ids sum))
		(filter (const identity) (elem-get big +big_ids)) +double_0))

(defun shove-fit (collide key big)
	; (shove-fit collide key big)
	;the one body of a big thing in the world, the box of all there is left
	;in its own space
	(if (elem-get big +big_body) (. collide :remove (elem-get big +big_body)))
	(elem-set big +big_body :nil)
	(when (defq box (. (elem-get big +big_own) :aabb_owner key))
		(bind '(lo hi) box)
		(defq off (nums-scale (nums-add lo hi) +double_1/2) turn (elem-get big +big_turn))
		(elem-set big +big_off off)
		(elem-set big +big_body (. collide :attach key (nums-add (elem-get big +big_at) (quat-vec3-rot turn off)) :nil
			(cat '(:box) (map (const identity) (nums-scale (nums-sub hi lo) +double_1/2))) +shove_type :nil turn))))

(defun shove-in (big at)
	; (shove-in big at) -> doubles
	;a place in the world in a big thing's own space
	(quat-vec3-rot (quat-conj (elem-get big +big_turn)) (nums-sub at (elem-get big +big_at))))

(defun shove-out (big at)
	; (shove-out big at) -> doubles
	;a place in a big thing's own space in the world
	(nums-add (elem-get big +big_at) (quat-vec3-rot (elem-get big +big_turn) at)))

(defun shove-look (one own ids two other)
	; (shove-look one own ids two other) -> ((id id depth way) ...)
	;the bodies of big thing one's space own, or one of its sections', by
	;their number, that touch any of two's space other, how deep, and the way
	;in the world from the first to the second
	(defq turn (elem-get two +big_turn) between (quat-mul (quat-conj turn) (elem-get one +big_turn)) out (list))
	(each (lambda (a)
			(when a
				(defq turned (. own :turned a))
				(each (lambda ((b depth way)) (push out (list a b depth (quat-vec3-rot turn way))))
					(. other :within (. own :bound a) (shove-in two (shove-out one (. own :centre a))) :nil :nil (if turned (quat-mul between turned) between)))))
		ids)
	out)

(defun shove-back (touch)
	; (shove-back touch) -> touch
	;what touches, (shove-look), as the second has it
	(map (lambda ((a b depth way)) (list b a depth (nums-scale way +double_-1))) touch))

(defun shove-touch (big_a big_b)
	; (shove-touch big_a big_b) -> ((space id space id depth way) ...)
	;the sections of two big things that touch, whose boxes do: each of the
	;one of fewer looked for in the space of the other. One that is of
	;boxes of its own is asked them, and what touches is the deepest of
	;those, in their space, or it does not
	(defq own_a (elem-get big_a +big_own) own_b (elem-get big_b +big_own) ids_a (elem-get big_a +big_ids) ids_b (elem-get big_b +big_ids) out (list))
	(each (lambda ((a b depth way))
			(defq parts_a (. (elem-get big_a +big_parts) :find a) parts_b (. (elem-get big_b +big_parts) :find b))
			(bind '(in_a all_a) (ifn parts_a (list own_a (list a))))
			(bind '(in_b all_b) (ifn parts_b (list own_b (list b))))
			(defq fine (cond
				(parts_b (shove-look big_a in_a all_a big_b in_b))
				(parts_a (shove-back (shove-look big_b in_b all_b big_a in_a)))
				((list (list a b depth way)))))
			(when (nempty? fine)
				(bind '(a b depth way) (reduce (# (if (> (third %1) (third %0)) %1 %0)) fine))
				(push out (list in_a a in_b b depth way))))
		(if (> (length ids_a) (length ids_b))
			(shove-back (shove-look big_b own_b ids_b big_a own_a))
			(shove-look big_a own_a ids_a big_b own_b)))
	out)

(defun shove-box (own key mid (lo hi))
	; (shove-box own key mid box) -> id
	;a box as a body of a space whose middle is mid
	(. own :attach key (nums-sub (nums-scale (nums-add lo hi) +double_1/2) mid) :nil
		(cat '(:box) (map (const identity) (nums-scale (nums-sub hi lo) +double_1/2))) +shove_type))

(defun shove-round (boxes)
	; (shove-round (box ...)) -> box
	;the box of them all
	(list (reduce (const nums-min) (map (const first) boxes)) (reduce (const nums-max) (map (const second) boxes))))

(defun shove-section (key big section)
	; (shove-section key big (box ...)) -> id
	;a section of a big thing in its space, the box of it all, and if it is
	;of more than one those in a space of their own
	(defq mid (elem-get big +big_mid) id (shove-box (elem-get big +big_own) key mid (shove-round section)))
	(when (> (length section) 1)
		(defq space (Collide +shove_cell))
		(. (elem-get big +big_parts) :insert id (list space (map (# (shove-box space key mid %0)) section))))
	id)

(defclass Shoves () :nil
	; (Shoves) -> shoves
	;the big things, each by a key, a number, none yet
	(def this :collide (Collide +shove_cell) :bigs (Fmap 31) :inside (list))

	(defmethod :add (key frame sections mass &optional froms)
		; (. shoves :add key frame sections mass [(from ...)]) -> shoves
		;one more, still, its sections, (:nil | ((lo hi) ...) ...), each the
		;boxes it is of, in a frame, (at turn), so heavy, (:weigh); cut from
		;the one of another key, or of any of these
		(defq boxes (map (# (if %0 (shove-round %0))) sections) own (Collide +shove_cell) parts (Fmap 11))
		(bind '(lo hi) (shove-round (filter (const identity) boxes)))
		(defq mid (nums-scale (nums-add lo hi) +double_1/2) half (nums-scale (nums-sub hi lo) +double_1/2))
		(. (get :bigs this) :insert key (defq big (list mid (frame-out mid frame) (cat (second frame)) (cat +shove_still) (cat +shove_still) +double_0 +double_0
			(list) (max +double_1 (nums-dot half half)) own :nil :nil parts +double_0)))
		(elem-set big +big_ids (map (# (if %0 (shove-section key big %0))) sections))
		(elem-set big +big_heavy (shove-bulk big))
		(shove-fit (get :collide this) key big)
		(. this :weigh key mass)
		(each (# (if (. this :find %0) (push (get :inside this) (list %0 key +shove_let)))) (ifn froms '()))
		this)

	(defmethod :weigh (key mass)
		; (. shoves :weigh key mass) -> shoves
		;one so heavy from now, :nil not moved by what it meets: as hard to
		;turn as a box its size, the same about any way
		(defq big (. this :find key) light (if mass (/ +double_1 mass) +double_0))
		(elem-set big +big_light light)
		(elem-set big +big_loose (/ (* light (const (n2d 4.5))) (elem-get big +big_round)))
		this)

	(defmethod :wall (key shape (at turn))
		; (. shoves :wall key shape frame) -> shoves
		;one that never moves, of a shape, (:bake), in a frame, or more of
		;one, all in its space, the world's own
		(unless (defq big (. this :find key))
			(. (get :bigs this) :insert key (setq big (list +shove_still +shove_still (quat-unity) +shove_still +shove_still +double_0 +double_0 (list) +double_1
				(Collide +shove_cell) :nil :nil (Fmap 1) +double_0))))
		(push (elem-get big +big_ids) (. (elem-get big +big_own) :add_shape key at shape :turn turn :type +shove_type))
		(shove-fit (get :collide this) key big)
		this)

	(defmethod :find (key)
		; (. shoves :find key) -> :nil | big
		(. (get :bigs this) :find key))

	(defmethod :drop (key k)
		; (. shoves :drop key k) -> shoves
		;box k of one gone, nothing of that section left standing
		(when (and (defq big (. this :find key)) (defq id (elem-get (elem-get big +big_ids) k)))
			(. (elem-get big +big_own) :remove id)
			(. (elem-get big +big_parts) :erase id)
			(elem-set (elem-get big +big_ids) k :nil)
			(elem-set big +big_heavy (shove-bulk big))
			(shove-fit (get :collide this) key big))
		this)

	(defmethod :part (key k section)
		; (. shoves :part key k section) -> shoves
		;section k of one is of other boxes now, what is left of it
		(when (and (defq big (. this :find key)) (elem-get (elem-get big +big_ids) k))
			(. this :drop key k)
			(elem-set (elem-get big +big_ids) k (shove-section key big section))
			(elem-set big +big_heavy (shove-bulk big))
			(shove-fit (get :collide this) key big))
		this)

	(defmethod :left (key left?)
		; (. shoves :left key (lambda (k) ...)) -> shoves
		;each box of one, k, that nothing is left of, by what is asked, gone
		(and (defq big (. this :find key))
			(each (# (and %0 (not (left? (!))) (. this :drop key (!)))) (elem-get big +big_ids)))
		this)

	(defmethod :box (key)
		; (. shoves :box key) -> :nil | (lo hi)
		;the box square to the world one is in, all that is left of it, that
		;of its body; :nil none is left, or no such one
		(and (defq big (. this :find key)) (elem-get big +big_body)
			(. (get :collide this) :aabb (elem-get big +big_body))))

	(defmethod :gone (key)
		; (. shoves :gone key) -> shoves
		(when (. this :find key)
			(. (get :collide this) :detach key)
			(. (get :bigs this) :erase key)
			(def this :inside (filter (# (nor (= key (first %0)) (= key (second %0)))) (get :inside this))))
		this)

	(defmethod :place (key frame vel spin)
		; (. shoves :place key frame vel spin) -> shoves
		;where one is now, the frame its boxes are in, and how it goes: its
		;one body moved, all in it with that
		(when (defq big (. this :find key))
			(defq at (frame-out (elem-get big +big_mid) frame) turn (cat (second frame)))
			(elem-set big +big_at at)
			(elem-set big +big_turn turn)
			(elem-set big +big_vel vel)
			(elem-set big +big_spin spin)
			(when (defq body (elem-get big +big_body))
				(. (get :collide this) :turn body turn)
				(. (get :collide this) :move body (nums-add at (quat-vec3-rot turn (elem-get big +big_off))))))
		this)

	(defmethod :going (key)
		; (. shoves :going key) -> (vel spin)
		(defq big (. this :find key))
		(list (elem-get big +big_vel) (elem-get big +big_spin)))

	(defmethod :lend (key mover thing)
		; (. shoves :lend key mover thing) -> :t | :nil
		;one as a thing of the world of what is loose, whose walls there are
		;of it, (. world :fix) :of: where it is, how it goes and turns, how
		;heavy and how hard to turn, before that world's step; :nil one that
		;nothing moves, or no such one
		(when (and (defq big (. this :find key)) (> (elem-get big +big_light) +double_0) (> (elem-get big +big_heavy) +double_0))
			(. mover :set thing :kinematic :nil :mass (elem-get big +big_heavy) :gyre (sqrt (/ (elem-get big +big_round) (const (n2d 4.5)))))
			(nums-add (elem-get big +big_at) +shove_still (. mover :place thing))
			(nums-add (elem-get big +big_vel) +shove_still (. mover :vel thing))
			(defq spin (elem-get (get :spins mover) thing))
			(each (# (elem-set spin (!) %0)) (cat (elem-get big +big_spin) (elem-get big +big_turn)))
			:t))

	(defmethod :felt (key mover thing)
		; (. shoves :felt key mover thing) -> :t | :nil
		;has what is loose changed how one goes, in the step since it was
		;lent, (:lend): it goes so now, (:going)
		(defq big (. this :find key) vel (. mover :vel thing) spin (slice (elem-get (get :spins mover) thing) +whirl_rate_first +whirl_turn_first))
		(when (> (+ (vec-dist vel (elem-get big +big_vel)) (vec-dist spin (elem-get big +big_spin))) +shove_least)
			(elem-set big +big_vel (cat vel))
			(elem-set big +big_spin spin)
			:t))

	(defmethod :meet (dt)
		; (. shoves :meet dt) -> ((key key at closing) ...)
		;all that meet as they are placed knocked apart: which two, where,
		;and how fast they closed there, each two but once, the hardest. dt
		;since the last, for how long one cut off is yet let out
		(defq collide (get :collide this) owners (get :owners collide) inside (get :inside this) still_in (list) met (list))
		(each (# (elem-set %0 +let_out_left (- (elem-get %0 +let_out_left) dt))) inside)
		(each (lambda ((body_a body_b &ignore))
				(defq key_a (elem-get owners body_a) key_b (elem-get owners body_b) big_a (. this :find key_a) big_b (. this :find key_b)
					in (some (# (and (> (last %0) +double_0) (or (and (= key_a (first %0)) (= key_b (second %0))) (and (= key_b (first %0)) (= key_a (second %0)))) %0)) inside))
				;two that nothing moves are not looked into
				(when (or in (> (+ (elem-get big_a +big_light) (elem-get big_b +big_light)) +double_0))
					(defq touch (shove-touch big_a big_b))
					(if in
						(if (nempty? touch) (push still_in in))
						(each (lambda ((own_a a own_b b depth way))
								(defq at_a (shove-out big_a (. own_a :centre a)) at_b (shove-out big_b (. own_b :centre b))
									at (nums-scale (nums-add (shove-out big_a (shove-nearest own_a (shove-in big_a at_b) a)) (shove-out big_b (shove-nearest own_b (shove-in big_b at_a) b))) +double_1/2)
									arm_a (nums-sub at (elem-get big_a +big_at)) arm_b (nums-sub at (elem-get big_b +big_at))
									parting (nums-dot way (nums-sub (shove-speed big_b arm_b) (shove-speed big_a arm_a)))
									;off each other as they came on, and out of each other
									least (max (* (min +double_0 parting) (neg +shove_bounce)) (min +shove_part_most (* depth +shove_part))))
								(when (< parting least)
									(defq knock (nums-scale way (/ (- least parting) (+ (shove-ease big_a arm_a way) (shove-ease big_b arm_b way)))))
									(shove-knock big_a arm_a (nums-scale knock +double_-1))
									(shove-knock big_b arm_b knock)
									(if (defq was (some (# (and (= key_a (first %0)) (= key_b (second %0)) %0)) met))
										(when (< parting (neg (elem-get was +met_closing))) (elem-set was +met_at at) (elem-set was +met_closing (neg parting)))
										(push met (list key_a key_b at (max +double_0 (neg parting)))))))
							touch))))
			(. (. collide :refile) :pairs))
		(def this :inside still_in)
		met)
	)

;module
(export-classes '(Shoves))
(env-pop)
