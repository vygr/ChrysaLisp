;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of a ship that has come away from it: its sections with
; nothing left standing between them and the most of the ship, (. hull
; :cut_off), one thing however many its parts are, as an island of
; Armour's is. They are a hull of their own, (. hull :part), in the frame
; the ship was in, and that is moved and turned as one, about the middle
; of what it is, slowed by nothing. It may be cut again.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/vector.inc")
(import "lib/math/quaternion.inc")
(import "lib/math/random.inc")
(import "lib/class/struct.inc")
(import "lib/math/frame.inc")
(import "./field.inc")

;module
(env-push)

(defq ;how fast it goes off, metres a second, one of so many parts, the more
	;the slower, by the root of how many, and the least and the most; how
	;much of that is away from what it was part of, the rest away from the
	;blast; and how fast its outside goes round, of how fast it goes
	+adrift_parts 900d +adrift_speed 2.5d +adrift_least 0.5d +adrift_most 6d
	+adrift_away 0.7d +adrift_round 0.5d
	;how much faster it goes out from what stands, a second, and the most
	;it does so, so it is gone in a minute or two
	+adrift_out 0.15d +adrift_out_most 20d
	;how fast the bomb brings one in, metres a second, one of so many parts,
	;+adrift_parts, the more the slower, and the least and the most; and
	;the share a second of the way to that it comes on
	+adrift_rush 40d +adrift_rush_least 15d +adrift_rush_most 60d +adrift_draw 0.5d
	;how slow a ship is as good as still, metres a second
	+adrift_still 0.05d)

(defclass Adrift (n ship frame box parts) :nil
	; (Adrift n ship frame box parts) -> adrift
	;what is now vessel n, come off a ship, in the frame that was in, (at
	;turn), its box in that, (lo hi), of so many parts, still as yet
	(bind '(lo hi) box)
	(def this :n n :ship ship :mid (nums-scale (nums-add lo hi) 0.5d) :size (* (vec-dist lo hi) 0.5d) :parts parts
		:vel (doubles 0d 0d 0d) :axis (doubles 0d 1d 0d) :rate 0d
		:turn (cat (second frame)) :at (frame-out (nums-scale (nums-add lo hi) 0.5d) frame))

	(defmethod :off (vel from &optional blast)
		; (. adrift :off vel from [blast]) -> adrift
		;it goes, as fast as what it was part of went, and off from that,
		;its middle at from, never into it, and from a blast, all in the
		;world: so it turns about what is square to the two
		(defq at (get :at this) away (vec-norm (nums-add (nums-sub at from) (const (doubles 0d 0.001d 0d))))
			by (if blast (vec-norm (nums-add (nums-sub at blast) (const (doubles 0.001d 0d 0d)))) away)
			fast (min +adrift_most (max +adrift_least (* +adrift_speed (sqrt (/ +adrift_parts (n2d (max 1 (get :parts this))))))))
			round (vec-cross-3d away by))
		;hit from straight behind, any way round
		(if (< (vec-length round) 0.05d) (setq round (rnd-way)))
		(def this :vel (nums-add vel (nums-scale (vec-norm (nums-add (nums-scale away +adrift_away) (nums-scale by (- 1d +adrift_away)))) fast))
			:axis (vec-norm round) :rate (/ (* fast +adrift_round) (max 1d (get :size this))))
		this)

	(defmethod :step (dt)
		; (. adrift :step dt) -> adrift
		(def this :at (nums-add (get :at this) (nums-scale (get :vel this) dt))
			:turn (quat-unit (quat-mul (quat-axis-angle (get :axis this) (* (get :rate this) dt)) (get :turn this))))
		this)

	(defmethod :leaves (far out dt)
		; (. adrift :leaves far out dt) -> :t | :nil
		;so far from what stands and that the way out from it, ./field.inc:
		;is it out of the field; in it, it goes out the faster
		(and (> far 0d) (<= far +field_far) (< (nums-dot (get :vel this) out) +adrift_out_most)
			(def this :vel (nums-add (get :vel this) (nums-scale out (* +adrift_out dt)))))
		(> far +field_far))

	(defmethod :drawn (at far dt)
		; (. adrift :drawn at far dt) -> adrift
		;the bomb at a place draws it in, its near side within far of it, as
		;hard as that half as far off or nearer, less further out: slower the
		;bigger it is, and slowing as its middle gets there, so it stays to
		;be eaten
		(defq way (nums-sub at (get :at this)) off (vec-length way) near (- off (get :size this)))
		(when (< near far)
			(defq fast (min +adrift_rush_most (max +adrift_rush_least (* +adrift_rush (sqrt (/ +adrift_parts (n2d (max 1 (get :parts this))))))))
				to (nums-scale way (/ (min fast (* off 0.5d)) (max 1d off)))
				share (min 1d (* +adrift_draw dt (min 1d (/ (- far near) (* far 0.5d))))))
			(def this :vel (nums-add (get :vel this) (nums-scale (nums-sub to (get :vel this)) share))))
		this)

	(defmethod :going ()
		; (. adrift :going) -> (vel spin)
		;how fast it goes and turns, a way as long as how fast
		(list (get :vel this) (nums-scale (get :axis this) (get :rate this))))

	(defmethod :knocked (vel spin)
		; (. adrift :knocked vel spin) -> adrift
		;it goes and turns so from now
		(defq rate (vec-length spin))
		(def this :vel (cat vel) :rate rate)
		(if (> rate 0d) (def this :axis (nums-scale spin (/ 1d rate))))
		this)

	(defmethod :steady (share)
		; (. adrift :steady share) -> :t | :nil
		;a ship's engines take off a share of how it goes and turns: is it
		;as good as still
		(defq vel (nums-scale (get :vel this) (- 1d share)) rate (* (get :rate this) (- 1d share)))
		(def this :vel vel :rate rate)
		(< (+ (vec-length vel) (* rate (get :size this))) +adrift_still))

	(defmethod :frame ()
		; (. adrift :frame) -> (at turn)
		;the frame its sections are in now
		(defq turn (get :turn this))
		(list (nums-sub (get :at this) (quat-vec3-rot turn (get :mid this))) turn))
	)

;module
(export-classes '(Adrift))
(env-pop)
