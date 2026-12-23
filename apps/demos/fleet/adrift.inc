;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of a ship that has come away from it: its sections with
; nothing left standing between them and the most of the ship, (. hull
; :cut_off), one thing however many its parts are, as an island of
; Armour's is. They are a hull of their own, (. hull :part), in the frame
; the ship was in, and that is moved and turned as one, about the middle
; of what it is, slowed by nothing. It may be cut again.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/math/quaternion.inc")
(import "lib/math/random.inc")
(import "lib/class/struct.inc")
(import "apps/demos/fleet/frame.inc")
(import "apps/demos/fleet/field.inc")

;module
(env-push)

(defq ;how fast it goes off, metres a second, one of so many parts, the more
	;the slower, by the root of how many, and the least and the most; how
	;much of that is away from what it was part of, the rest away from the
	;blast; and how fast its outside goes round, of how fast it goes
	+adrift_parts (n2d 900) +adrift_speed (n2d 2.5) +adrift_least +double_1/2 +adrift_most (n2d 6)
	+adrift_away (n2d 0.7) +adrift_round +double_1/2
	;how much faster it goes out from what stands, a second, and the most
	;it does so, so it is gone in a minute or two
	+adrift_out (n2d 0.15) +adrift_out_most (n2d 20)
	;how fast the bomb brings one in, metres a second, one of so many parts,
	;+adrift_parts, the more the slower, and the least and the most; and
	;the share a second of the way to that it comes on
	+adrift_rush (n2d 40) +adrift_rush_least (n2d 15) +adrift_rush_most (n2d 60) +adrift_draw +double_1/2
	;how slow a ship is as good as still, metres a second
	+adrift_still +double_1/20)

(defclass Adrift (n ship frame box parts) :nil
	; (Adrift n ship frame box parts) -> adrift
	;what is now vessel n, come off a ship, in the frame that was in, (at
	;turn), its box in that, (lo hi), of so many parts, still as yet
	(bind '(lo hi) box)
	(def this :n n :ship ship :mid (nums-scale (nums-add lo hi) +double_1/2) :size (* (vec-dist lo hi) +double_1/2) :parts parts
		:vel (doubles +double_0 +double_0 +double_0) :axis (doubles +double_0 +double_1 +double_0) :rate +double_0
		:turn (cat (second frame)) :at (frame-out (nums-scale (nums-add lo hi) +double_1/2) frame))

	(defmethod :off (vel from &optional blast)
		; (. adrift :off vel from [blast]) -> adrift
		;it goes, as fast as what it was part of went, and off from that,
		;its middle at from, never into it, and from a blast, all in the
		;world: so it turns about what is square to the two
		(defq at (get :at this) away (vec-norm (nums-add (nums-sub at from) (const (doubles +double_0 (n2d 0.001) +double_0))))
			by (if blast (vec-norm (nums-add (nums-sub at blast) (const (doubles (n2d 0.001) +double_0 +double_0)))) away)
			fast (min +adrift_most (max +adrift_least (* +adrift_speed (sqrt (/ +adrift_parts (n2d (max 1 (get :parts this))))))))
			round (vec-cross-3d away by))
		;hit from straight behind, any way round
		(if (< (vec-length round) +double_1/20) (setq round (rnd-way)))
		(def this :vel (nums-add vel (nums-scale (vec-norm (nums-add (nums-scale away +adrift_away) (nums-scale by (- +double_1 +adrift_away)))) fast))
			:axis (vec-norm round) :rate (/ (* fast +adrift_round) (max +double_1 (get :size this))))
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
		(and (> far +double_0) (<= far +field_far) (< (nums-dot (get :vel this) out) +adrift_out_most)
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
				to (nums-scale way (/ (min fast (* off +double_1/2)) (max +double_1 off)))
				share (min +double_1 (* +adrift_draw dt (min +double_1 (/ (- far near) (* far +double_1/2))))))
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
		(if (> rate +double_0) (def this :axis (nums-scale spin (/ +double_1 rate))))
		this)

	(defmethod :steady (share)
		; (. adrift :steady share) -> :t | :nil
		;a ship's engines take off a share of how it goes and turns: is it
		;as good as still
		(defq vel (nums-scale (get :vel this) (- +double_1 share)) rate (* (get :rate this) (- +double_1 share)))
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
