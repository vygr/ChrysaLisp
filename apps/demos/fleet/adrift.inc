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

;module
(env-push)

(defq ;how fast it goes off, metres a second, one of so many parts, the more
	;the slower, by the root of how many, and the least and the most; how
	;much of that is away from what it was part of, the rest away from the
	;blast; and how fast its outside goes round, of how fast it goes
	+adrift_parts (n2d 900) +adrift_speed (n2d 2.5) +adrift_least +double_1/2 +adrift_most (n2d 6)
	+adrift_away (n2d 0.7) +adrift_round +double_1/2
	;how many of its size off one is let go of, too small to matter, in
	;view; or how many, and no less than so far, metres, once it has been
	;out of it so long, seconds
	+adrift_far (n2d 100) +adrift_near +double_3 +adrift_least_far (n2d 150) +adrift_unseen (n2d 30)
	;how slow a ship is as good as still, metres a second
	+adrift_still +double_1/20)

(defclass Adrift (n ship frame box parts) :nil
	; (Adrift n ship frame box parts) -> adrift
	;what is now vessel n, come off a ship, in the frame that was in, (at
	;turn), its box in that, (lo hi), of so many parts, still as yet
	(bind '(lo hi) box)
	(def this :n n :ship ship :mid (nums-scale (nums-add lo hi) +double_1/2) :size (* (vec-dist lo hi) +double_1/2) :parts parts :unseen +double_0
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

	(defmethod :lost? (far seen dt)
		; (. adrift :lost? far seen dt) -> :t | :nil
		;is one so far off the eye, in view or not this step, to be let go of:
		;what no one has seen for a while and has left behind is not to take
		;the room in the scene of what is there to be broken
		(defq size (get :size this) unseen (if seen +double_0 (+ (get :unseen this) dt)))
		(def this :unseen unseen)
		(or (> far (* size +adrift_far))
			(and (>= unseen +adrift_unseen) (> far (max +adrift_least_far (* size +adrift_near))))))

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
