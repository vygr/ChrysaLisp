;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the shields: one to each ship, one to each section of the ring
; with its spoke, and one to the station's core, a zone each. While it is
; up nothing hurts what it is round. A generator holds it up, a dome that
; glows in a dark collar and stands out of the hull, (shield-mesh). Shot
; at enough it falls, but only while there is room in the scene for all
; it is round to come apart, (. budget :room?), lib/wreck/budget.inc; else
; it holds, whatever hits it: its dome is dull then, and pale, beating,
; once it can fall. One let alone gets its strength back, one
; that has fallen stays down. Nothing it stands on can break till it has.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./kinds.inc")
(import "./station.inc")

;where a generator is: the vessel it stands on, its place and its turn, y
;out of the hull, in that one's frame, and how big its dome is; and which
;section of it that is, of the vessel it was on from the start
(enums +site 0
	(enum vessel at turn dome home sect))

;how many meshes a generator has, one for each look of its dome
(defq +shield_meshes 2)

;module
(env-push)

(defq ;what of its strength, 1 whole, a generator gets back a second, and the
	;least it is brought to while there is no room for it to fall
	+shield_mend (n2d 0.04) +shield_least (n2d 0.1)
	;a dome's material, and of one that can be shot down now,
	;./kinds.inc's as doubles; how far out of the hull its
	;middle is, of its size, and how wide its collar
	+kind_shield (n2d +face_shield) +kind_ready (n2d +face_ready) +dome_up +double_1/4 +dome_collar (n2d 1.35)
	;the collar from its foot up and in, across and up, of a dome of 1; how
	;many sides it has, and rows of the dome
	+dome_ring `'((,+dome_collar ,+double_-1/2) (,+dome_collar ,(n2d 0.3)) (,(n2d 1.15) ,(n2d 0.45)) (,(n2d 0.9) ,(n2d 0.45)))
	+dome_sides 24 +dome_rows 6)

(defun shield-turned (row kind smooth)
	; (shield-turned row kind smooth) -> floats
	;a row of places, (across up), from the foot up, turned about y, as the
	;station's shaders take it, of a kind; smooth, faced out from the
	;dome's middle, else each band flat
	(defq out (list) ring (lambda ((r y) a) (doubles (* r (cos a)) y (* r (sin a)))) step (/ +double_2pi (n2d +dome_sides)))
	(times (dec (length row))
		(defq p0 (elem-get row (!)) p1 (elem-get row (inc (!))))
		(times +dome_sides
			(defq a (* (n2d (!)) step) b (+ a step) mid (* (+ a b) +double_1/2)
				quad (list (ring p0 a) (ring p1 a) (ring p1 b) (ring p0 b))
				flat (vec-norm (doubles (* (- (second p1) (second p0)) (cos mid)) (- (first p0) (first p1)) (* (- (second p1) (second p0)) (sin mid)))))
			(each (lambda (tri)
					(bind '(p q r) (map (# (elem-get quad %0)) tri))
					;the corners the way round that faces out
					(if (< (nums-dot (vec-cross-3d (nums-sub q p) (nums-sub r p)) flat) +double_0) (setq q r r (elem-get quad (second tri))))
					(each (lambda (v)
							(push out v (doubles +double_1) (if smooth (vec-norm (nums-sub v (const (doubles +double_0 +dome_up +double_0)))) flat)
								(doubles mid (second v) kind) (doubles (neg (sin mid)) +double_0 (cos mid))))
						(list p q r)))
				'((0 1 2) (0 2 3)))))
	(nums-convert (apply (const cat) out) (floats)))

(defun shield-mesh (kind)
	; (shield-mesh kind) -> floats
	;a generator, a dome of 1 in its collar, its foot at 0 and y out, the
	;dome of a kind, +kind_shield or +kind_ready
	(cat (shield-turned +dome_ring +kind_lens :nil)
		(shield-turned (map! (lambda ()
				(defq a (/ (* (n2d (!)) +double_hpi) (n2d +dome_rows)))
				(list (cos a) (+ +dome_up (sin a)))) '() 0 (inc +dome_rows))
			kind :t)))

(defun box-out (p lo hi)
	; (box-out p lo hi) -> out
	;the way out of a box from a place by it, from what of it is nearest; or
	;of one in it, the way of the face it is nearest
	(defq off (nums-sub p (nums-max lo (nums-min hi p))))
	(cond
		((> (nums-dot off off) +double_0) (vec-norm off))
		(:t (defq ins (cat (map (const identity) (nums-sub p lo)) (map (const identity) (nums-sub hi p))) k (find (reduce (const min) ins) ins)
				out (list +double_0 +double_0 +double_0))
			(elem-set out (% k 3) (if (< k 3) +double_-1 +double_1))
			(apply (const doubles) out))))

(defun shield-throws (vel out)
	; (shield-throws vel out) -> vel
	;how the bomb goes once it has met a shield, the way out of it there: as
	;fast off it as it came, or as it goes if that is off it already
	(defq in (nums-dot vel out))
	(if (< in +double_0) (nums-sub vel (nums-scale out (* in +double_2))) vel))

(defun ball-along (from way mid r far)
	; (ball-along from way mid r far) -> :nil | along
	;how far along a way, one long, a ball is first met, no further than far
	(defq to (nums-sub mid from) near (nums-dot to way) in (- (* r r) (- (nums-dot to to) (* near near))))
	(and (>= in +double_0) (<= +double_0 (defq along (- near (sqrt in))) far) along))

(defun domes-near (domes p most)
	; (domes-near domes p most) -> domes
	;of domes, (zone middle radius), those nearest a place, no more than
	;most, the nearest first
	(defq near (sort (map (# (list (vec-dist (second %0) p) %0)) domes) (# (if (< (first %0) (first %1)) -1 1))))
	(map! (const second) (list near) 0 (min most (length near))))

(defclass Shields (n) :nil
	; (Shields n) -> shields
	;so many zones, each shield up
	(def this :power (map! (const (lambda () +double_1)) '() 0 n) :from (map! (const (lambda () 0)) '() 0 n))

	(defmethod :due (z left parts)
		; (. shields :due z left parts) -> (left from)
		;how many parts have yet to go before a zone's generator can fall,
		;and how many that is counted from: the most it has been since there
		;last were none, and no less than what the zone is of, so a few
		;more or less about none are next to nothing
		(defq from (get :from this))
		(elem-set from z (if (= left 0) 0 (max left parts (elem-get from z))))
		(list left (elem-get from z)))

	(defmethod :up? (z)
		; (. shields :up? z) -> :t | :nil
		;does the shield of a zone hold
		(> (elem-get (get :power this) z) +double_0))

	(defmethod :raise (z)
		; (. shields :raise z) -> shields
		;the shield of a zone up again, as at first
		(elem-set (get :power this) z +double_1)
		(elem-set (get :from this) z 0)
		this)

	(defmethod :hit (z harm room)
		; (. shields :hit z harm room) -> :falls | :holds | :nil
		;the generator of a zone shot at, by so much of its strength: does its
		;shield fall by it, if there is room, or hold; :nil if it is down
		(when (. this :up? z)
			(defq power (get :power this) left (- (elem-get power z) harm))
			(cond
				((and (<= left +double_0) room)
					(elem-set power z +double_0)
					:falls)
				(:t (elem-set power z (max left +shield_least)) :holds))))

	(defmethod :step (dt)
		; (. shields :step dt) -> shields
		;each generator that still holds gets some of its strength back
		(defq power (get :power this))
		(each (lambda (p) (if (> p +double_0) (elem-set power (!) (min +double_1 (+ p (* +shield_mend dt)))))) power)
		this)
	)

;module
(export-symbols '(shield-mesh domes-near ball-along box-out shield-throws +shield_least +dome_up +dome_collar +kind_shield +kind_ready))
(export-classes '(Shields))
(env-pop)
