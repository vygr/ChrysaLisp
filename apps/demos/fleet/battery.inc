;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the batteries: the guns the station and every ship carry,
; standard parts off the one line, fitted to any host, nothing of it
; knowing what. A battery is three parts, each turning on the one
; before: its mount, fixed to its host, its ring a tub in the host's own
; mesh, (battery-tub); its turret's house, turning about the mount's up;
; and its guns on their trunnion axle, lifting about it. Each type is
; made once as meshes, (battery-meshes), every battery of it an instance
; of them, posed in its host's frame each frame, (battery-pose), and all
; of a host's then moved as one to where it is, (battery-insts).
;
; In a battery's frames, as a bone's, lib/rig/bones.inc: x right, y up
; and minus z ahead.
; Its types: the main battery's twin guns, outboard on an axle through its
; house, free to lift; the secondary's, a smaller house, the same; and the
; point defence's one, in a yoke over its house. A gun is one part off
; the line, of two sizes, the main battery's large, the rest's small, so
; what is shot off of any is the same: a laser's, a short emitter,
; painted white, a warning stripe down it, its end its lens, black,
; ./station_lit.shader.
;
; No gun goes through its host: each battery has, for each way round it
; faces, the least its guns lift to clear what of its host is near,
; (battery-clear), of the host's own triangles, and lifts its guns over
; what is in the way before it turns across it, and turns the long way
; round a way it can not face at all, (battery-turn).
;
; For now each scans its arc, and now and then locks on to a place, the
; fighter, and tracks it a while, then lets it go, (battery-step).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/station.inc")
(import "lib/rig/bones.inc")
(import "lib/math/random.inc")

;a battery: its type, its place on its host and its mount's turn
;there, where its house stands on its tub, in its host's frame, where
;its guns' axle is in its house's, the least its guns lift each way
;round, and to fire, its line of fire clear of its host, both by
;(battery-between), how far its house is turned and its guns lifted,
;whether it scans or tracks, till when, its own phase of its scan, when
;it may fire next, whether it fires now, and where its next shot goes
;from what it tracks
(enums +battery 0
	(enum type at mount base axle clear fire yaw lift tracking until phase next firing mark))

;the types, each made as two meshes, its house and its guns, the first
;of them its number twice: the main battery, the secondaries and the
;point defence
(enums +gun 0
	(enum main second point))
(defq +battery_meshes (* +gun_size 2))

;the guns, off the one line, two sizes: the large, the main battery's,
;and the small, the rest's, 1 a main gun's of the sizes below
(defq +gun_large (n2d 1.25) +gun_small (n2d 0.55))

;of each type, how big its turret is, 1 a main gun's, and its guns, and
;how many, two or one, how fast it turns and lifts, radians a second, and
;how far round either way it scans: the main battery, two large guns; the
;secondaries, two small; the point defence, one small
(enums +gun_type 0
	(enum scale gun guns rate wide))
(defq +gun_types `'(,(list +gun_large +gun_large 2 (n2d 0.26) (n2d 1.2))
	,(list (n2d 0.7) +gun_small 2 (n2d 0.7) (n2d 1.6)) ,(list +gun_small +gun_small 1 (n2d 2.1) (n2d 1.6))))

;a main gun's: its tub's radius and height; its house, how wide, high
;and long and its chamfer; its trunnion axle, its radius and how far
;ahead of the house's middle; each gun's cradle on it, how wide, high and
;long and how much of it ahead of the axle; its emitter, short, a
;laser's, how long and its radius, and its lens collar's; and a single
;gun's yoke, its arms' thickness and how far over its house its axle is
(defq +tub_radius (n2d 4.5) +tub_high (n2d 2.5) +house_wide (n2d 6) +house_high +double_3 +house_long (n2d 7)
	+house_cut (n2d 0.8) +axle_radius (n2d 0.5) +axle_ahead (n2d 1.2)
	+cradle_wide (n2d 1.4) +cradle_high (n2d 1.6) +cradle_long +double_4 +cradle_ahead (n2d 2.5)
	+emitter_long (n2d 3.5) +emitter_radius (n2d 0.6) +lens_radius (n2d 0.85) +lens_long (n2d 0.7)
	+arm_thick (n2d 0.5) +yoke_up (n2d 1.8))

;the lift its guns have, least and most; how far off a place is locked
;on to; the share of looks it is; how long a battery scans before it
;looks, tracks once locked, and scans after, each least and most,
;seconds; and how fast its scan goes round
(defq +lift_least (n2d -0.09) +lift_most (n2d 1.4) +lock_far (n2d 1500) +lock_share (n2d 0.35)
	+scan_least +double_3 +scan_most (n2d 8) +track_least +double_4 +track_most (n2d 9)
	+rest_least (n2d 6) +rest_most (n2d 12) +scan_rate (n2d 0.35))

;when a battery tracking fires, for now to be seen: its guns turned and
;lifted no further than so far off its aim, radians, and so long after it
;last fired, least and most, seconds
(defq +fire_near (n2d 0.06) +fire_least (n2d 1.5) +fire_most +double_4)

;how far from a battery its line of fire is kept clear of its host, past
;the most of any host
(defq +fire_far (n2d 400))

;how far down a line at the least a battery's guns lift falls each metre
;out, more than (tan +lift_least)
(defq +below_least (n2d 0.1))

;where a battery's shots go, Armour's foes': to be seen, not felt, most
;close by in front of what it tracks, on the line out from it the way it
;looks, so far and so much more, most near the least, and so far about
;that line at most; the share aimed at it, so far about it at most
(defq +aim_true (n2d 0.05) +aim_spread (n2d 1.5) +aim_first (n2d 20) +aim_more (n2d 40) +aim_wander (n2d 10))

;the ways round a battery's least lifts are of, each the way at its
;middle; how far clear of its host a gun keeps, metres; how near ahead of
;its axle a thing is taken as, so none is at no distance; and how many
;ways round, either side, a turn's least lift is the most of
(defq +yaw_ways 72 +yaw_way (/ +double_2pi (n2d +yaw_ways)) +clear_margin (n2d 0.3) +clear_near (n2d 0.2))

;a battery's frame's ways
(defq +battery_x (doubles +double_1 +double_0 +double_0) +battery_y (doubles +double_0 +double_1 +double_0)
	+battery_ahead (doubles +double_0 +double_0 +double_-1))

(defun battery-facing (up)
	; (battery-facing up) -> quat
	;the turn of a battery's mount on its host, standing out of it the way
	;up, its guns ahead at no turn the host's -z, or its x if it stands
	;along z, which is no way across it
	(quat-frame (if (> (abs (third up)) +double_1/2) +battery_x +battery_ahead) up))

(defun battery-tub (s at up type)
	; (battery-tub s at up type)
	;a battery's tub, its ring, on its host at at, standing out of it the
	;way up, into the host's solid s
	(enum-bind +gun_type (elem-get +gun_types type) scale)
	(member-tube s (nums-sub at (nums-scale up +double_1)) (nums-add at (nums-scale up (* +tub_high scale)))
		(* +tub_radius scale) 8 (if (> (abs (third up)) +double_1/2) +battery_x (const (doubles +double_0 +double_0 +double_1)))
		+kind_hull (const station-marks)))

(defun battery-gun (s axle big)
	; (battery-gun s axle big)
	;a gun, the one part every type is armed with, of a size, +gun_large
	;or +gun_small, on its trunnion axle at axle: its cradle about the
	;axle, its emitter ahead out of it and its lens collar, painted
	(defq ahead (nums-scale +battery_ahead big) front (nums-add axle (nums-scale ahead +cradle_ahead))
		muzzle (nums-add front (nums-scale ahead +emitter_long)))
	(member-box s (nums-sub axle (nums-scale ahead (- +cradle_long +cradle_ahead))) front
		(* +cradle_wide big) (* +cradle_high big) +battery_y +kind_hull (const station-marks))
	(member-tube s front muzzle (* +emitter_radius big) 8 +battery_y +kind_gun (const station-marks))
	(member-tube s (nums-sub muzzle (nums-scale ahead +lens_long)) muzzle (* +lens_radius big) 8 +battery_y
		+kind_gun (const station-marks)))

(defun battery-axle (type)
	; (battery-axle type) -> doubles
	;where a type's trunnion axle is in its house's frame, its joint
	(enum-bind +gun_type (elem-get +gun_types type) scale guns)
	(defq high (* +house_high scale))
	(if (= guns 2)
		(doubles +double_0 (* high +double_1/2) (neg (* +axle_ahead scale)))
		(doubles +double_0 (+ high (* +yoke_up scale)) +double_0)))

(defun battery-out (type)
	; (battery-out type) -> double
	;how far out either side of its turret's middle a type's axle reaches:
	;two guns outboard of its house, or one in its yoke, between its arms
	(enum-bind +gun_type (elem-get +gun_types type) scale gun guns)
	(if (= guns 2)
		(+ (* +house_wide scale +double_1/2) (* (+ +cradle_wide +double_1/2) gun))
		(+ (* +cradle_wide gun +double_1/2) (* +arm_thick scale))))

(defun battery-sweep (type)
	; (battery-sweep type) -> (ahead high reach radius lines)
	;what a type's guns sweep, in its mount's frame as its house turns:
	;their axle so far ahead of the house's middle and so high, each gun
	;reaching so far ahead of it, so round and its margin, and across the
	;axle where each gun's line is
	(enum-bind +gun_type (elem-get +gun_types type) scale gun guns)
	(bind '(& high back) (battery-axle type))
	(defq line (- (battery-out type) (* +cradle_wide gun +double_1/2)))
	(list (neg back) (+ high (* +tub_high scale)) (* (+ +cradle_ahead +emitter_long) gun) (+ (* +lens_radius gun) +clear_margin)
		(if (= guns 2) (list (neg line) line) (list +double_0))))

(defun battery-host (verts stride)
	; (battery-host verts stride) -> ((middle radius p0 p1 p2) ...)
	;a host's triangles, of the corners of a solid, verts, each stride long,
	;its place first: each its middle, how far its corners are from it at
	;most, and its corners, (battery-clear)
	(defq out (list) tri (* stride 3))
	(times (/ (length verts) tri)
		(defq o (* (!) tri) p0 (slice verts o (+ o 3)) o (+ o stride) p1 (slice verts o (+ o 3))
			o (+ o stride) p2 (slice verts o (+ o 3)) mid (nums-scale (nums-add (nums-add p0 p1) p2) (const (/ +double_1 +double_3))))
		(push out (list mid (max (vec-dist mid p0) (vec-dist mid p1) (vec-dist mid p2)) p0 p1 p2)))
	out)

(defun battery-clear (type at up host &optional out)
	; (battery-clear type at up host [out]) -> doubles
	;the least a battery's guns lift, each of +yaw_ways ways round, so none
	;goes through its host, (battery-host), or with out, so no line of them
	;meets it so far out from the axle, its line of fire clear: of each
	;triangle near it, not all below the least its guns lift, the highest
	;it could lift them first, and none that could not lift them more than
	;they are each way round it is across, cut
	;by the planes along each gun, its line and either side of it by its
	;radius, the most of the lift that takes the gun over each end of the
	;cut, where along the gun it is, and of each corner between those
	;planes; more than +lift_most, a way it can not face
	(bind '(ahead high reach radius lines) (battery-sweep type))
	(defq turn (quat-conj (battery-facing up)) least (doubles) wide (+ (abs (first lines)) radius)
		tip (ifn out (+ ahead reach)) far (+ tip wide)
		need (lambda (f h)
			(when (<= ahead f tip)
				(atan2 (+ (- h high) radius) (max (- f ahead) +clear_near))))
		cover (lambda (k lift)
			(and lift (> lift (elem-get least k)) (elem-set least k lift))))
	(times +yaw_ways (push least +lift_least))
	;the most each could lift them: as high as it is, as near as it is out
	;from the axle, along a line, and below it, as far out as it can be
	(defq could (lambda (d v size)
			(defq top (+ (- (+ v size) high) radius) out (- d size) up_most (+ (abs v) size)
				round (if (> out +double_0) (sqrt (max +double_0 (- (* out out) (* up_most up_most)))) +double_0)
				along (sqrt (max +double_0 (- (* round round) (* wide wide)))))
			(if (>= top +double_0)
				(atan2 top (max (- along ahead) +clear_near))
				(atan2 top (max (- (min tip (+ d size)) ahead) +clear_near))))
		near (list))
	(each (lambda ((mid size &rest corners))
			(and (< (defq d (vec-dist mid at)) (+ far size))
				(> (+ (defq v (nums-dot (nums-sub mid at) up)) size) (- high radius (* (+ d size) +below_least)))
				(push near (cat (list (could d v size)) corners))))
		host)
	(each (lambda ((top p0 p1 p2))
			(defq ps (map (# (quat-vec3-rot turn (nums-sub %0 at))) (list p0 p1 p2))
				yaws (map (lambda ((x & z)) (atan2 (neg x) (neg z))) ps)
				rounds (map (lambda ((x & z)) (sqrt (+ (* x x) (* z z)))) ps)
				y0 (first yaws) offs (map (# (rig-slew y0 %0 +double_pi)) yaws)
				lo (reduce (const min) offs) hi (reduce (const max) offs) near (reduce (const min) rounds))
			;the ways round it is across a gun's line: all of them if it is
			;round the axle or about it
			(defq spread (if (< near (+ wide +clear_near)) +double_pi (asin (/ wide near)))
				all (or (= spread +double_pi) (> (- hi lo) +double_pi))
				k0 (if all 0 (n2i (floor (/ (- lo spread) +yaw_way))))
				k1 (if all +yaw_ways (inc (n2i (ceil (/ (+ hi spread) +yaw_way))))))
			;none it could lift more, none to cover
			(defq k k0)
			(while (and (< k k1) (>= (elem-get least (num-wrap k +yaw_ways)) top)) (setq k (inc k)))
			(if (= k k1) (setq k0 k1))
			(times (- k1 k0)
				(defq k (+ k0 (!)) a (* (n2d k) +yaw_way) sn (sin a) cs (cos a) way (num-wrap k +yaw_ways)
					fs (map (lambda ((x & z)) (- (neg (* x sn)) (* z cs))) ps)
					ss (map (lambda ((x & z)) (- (* x cs) (* z sn))) ps)
					hs (map (const second) ps))
				(each (lambda (line)
						;its corners between the planes
						(each (lambda (f s h) (if (<= (abs (- s line)) radius) (cover way (need f h)))) fs ss hs)
						;its cuts by them, each end, or where it meets either end
						;of the gun
						(each (lambda (c)
								(defq cut (list))
								(each (lambda (i j)
										(defq si (- (elem-get ss i) c) sj (- (elem-get ss j) c))
										(when (< (* si sj) +double_0)
											(defq t (/ si (- si sj)) fi (elem-get fs i) ha (elem-get hs i))
											(push cut (list (+ fi (* t (- (elem-get fs j) fi))) (+ ha (* t (- (elem-get hs j) ha)))))))
									'(0 1 2) '(1 2 0))
								(when (= (length cut) 2)
									(bind '((f0 h0) (f1 h1)) cut)
									(when (and (> (max f0 f1) ahead) (< (min f0 f1) tip))
										(unless (= f0 f1)
											(each (lambda (end)
													(defq t (/ (- end f0) (- f1 f0)))
													(when (< +double_0 t +double_1)
														(cover way (need end (+ h0 (* t (- h1 h0)))))))
												(list ahead tip)))
										(cover way (need f0 h0)) (cover way (need f1 h1)))))
							(list (- line radius) line (+ line radius))))
					lines)))
		(sort near (# (if (> (first %0) (first %1)) -1 1))))
	least)

(defun battery-between (ways)
	; (battery-between ways) -> doubles
	;of the least its guns lift each way round, (battery-clear), the most
	;of each way and the next, for a yaw between them, (battery-least)
	(map (# (max %0 (elem-get ways (% (inc (!)) +yaw_ways)))) ways))

(defun battery-least (ways yaw)
	; (battery-least ways yaw) -> double
	;the least a battery's guns lift turned yaw, no more than a turn and a
	;half either way, of ways, its +battery_clear, or its +battery_fire, to
	;fire, each of (battery-between)
	(elem-get ways (% (+ (n2i (floor (/ yaw +yaw_way))) (const (* +yaw_ways 2))) +yaw_ways)))

(defun battery-path (ways from off)
	; (battery-path ways from off) -> double
	;the most its guns must lift turning from from by off, of every way
	;round on the way, more than +lift_most if one of them it can not face
	(defq most (battery-least ways from) step (if (< off +double_0) (neg +yaw_way) +yaw_way))
	(times (n2i (floor (/ (abs off) +yaw_way))) (setq most (max most (battery-least ways (+ from (* step (n2d (inc (!)))))))))
	(max most (battery-least ways (+ from off))))

(defun battery-turn (b to_yaw to_lift dt)
	; (battery-turn b to_yaw to_lift dt) -> b
	;a battery turned toward to_yaw and lifted toward to_lift, no faster
	;than its type does: the short way round, or the long way if the short
	;crosses a way it can not face, or not at all if both do; its guns
	;lifted over all that is in the way first, and never lower than they
	;clear where they are
	(enum-bind +battery b type clear yaw lift)
	(enum-bind +gun_type (elem-get +gun_types type) rate)
	(defq most (* rate dt) off (- (rig-slew yaw to_yaw +double_pi) yaw) over (battery-path clear yaw off))
	(when (> over +lift_most)
		(defq back (- off (* +double_2pi (if (< off +double_0) +double_-1 +double_1))) over_back (battery-path clear yaw back))
		(setq off (if (> over_back +lift_most) +double_0 back) over (if (> over_back +lift_most) (battery-least clear yaw) over_back)))
	(defq goal (min +lift_most (max to_lift over)) next (+ yaw (max (neg most) (min most off))) least (battery-least clear next))
	;turned only once lifted clear of where it turns to
	(if (< lift (- least +clear_near)) (setq next yaw least (battery-least clear yaw)))
	(elem-set b +battery_yaw (rig-slew +double_0 next +double_pi))
	(elem-set b +battery_lift (max (min +lift_most least) (rig-slew lift goal most)))
	b)

(defun battery-house (type)
	; (battery-house type) -> floats
	;a type's house, from the top of its tub, turning about its up: and a
	;single gun's yoke, its arms up from it either side of its axle
	(enum-bind +gun_type (elem-get +gun_types type) scale gun guns)
	(defq s (solid-make) high (* +house_high scale) half (* +house_wide scale +double_1/2) long (* +house_long scale +double_1/2)
		mid (doubles +double_0 (* high +double_1/2) +double_0) house (station-hull half (* high +double_1/2) (* +house_cut scale) +kind_hull))
	(sweep-along s (member-spine (nums-add mid (doubles +double_0 +double_0 long)) (nums-sub mid (doubles +double_0 +double_0 long)) +battery_y)
		0 1 (lambda (i) house) (const station-marks))
	(when (= guns 1)
		(defq axle (battery-axle type) arm (+ (* +cradle_wide gun +double_1/2) (* +arm_thick scale +double_1/2)))
		(each (lambda (side)
				(defq x (nums-scale +battery_x (* side arm)))
				(member-box s (nums-add (doubles +double_0 high +double_0) x) (nums-add (nums-add axle (nums-scale +battery_y (* +cradle_high gun +double_1/2))) x)
					(* +arm_thick scale) (* +cradle_long gun +double_1/2) +battery_ahead +kind_hull (const station-marks)))
			(list +double_1 +double_-1)))
	(station-solid s))

(defun battery-guns (type)
	; (battery-guns type) -> floats
	;a type's guns, from the middle of their axle, lifting about it: its
	;axle, and two guns, one outboard of the house at each end of it, or
	;one in its yoke
	(enum-bind +gun_type (elem-get +gun_types type) gun guns)
	(defq s (solid-make) zero (doubles +double_0 +double_0 +double_0) out (battery-out type))
	(member-tube s (nums-scale +battery_x (neg out)) (nums-scale +battery_x out) (* +axle_radius gun) 6 +battery_ahead
		+kind_hull (const station-marks))
	(if (= guns 2)
		(each (lambda (side) (battery-gun s (nums-scale +battery_x (* side (- out (* +cradle_wide gun +double_1/2)))) gun))
			(list +double_1 +double_-1))
		(battery-gun s zero gun))
	(station-solid s))

(defun battery-meshes ()
	; (battery-meshes) -> (floats ...)
	;each type's house and guns, in turn, as the station's shaders take them
	(defq out (list))
	(times +gun_size (push out (battery-house (!)) (battery-guns (!))))
	out)

(defun battery-new (type at mount clear fire)
	; (battery-new type at mount clear fire) -> battery
	;a battery of a type at at on its host, its mount turned so, the least
	;its guns lift each way round, and to fire, (battery-between): its guns
	;ahead, lifted as little as they may there, scanning
	(enum-bind +gun_type (elem-get +gun_types type) scale)
	(list type at mount (nums-add at (quat-vec3-rot mount (nums-scale +battery_y (* +tub_high scale)))) (battery-axle type)
		clear fire +double_0 (min +lift_most (battery-least clear +double_0))
		:nil +double_0 (* +double_2pi (rnd-unit)) +double_0 :nil (doubles +double_0 +double_0 +double_0)))

(defun battery-twin (b)
	; (battery-twin b) -> battery
	;a battery the same as b, on a host the same as its, the ways it may
	;face shared, but its own, (battery-new)
	(enum-bind +battery b type at mount clear fire)
	(battery-new type at mount clear fire))

(defun battery-pose (b)
	; (battery-pose b) -> (house_turn guns_at guns_turn)
	;a battery as it is now in its host's frame: how its house is turned,
	;on its +battery_base, where its guns' axle is and how they are turned
	(enum-bind +battery b mount base axle yaw lift)
	(defq half_yaw (* yaw +double_1/2) half_lift (* lift +double_1/2)
		;turns about y and x, a (quat-axis-angle) each
		turned (quat-mul mount (doubles (cos half_yaw) +double_0 (sin half_yaw) +double_0)))
	(list turned (nums-add base (quat-vec3-rot turned axle)) (quat-mul turned (doubles (cos half_lift) (sin half_lift) +double_0 +double_0))))

(defun battery-mark (way)
	; (battery-mark way) -> doubles
	;where a battery's next shot goes from what it tracks, looking the way
	;way: now and then at it, else close by in front of it, (+aim_first)
	(if (< (rnd-unit) +aim_true)
		(nums-scale (rnd-way) (* +aim_spread (rnd-unit)))
		(nums-add (nums-scale way (+ +aim_first (* +aim_more (defq r (rnd-unit)) r))) (nums-scale (rnd-way) (* +aim_wander (rnd-unit))))))

(defun battery-step (b host_at host_turn dt seconds target way vel pace)
	; (battery-step b host_at host_turn dt seconds target way vel pace) -> b
	;a battery on its host, the host's place and turn in the world, its
	;house turned and its guns lifted toward its aim, (battery-turn):
	;along its scan, or tracking target, a place in
	;the world, once locked on to it. Now and then, when its time is up, a
	;scan looks for target, near enough and where its guns lift to, and
	;locks on a share of the times; tracking ends when its time is up or
	;target is out of reach, and it scans again; tracking and on its aim,
	;its line of fire clear of its host, (battery-least), it fires,
	;+battery_firing, now and then: at its mark by target,
	;looking the way way, (battery-mark), led by how far target goes at vel
	;while its bolt flies at pace, and picks its next
	(enum-bind +battery b type at mount tracking until phase next firing mark)
	(defq aim :nil)
	;where target is only as it is tracked, or a scan's time is up
	(when (or tracking (> seconds until))
		(defq from (nums-add host_at (quat-vec3-rot host_turn at)) off (nums-sub target from)
			facing (quat-conj (quat-mul host_turn mount))
			in_reach (and (< (vec-length off) +lock_far) (> (second (rig-aim (quat-vec3-rot facing off))) +lift_least))
			aim (rig-aim (quat-vec3-rot facing (nums-sub (nums-add (nums-add target mark) (nums-scale vel (/ (vec-length off) pace))) from))))
		(cond
			(tracking
				(if (or (> seconds until) (not in_reach))
					(setq tracking :nil until (+ seconds (rnd-between +rest_least +rest_most)))))
			((and in_reach (< (rnd-unit) +lock_share))
				(setq tracking :t until (+ seconds (rnd-between +track_least +track_most)) mark (battery-mark way)))
			((setq until (+ seconds (rnd-between +scan_least +scan_most)))))
		(elem-set b +battery_tracking tracking)
		(elem-set b +battery_until until))
	(unless tracking
		(enum-bind +gun_type (elem-get +gun_types type) wide)
		(setq aim (list (* wide (sin (+ (* seconds +scan_rate) phase)))
			(+ (const (n2d 0.35)) (* +double_1/4 (sin (+ (* seconds (const (n2d 0.21))) (* phase (const (n2d 1.7))))))))))
	(battery-turn b (first aim) (second aim) dt)
	(when (or tracking firing)
		;tracking and on its aim, now and then it fires
		(enum-bind +battery b fire yaw lift)
		(setq firing (and tracking (> seconds next)
			(< (abs (rig-slew +double_0 (- yaw (first aim)) +double_pi)) +fire_near)
			(< (abs (- lift (second aim))) +fire_near)
			(>= lift (battery-least fire yaw))))
		(if firing (setq next (+ seconds (rnd-between +fire_least +fire_most)) mark (battery-mark way)))
		(elem-set b +battery_mark mark)
		(elem-set b +battery_next next)
		(elem-set b +battery_firing firing))
	b)

(defun battery-muzzles (b host_at host_turn)
	; (battery-muzzles b host_at host_turn) -> ((at way) ...)
	;where each of a battery's guns' muzzles is now in the world, its host
	;there and turned so, and the way its guns look
	(bind '(& reach & lines) (rest (battery-sweep (elem-get b +battery_type))))
	(bind '(& guns_at guns_turn) (battery-pose b))
	(defq turned (quat-mul host_turn guns_turn) from (nums-add host_at (quat-vec3-rot host_turn guns_at))
		way (quat-vec3-rot turned (const (doubles +double_0 +double_0 +double_-1))))
	(map (lambda (line) (list (nums-add from (quat-vec3-rot turned (doubles line +double_0 (neg reach)))) way)) lines))

(defun battery-bolt (b)
	; (battery-bolt b) -> double
	;how wide a battery's bolt is, its emitter's
	(* +emitter_radius +double_2 (elem-get (elem-get +gun_types (elem-get b +battery_type)) +gun_type_gun)))

(defun battery-insts (guns host_at host_turn)
	; (battery-insts guns host_at host_turn) -> (:nil | insts ...)
	;the batteries of a host, one not come yet :nil, as they are now, the
	;host there and turned so: for each of (battery-meshes) a floats of
	;its instances, where each is, 1, and its turn, x y z w,
	;battery_vertex.shader, or :nil if there are none. Each is posed in
	;the host's frame and all of them moved as one, (quat-place)
	(defq insts (list) inst (lambda (k (x y z) (qw qx qy qz))
		(push (elem-get insts k) (doubles x y z +double_1 qx qy qz qw))))
	(times +battery_meshes (push insts (list)))
	(each (lambda (b)
			(when b
				(bind '(house_turn guns_at guns_turn) (battery-pose b))
				(defq k (* (elem-get b +battery_type) 2))
				(inst k (elem-get b +battery_base) house_turn)
				(inst (inc k) guns_at guns_turn)))
		guns)
	(map (# (if (nempty? %0) (quat-place (nums-convert (apply (const cat) %0) (floats)) 8 host_at host_turn))) insts))

(defun battery-mount (row)
	; (battery-mount row) -> (at up)
	;where a battery of a row of a host's table stands on it, (x y z ux uy
	;uz type), x y z its place, decimetres, and ux uy uz the way it stands
	;out: its place, metres, and that way
	(bind '(x y z ux uy uz &ignore) row)
	(list (nums-scale (doubles (n2d x) (n2d y) (n2d z)) +double_1/10) (vec-norm (doubles (n2d ux) (n2d uy) (n2d uz)))))

(defun battery-tubs (s rows)
	; (battery-tubs s rows)
	;the tubs of the batteries of a host's rows, each its place on it, the
	;way it stands out and its type, (battery-mount), into its solid s
	(each (lambda (row)
			(bind '(at up) (battery-mount row))
			(battery-tub s at up (last row)))
		rows))

(defun battery-table (row host)
	; (battery-table row host) -> doubles
	;the least the guns of a battery of a row of its host's table,
	;(battery-mount), lift each way round, clear of host, (battery-host),
	;then to fire, (battery-clear): seconds of work for all of a ship's,
	;so Fleet's farm makes them, ./child.lisp, and keeps them
	(bind '(at up) (battery-mount row))
	(cat (battery-clear (last row) at up host) (battery-clear (last row) at up host +fire_far)))

(defun battery-of (row table)
	; (battery-of row table) -> battery
	;a battery of a row of its host's table, (battery-mount), the ways it
	;may face its table, (battery-table)
	(bind '(at up) (battery-mount row))
	(battery-new (last row) at (battery-facing up) (battery-between (slice table 0 +yaw_ways))
		(battery-between (slice table +yaw_ways (* +yaw_ways 2)))))
