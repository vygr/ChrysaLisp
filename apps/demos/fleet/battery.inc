;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the batteries: the guns the station and every ship carry,
; standard parts off the one line, fitted to any host, nothing of it
; knowing what. How one turns and lifts, clear of its host, is
; lib/physics/battery.inc's; here are its types, a make each, (battery-make),
; each made once as meshes, ./turret.inc, (turret-meshes), every battery of
; it an instance of them, and all of a host's moved as one to where it is,
; (battery-insts).
;
; Its types: the main battery's twin guns, outboard on an axle through its
; house, free to lift; the secondary's, a smaller house, the same; and the
; point defence's one, in a yoke over its house. A gun is one part off
; the line, of two sizes, the main battery's large, the rest's small, so
; what is shot off of any is the same: a laser's, a short emitter,
; painted white, a warning stripe down it, its end its lens, black,
; ./station_lit.shader.
;
; For now each scans its arc, and now and then locks on to a place, the
; fighter, and tracks it a while, then lets it go, (battery-step).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./turret.inc")
(import "lib/physics/bones.inc")
(import "lib/physics/battery.inc")
(import "lib/gpu/bolts.inc")
(import "lib/math/random.inc")

;what is Fleet's own of a battery, its +battery_own: whether it scans or
;tracks, till when, its own phase of its scan, when it may fire next,
;whether it fires now, and where its next shot goes from what it tracks
(enums +scan 0
	(enum tracking until phase next firing mark))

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

;where a battery's shots go, Armour's foes': to be seen, not felt, most
;close by in front of what it tracks, on the line out from it the way it
;looks, so far and so much more, most near the least, and so far about
;that line at most; the share aimed at it, so far about it at most
(defq +aim_true (n2d 0.05) +aim_spread (n2d 1.5) +aim_first (n2d 20) +aim_more (n2d 40) +aim_wander (n2d 10))

;how far clear of its host a gun keeps, metres; and how near ahead of its
;axle a thing is taken as
(defq +clear_margin (n2d 0.3) +clear_near (n2d 0.2))

(defun battery-row (at up type)
	; (battery-row at up type) -> row
	;a row of a host's table, (battery-mount), of a place, metres, the way
	;it stands out, a unit, and a type
	(cat (map (# (n2i (* %0 +double_10))) at) (map (# (n2i (* %0 (const (n2d 1000))))) up) (list type)))

(defun battery-tub (s at up type)
	; (battery-tub s at up type)
	;a battery's base as one tub, on its host at at, standing out of it the
	;way up, into the host's solid s, for what is to keep clear of it
	(enum-bind +gun_type (elem-get +gun_types type) scale)
	(member-tube s (nums-sub at (nums-scale up +tub_deep)) (nums-add at (nums-scale up (* +tub_high scale)))
		(* +tub_radius scale) 8 (if (> (abs (third up)) +double_1/2) +battery_x (const (doubles +double_0 +double_0 +double_1)))
		+kind_hull (const station-marks)))

(defun battery-make (type)
	; (battery-make type) -> make
	;a type as lib/physics/battery.inc has one, a +make: its house stands on its
	;tub, and its guns reach to their lenses
	(enum-bind +gun_type (elem-get +gun_types type) scale gun guns rate)
	(defq axle (battery-axle type) line (- (battery-out type) (* +cradle_wide gun +double_1/2)) base (* +tub_high scale))
	(list type base axle rate (neg (third axle)) (+ (second axle) base) (* (+ +cradle_ahead +emitter_long) gun) (+ (* +lens_radius gun) +clear_margin)
		(if (= guns 2) (list (neg line) line) (list +double_0)) +clear_near +lift_least +lift_most))
(defq *battery_makes* (map! (lambda () (battery-make (!))) '() 0 +gun_size))

(defun battery-type (b)
	; (battery-type b) -> num
	;which +gun it is
	(elem-get (elem-get b +battery_make) +make_kind))

(defun battery-scanner (make at mount clear fire)
	; (battery-scanner make at mount clear fire) -> battery
	;a (battery-new) that scans, its phase its own
	(battery-new make at mount clear fire
		(list :nil +double_0 (* +double_2pi (rnd-unit)) +double_0 :nil (doubles +double_0 +double_0 +double_0))))

(defun battery-twin (b)
	; (battery-twin b) -> battery
	;a battery the same as b, on a host the same as its, the ways it may
	;face shared, but its own, (battery-scanner)
	(enum-bind +battery b make at mount clear fire)
	(battery-scanner make at mount clear fire))

(defun battery-mark (way)
	; (battery-mark way) -> doubles
	;where a battery's next shot goes from what it tracks, looking the way
	;way: now and then at it, else close by in front of it, the library's
	;(bolt-mark), so far, +aim_first
	(bolt-mark way +aim_true +aim_spread +aim_first +aim_more +aim_wander))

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
	;+scan_firing, now and then: at its mark by target,
	;looking the way way, (battery-mark), led by how far target goes at vel
	;while its bolt flies at pace, and picks its next
	(enum-bind +battery b at own)
	(enum-bind +scan own tracking until phase next firing mark)
	(defq aim :nil)
	;where target is only as it is tracked, or a scan's time is up
	(when (or tracking (> seconds until))
		(defq from (nums-add host_at (quat-vec3-rot host_turn at)) off (nums-sub target from)
			in_reach (and (< (vec-length off) +lock_far) (> (second (battery-aim b host_at host_turn target)) +lift_least))
			aim (battery-aim b host_at host_turn (nums-add (nums-add target mark) (nums-scale vel (/ (vec-length off) pace)))))
		(cond
			(tracking
				(if (or (> seconds until) (not in_reach))
					(setq tracking :nil until (+ seconds (rnd-between +rest_least +rest_most)))))
			((and in_reach (< (rnd-unit) +lock_share))
				(setq tracking :t until (+ seconds (rnd-between +track_least +track_most)) mark (battery-mark way)))
			((setq until (+ seconds (rnd-between +scan_least +scan_most)))))
		(elem-set own +scan_tracking tracking)
		(elem-set own +scan_until until))
	(unless tracking
		(enum-bind +gun_type (elem-get +gun_types (battery-type b)) wide)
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
		(elem-set own +scan_mark mark)
		(elem-set own +scan_next next)
		(elem-set own +scan_firing firing))
	b)

(defun battery-bolt (b)
	; (battery-bolt b) -> double
	;how wide a battery's bolt is, its emitter's
	(* +emitter_radius +double_2 (elem-get (elem-get +gun_types (battery-type b)) +gun_type_gun)))

(defun battery-insts (guns host_at host_turn)
	; (battery-insts guns host_at host_turn) -> (:nil | insts ...)
	;the batteries of a host, one not come yet :nil, as they are now, the
	;host there and turned so: for each of (turret-meshes) a floats of
	;its instances, where each is, 1, and its turn, x y z w,
	;battery_vertex.shader, or :nil if there are none. Each is posed in
	;the host's frame and all of them moved as one, (quat-place)
	(defq insts (list) inst (lambda (k (x y z) (qw qx qy qz))
		(push (elem-get insts k) (doubles x y z +double_1 qx qy qz qw))))
	(times +battery_meshes (push insts (list)))
	(each (lambda (b)
			(when b
				(bind '(house_turn guns_at guns_turn) (battery-pose b))
				(defq k (* (battery-type b) +storey_size))
				(inst k (elem-get b +battery_at) (elem-get b +battery_mount))
				(inst (+ k +storey_house) (elem-get b +battery_base) house_turn)
				(inst (+ k +storey_guns) guns_at guns_turn)))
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
	;the bases of the batteries of a host's rows as tubs, each its place on
	;it, the way it stands out and its type, (battery-mount), into its
	;solid s, (battery-tub)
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
	(defq make (elem-get *battery_makes* (last row)))
	(cat (battery-clear make at up host) (battery-clear make at up host +fire_far)))

(defun battery-of (row table)
	; (battery-of row table) -> battery
	;a battery of a row of its host's table, (battery-mount), the ways it
	;may face its table, (battery-table)
	(bind '(at up) (battery-mount row))
	(battery-scanner (elem-get *battery_makes* (last row)) at (battery-facing up) (battery-between (slice table 0 +yaw_ways))
		(battery-between (slice table +yaw_ways (* +yaw_ways 2)))))
