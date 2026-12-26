;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Batteries: guns that turn and lift on what carries them, a ship, a
; station, a robot, its host, and never go through it nor shoot it. One is
; three storeys, each turning on the one before: its base, fixed to its
; host; its house, turning about the base's up; and its guns on their
; axle, lifting about it. In their frames, as a bone's, ./bones.inc: x
; right, y up and minus z ahead.
;
; A make, +make, is what is the same of all of a kind: its sizes, how fast
; it turns, and what its guns sweep. A battery, +battery, is one of them
; on its host, and has a place for what the app keeps of it, +battery_own.
;
; Its field of fire is a table of the host's own triangles, (battery-host):
; for each way round it faces, the least its guns lift to clear what of its
; host is near, (battery-clear), and with a distance, to have their line of
; fire clear of it. (battery-turn) turns it to where it is to look by that:
; its guns lifted over what is in the way before it turns across it, and
; the long way round a way it can not face at all.
;
;	(defq host (battery-host verts stride) clear (battery-clear make at up host))
;	(defq b (battery-new make at (battery-facing up) (battery-between clear)
;		(battery-between (battery-clear make at up host far))))
;	(battery-turn b yaw lift dt)
;	(battery-muzzles b host_at host_turn)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/quaternion.inc")
(import "./bones.inc")

;a make: the app's number of it; how high over where it stands its house
;turns, and where its guns' axle is in its house's frame; how fast it
;turns and lifts, radians a second; what its guns sweep as it turns: their
;axle so far ahead of the house's middle and so high over where it stands,
;each gun reaching so far ahead of it, so round and how far clear it is to
;be, and across the axle where each gun's line is; and how near ahead of
;its axle a thing is taken as, so none is at no distance; and how far they
;lift, least and most, radians
(enums +make 0
	(enum kind base axle rate ahead high reach radius lines near low top))

;a battery: its make, its place on its host and its mount's turn there,
;where its house turns, in its host's frame, where its guns' axle is in
;its house's, the least its guns lift each way round, and to fire, its line
;of fire clear of its host, both by (battery-between), and how far its
;house is turned and its guns lifted; and what the app keeps of it
(enums +battery 0
	(enum make at mount base axle clear fire yaw lift own))

;the ways round a battery's least lifts are of, each the way at its
;middle
(defq +yaw_ways 72 +yaw_way (/ +double_2pi (n2d +yaw_ways)))

;a battery's frames' ways: x right, y up and minus z ahead
(defq +battery_x (doubles +double_1 +double_0 +double_0) +battery_y (doubles +double_0 +double_1 +double_0)
	+battery_ahead (doubles +double_0 +double_0 +double_-1))

;module
(env-push)

;how far under the least there is where it turns to its guns may be as it
;turns
(defq +lift_slack (n2d 0.2))

(defun battery-facing (up)
	; (battery-facing up) -> quat
	;the turn of a battery's mount on its host, standing out of it the way
	;up, its guns ahead at no turn the host's -z, or its x if it stands
	;along z, which is no way across it
	(quat-frame (if (> (abs (third up)) +double_1/2) +battery_x +battery_ahead) up))

(defun battery-host (verts stride)
	; (battery-host verts stride) -> ((middle radius p0 p1 p2) ...)
	;a host's triangles, of the corners of a solid, verts, each stride long,
	;its place first: each its middle, how far its corners are from it at
	;most, and its corners, (battery-clear)
	(defq out (list) tri (* stride 3))
	(times (/ (length verts) tri)
		(if (= (logand (!) 31) 0) (task-slice))
		(defq o (* (!) tri) p0 (slice verts o (+ o 3)) o (+ o stride) p1 (slice verts o (+ o 3))
			o (+ o stride) p2 (slice verts o (+ o 3)) mid (nums-scale (nums-add (nums-add p0 p1) p2) (const (/ +double_1 +double_3))))
		(push out (list mid (max (vec-dist mid p0) (vec-dist mid p1) (vec-dist mid p2)) p0 p1 p2)))
	out)

(defun battery-clear (make at up host &optional out mount)
	; (battery-clear make at up host [out mount]) -> doubles
	;the least a battery's guns lift, each of +yaw_ways ways round, so none
	;goes through its host, (battery-host), its mount turned so, or as
	;(battery-facing) has it, or with out, so no line of them
	;meets it so far out from the axle, its line of fire clear: of each
	;triangle near it, not all below the least its guns lift, the highest
	;it could lift them first, and none that could not lift them more than
	;they are each way round it is across, the other tasks of the node given a
	;turn between them, (task-slice), cut
	;by the planes along each gun, its line and either side of it by its
	;radius, the most of the lift that takes the gun over each end of the
	;cut, where along the gun it is, and of each corner between those
	;planes; more than its make lifts, a way it can not face
	(enum-bind +make make ahead high reach radius lines near low top)
	;how far down a line at the least they lift falls each metre out, and a bit
	(defq below (+ (/ (sin (max +double_0 (neg low))) (cos low)) (const (n2d 0.01))) near_least near turn (quat-conj (ifn mount (battery-facing up))) least (doubles) wide (+ (abs (first lines)) radius)
		tip (ifn out (+ ahead reach)) far (+ tip wide)
		need (lambda (f h)
			(when (<= ahead f tip)
				(atan2 (+ (- h high) radius) (max (- f ahead) near_least))))
		cover (lambda (k lift)
			(and lift (> lift (elem-get least k)) (elem-set least k lift))))
	(times +yaw_ways (push least low))
	;the most each could lift them: as high as it is, as near as it is out
	;from the axle, along a line, and below it, as far out as it can be
	(defq could (lambda (d v size)
			(defq top (+ (- (+ v size) high) radius) out (- d size) up_most (+ (abs v) size)
				round (if (> out +double_0) (sqrt (max +double_0 (- (* out out) (* up_most up_most)))) +double_0)
				along (sqrt (max +double_0 (- (* round round) (* wide wide)))))
			(if (>= top +double_0)
				(atan2 top (max (- along ahead) near_least))
				(atan2 top (max (- (min tip (+ d size)) ahead) near_least))))
		near (list))
	(each (lambda ((mid size &rest corners))
			(if (= (logand (!) 31) 0) (task-slice))
			(and (< (defq d (vec-dist mid at)) (+ far size))
				(> (+ (defq v (nums-dot (nums-sub mid at) up)) size) (- high radius (* (+ d size) below)))
				(push near (cat (list (could d v size)) corners))))
		host)
	(each (lambda ((top p0 p1 p2))
			(task-slice)
			(defq ps (map (# (quat-vec3-rot turn (nums-sub %0 at))) (list p0 p1 p2))
				yaws (map (lambda ((x y z)) (atan2 (neg x) (neg z))) ps)
				rounds (map (lambda ((x y z)) (sqrt (+ (* x x) (* z z)))) ps)
				y0 (first yaws) offs (map (# (rig-slew y0 %0 +double_pi)) yaws)
				lo (reduce (const min) offs) hi (reduce (const max) offs) near (reduce (const min) rounds))
			;the ways round it is across a gun's line: all of them if it is
			;round the axle or about it
			(defq spread (if (< near (+ wide near_least)) +double_pi (asin (/ wide near)))
				all (or (= spread +double_pi) (> (- hi lo) +double_pi))
				k0 (if all 0 (n2i (floor (/ (- lo spread) +yaw_way))))
				k1 (if all +yaw_ways (inc (n2i (ceil (/ (+ hi spread) +yaw_way))))))
			;none it could lift more, none to cover
			(defq k k0)
			(while (and (< k k1) (>= (elem-get least (num-wrap k +yaw_ways)) top)) (setq k (inc k)))
			(if (= k k1) (setq k0 k1))
			(times (- k1 k0)
				(defq k (+ k0 (!)) a (* (n2d k) +yaw_way) sn (sin a) cs (cos a) way (num-wrap k +yaw_ways)
					fs (map (lambda ((x y z)) (- (neg (* x sn)) (* z cs))) ps)
					ss (map (lambda ((x y z)) (- (* x cs) (* z sn))) ps)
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
	(apply (const doubles) (map (# (max %0 (elem-get ways (% (inc (!)) +yaw_ways)))) ways)))

(defun battery-least (ways yaw)
	; (battery-least ways yaw) -> double
	;the least a battery's guns lift turned yaw, no more than a turn and a
	;half either way, of ways, its +battery_clear, or its +battery_fire, to
	;fire, each of (battery-between)
	(elem-get ways (% (+ (n2i (floor (/ yaw +yaw_way))) (const (* +yaw_ways 2))) +yaw_ways)))

(defun battery-path (ways from off)
	; (battery-path ways from off) -> double
	;the most its guns must lift turning from from by off, of every way
	;round on the way, more than they lift if one of them it can not face
	(defq most (battery-least ways from) step (if (< off +double_0) (neg +yaw_way) +yaw_way))
	(times (n2i (floor (/ (abs off) +yaw_way))) (setq most (max most (battery-least ways (+ from (* step (n2d (inc (!)))))))))
	(max most (battery-least ways (+ from off))))

(defun battery-turn (b to_yaw to_lift dt)
	; (battery-turn b to_yaw to_lift dt) -> b
	;a battery turned toward to_yaw and lifted toward to_lift, no faster
	;than its make does: the short way round, or the long way if the short
	;crosses a way it can not face, or not at all if both do; its guns
	;lifted over all that is in the way first, and never lower than they
	;clear where they are
	(enum-bind +battery b make clear yaw lift)
	(enum-bind +make make rate top)
	(defq most (* rate dt) off (- (rig-slew yaw to_yaw +double_pi) yaw) over (battery-path clear yaw off))
	(when (> over top)
		(defq back (- off (* +double_2pi (if (< off +double_0) +double_-1 +double_1))) over_back (battery-path clear yaw back))
		(setq off (if (> over_back top) +double_0 back) over (if (> over_back top) (battery-least clear yaw) over_back)))
	(defq goal (min top (max to_lift over)) next (+ yaw (max (neg most) (min most off))) least (battery-least clear next))
	;turned only once lifted clear of where it turns to
	(if (< lift (- least +lift_slack)) (setq next yaw least (battery-least clear yaw)))
	(elem-set b +battery_yaw (rig-slew +double_0 next +double_pi))
	(elem-set b +battery_lift (max (min top least) (rig-slew lift goal most)))
	b)

(defun battery-new (make at mount clear fire &optional own)
	; (battery-new make at mount clear fire [own]) -> battery
	;a battery of a make at at on its host, its mount turned so, the least
	;its guns lift each way round, and to fire, (battery-between): its guns
	;ahead, lifted as little as they may there; own the app's
	(enum-bind +make make base axle top)
	(list make at mount (nums-add at (quat-vec3-rot mount (nums-scale +battery_y base))) axle
		clear fire +double_0 (min top (battery-least clear +double_0)) own))

(defun battery-aim (b host_at host_turn place)
	; (battery-aim b host_at host_turn place) -> (yaw lift)
	;how far its house turns and its guns lift to look at a place in the world,
	;its host there and turned so
	(rig-aim (quat-vec3-rot (quat-conj (quat-mul host_turn (elem-get b +battery_mount)))
		(nums-sub place (nums-add host_at (quat-vec3-rot host_turn (elem-get b +battery_at)))))))

(defun battery-pose (b)
	; (battery-pose b) -> (house_turn guns_at guns_turn)
	;a battery as it is now in its host's frame: how its house is turned,
	;on its +battery_base, where its guns' axle is and how they are turned
	(enum-bind +battery b mount base axle yaw lift)
	(defq half_yaw (* yaw +double_1/2) half_lift (* lift +double_1/2)
		;turns about y and x, a (quat-axis-angle) each
		turned (quat-mul mount (doubles (cos half_yaw) +double_0 (sin half_yaw) +double_0)))
	(list turned (nums-add base (quat-vec3-rot turned axle)) (quat-mul turned (doubles (cos half_lift) (sin half_lift) +double_0 +double_0))))

(defun battery-muzzles (b host_at host_turn)
	; (battery-muzzles b host_at host_turn) -> ((at way) ...)
	;where each of a battery's guns' muzzles is now in the world, its host
	;there and turned so, and the way its guns look
	(enum-bind +make (elem-get b +battery_make) ahead high reach radius lines)
	(bind '(house guns_at guns_turn) (battery-pose b))
	(defq turned (quat-mul host_turn guns_turn) from (nums-add host_at (quat-vec3-rot host_turn guns_at))
		way (quat-vec3-rot turned (const (doubles +double_0 +double_0 +double_-1))))
	(map (lambda (line) (list (nums-add from (quat-vec3-rot turned (doubles line +double_0 (neg reach)))) way)) lines))

(defun battery-places (b &optional frame)
	; (battery-places b [frame]) -> ((at turn) ...)
	;where each storey of a battery is now, its base, its house and its
	;guns, and how it is turned, in its host's frame, or in the one that
	;frame is there, the host's place in it, (at turn)
	(bind '(house_turn guns_at guns_turn) (battery-pose b))
	(defq places (list (list (elem-get b +battery_at) (elem-get b +battery_mount)) (list (elem-get b +battery_base) house_turn) (list guns_at guns_turn)))
	(if frame
		(map (lambda ((at turn)) (list (nums-add (first frame) (quat-vec3-rot (second frame) at)) (quat-mul (second frame) turn))) places)
		places))

;module
(export-symbols '(battery-facing battery-host battery-clear battery-between battery-least battery-path battery-turn battery-new battery-aim battery-pose battery-muzzles battery-places))
(env-pop)
