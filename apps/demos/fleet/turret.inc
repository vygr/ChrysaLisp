;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the parts every turret is made of, the station's and every
; ship's, large and small: a base, segments of a ring and its turntable; a
; midsection, a house of plates about its power pack, and the arms of a
; yoke if its gun is over it; and its guns, each an axle, a cradle, a
; barrel and its lens. A part is one shape of one size, a turret of any
; type the same parts, more or fewer of them, larger or smaller.
;
; A turret is a tree of its own, lib/wreck/, that stands on what is under
; it, a bay of a hull or the station: three storeys, base, midsection and
; guns, each of its walls and its floor, of those parts, (turret-tree).
; What it is drawn by while nothing of it is lost, a mesh for each storey,
; as each turns on the one before, ./battery.inc, is those same parts
; joined, (turret-meshes), so it looks the same whole and as its parts.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/station.inc")
(import "lib/math/quaternion.inc")
(import "lib/wreck/tree.inc")

;the types: the main battery, the secondaries and the point defence; and
;of each its meshes, a storey each, the first of them its number thrice
(enums +gun 0
	(enum main second point))
(enums +storey 0
	(enum base house guns))
(defq +battery_meshes (* +gun_size +storey_size))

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

;a main gun's: its base's radius and height, how deep it is let into its
;host, and its ring's thickness; its house, how wide, high and long, its
;chamfer and its plates' thickness; its trunnion axle, its radius, how
;long, and how far ahead of the house's middle; each gun's cradle on it,
;how wide, high and long and how much of it ahead of the axle; its
;barrel, short, a laser's, how long and its radius, and its lens
;collar's; and a single gun's yoke, its arms' thickness and how far over
;its house its axle is
(defq +tub_radius (n2d 4.5) +tub_high (n2d 2.5) +tub_deep +double_1 +tub_thick (n2d 0.4) +house_wide (n2d 6) +house_high +double_3
	+house_long (n2d 7) +house_cut (n2d 0.8) +plate_thick (n2d 0.3) +axle_radius (n2d 0.5) +axle_long (n2d 2.4) +axle_ahead (n2d 1.2)
	+cradle_wide (n2d 1.4) +cradle_high (n2d 1.6) +cradle_long +double_4 +cradle_ahead (n2d 2.5)
	+emitter_long (n2d 3.5) +emitter_radius (n2d 0.6) +lens_radius (n2d 0.85) +lens_long (n2d 0.7)
	+arm_thick (n2d 0.5) +yoke_up (n2d 1.8))

;a turret's frames' ways: x right, y up and minus z ahead; and half a
;turn about each
(defq +battery_x (doubles +double_1 +double_0 +double_0) +battery_y (doubles +double_0 +double_1 +double_0)
	+battery_ahead (doubles +double_0 +double_0 +double_-1)
	+turned_no (doubles +double_1 +double_0 +double_0 +double_0) +turned_x (doubles +double_0 +double_1 +double_0 +double_0)
	+turned_y (doubles +double_0 +double_0 +double_1 +double_0) +turned_z (doubles +double_0 +double_0 +double_0 +double_1))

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

(defun turret-slab (from to up kind pts)
	; (turret-slab from to up kind pts) -> doubles
	;a part from from to to, of a section of points (across up), counter
	;clockwise, of a kind, as the station's shaders take it
	(defq s (solid-make) section (member-round (map (lambda ((x y)) (list x (neg y))) pts) kind))
	(sweep-along s (member-spine from to up) 0 1 (lambda (i) section) (const station-marks))
	(station-tangents (solid-verts s)))

(defun turret-round (radius from to)
	; (turret-round radius from to) -> ((across up) ...)
	;corners from to to of the eight round a circle
	(map! (lambda () (defq a (/ (* +double_pi (n2d (!))) +double_4)) (list (* radius (cos a)) (* radius (sin a)))) '() from to))

(defun turret-along (z)
	; (turret-along z) -> doubles
	(doubles +double_0 +double_0 z))

(defun turret-parts ()
	; (turret-parts) -> ((key doubles) ...)
	;the parts, each its key and its shape, a main gun's, as the station's
	;shaders take it: of the base about where it stands, a segment of its
	;ring and its turntable; of the house about its middle, a side, a
	;chamfer, its roof, an end and its power pack; an arm from its foot; and
	;of a gun, about its axle's middle, the axle, and about its own, its
	;cradle, its barrel and its lens
	(defq up +battery_y z +station_z w (* +house_wide +double_1/2) h (* +house_high +double_1/2) c +house_cut t +plate_thick
		l (* +house_long +double_1/2) wc (- w c) hc (- h c) wi (- w t) hi (- h t) in (- +tub_radius +tub_thick)
		back (turret-along (- l t)) front (turret-along (- t l)) muzzle (neg (+ +cradle_ahead +emitter_long))
		foot (nums-scale up (neg +tub_deep)) top (nums-scale up +tub_high)
		box (# (list (list %0 %1) (list (neg %0) %1) (list (neg %0) (neg %1)) (list %0 (neg %1)))))
	(list
		(list :ring (turret-slab foot top z +kind_hull (cat (turret-round +tub_radius 0 2) (reverse (turret-round in 0 2)))))
		(list :table (turret-slab (nums-sub top (nums-scale up t)) top z +kind_hull (turret-round in 0 8)))
		(list :side (turret-slab back front up +kind_hull (list (list w (neg hc)) (list w hc) (list wi hc) (list wi (neg hc)))))
		(list :chamfer (turret-slab back front up +kind_hull (list (list w hc) (list wc h) (list wc hi) (list wi hc))))
		(list :roof (turret-slab back front up +kind_hull (list (list wc h) (list (neg wc) h) (list (neg wc) hi) (list wc hi))))
		(list :end (turret-slab front (turret-along (neg l)) up +kind_hull
			(list (list w (neg hc)) (list w hc) (list wc h) (list (neg wc) h) (list (neg w) hc) (list (neg w) (neg hc)) (list (neg wc) (neg h)) (list wc (neg h)))))
		(list :power (turret-slab (turret-along +double_2) (turret-along +double_0) up +kind_gun (box +double_1 (* hi +double_1/2))))
		(list :arm (turret-slab (const (doubles +double_0 +double_0 +double_0)) (nums-scale up (+ +yoke_up (* +cradle_high +double_1/2))) +battery_ahead +kind_hull
			(box (* +arm_thick +double_1/2) (* +cradle_long +double_1/4))))
		(list :axle (turret-slab (nums-scale +battery_x (* +axle_long +double_-1/2)) (nums-scale +battery_x (* +axle_long +double_1/2)) +battery_ahead +kind_hull
			(map! (lambda () (defq a (/ (* +double_pi (n2d (!))) +double_3)) (list (* +axle_radius (cos a)) (* +axle_radius (sin a)))) '() 0 6)))
		(list :cradle (turret-slab (turret-along (- +cradle_long +cradle_ahead)) (turret-along (neg +cradle_ahead)) up +kind_hull
			(box (* +cradle_wide +double_1/2) (* +cradle_high +double_1/2))))
		(list :barrel (turret-slab (turret-along (neg +cradle_ahead)) (turret-along muzzle) up +kind_gun (turret-round +emitter_radius 0 8)))
		(list :lens (turret-slab (turret-along (+ muzzle +lens_long)) (turret-along muzzle) up +kind_gun (turret-round +lens_radius 0 8)))))

(defun turret-corners (part)
	; (turret-corners part) -> doubles
	;a part's corners, 3 numbers each
	(apply (const cat) (map (# (slice %0 0 3)) (partition part (const (+ +station_vert_size 3))))))

;the parts, made the once, and their corners; their keys, in their order,
;(turret-keys)
(defq *turret_parts* (turret-parts) *turret_corners* (map (# (turret-corners (second %0))) *turret_parts*))

(defun turret-keys ()
	; (turret-keys) -> (key ...)
	(map (const first) *turret_parts*))
(defq +turret_keys `',(turret-keys))

(defun turret-storeys (type)
	; (turret-storeys type) -> (base house guns)
	;a type's parts, as they stand each in its storey's frame: the base's
	;where it stands, the house's on it, turning about its up, and the
	;guns' about their axle, lifting. Of each its walls, to its right,
	;ahead, to its left and behind, and its floor, a list of parts, each
	;(key at turn size)
	(enum-bind +gun_type (elem-get +gun_types type) scale gun guns)
	(defq zero (const (doubles +double_0 +double_0 +double_0)) mid (nums-scale +battery_y (* +house_high scale +double_1/2))
		;a part of the base or the house, turned
		plate (lambda (key turn) (list key (if (find key '(:ring :table)) zero mid) turn scale))
		ring (lambda (k)
			(defq a (/ (* (n2d k) +double_pi) (const +double_8)))
			(plate :ring (doubles (cos a) +double_0 (sin a) +double_0)))
		out (battery-out type) line (- out (* +cradle_wide gun +double_1/2))
		;a side of the house and its chamfers, with its arm of a yoke
		side (lambda (right)
			(cat (map (# (plate %0 %1)) '(:side :chamfer :chamfer)
					(if right (const `'(,+turned_no ,+turned_no ,+turned_x)) (const `'(,+turned_z ,+turned_z ,+turned_y))))
				(if (= guns 1)
					(list (list :arm (doubles (* (if right +double_1 +double_-1) (- out (* +arm_thick scale +double_1/2))) (* +house_high scale) +double_0) +turned_no scale))
					'())))
		arm-gun (lambda (x axle_x)
			(cat (list (list :axle (nums-scale +battery_x axle_x) +turned_no gun))
				(map (# (list %0 (nums-scale +battery_x x) +turned_no gun)) '(:cradle :barrel :lens))))
		stub (- out (* +axle_long gun +double_1/2)))
	(list
		(list (list (ring 7) (ring 0)) (list (ring 1) (ring 2)) (list (ring 3) (ring 4)) (list (ring 5) (ring 6)) (list (plate :table +turned_no)))
		(list (side :t) (list (plate :end +turned_no)) (side :nil) (list (plate :end +turned_y))
			(list (plate :roof +turned_no) (plate :roof +turned_z) (plate :power +turned_no)))
		(if (= guns 2)
			(list (arm-gun line stub) '() (arm-gun (neg line) (neg stub)) '() '())
			(list (arm-gun +double_0 +double_0) '() '() '() '()))))

(defun turret-mesh (storey)
	; (turret-mesh storey) -> floats
	;the parts of a storey, (turret-storeys), joined, each where it stands
	(defq out (list) stride (const (+ +station_vert_size 3)))
	(each (lambda ((key at turn size))
			(defq part (second (elem-get *turret_parts* (find key +turret_keys))))
			(each (lambda (v)
					(push out (nums-add at (nums-scale (quat-vec3-rot turn (slice v 0 3)) size))
						(slice v +solid_vert_w (inc +solid_vert_w))
						(quat-vec3-rot turn (slice v +solid_vert_normal_first (inc +solid_vert_normal_last)))
						(nums-scale (slice v +station_vert_along +station_vert_kind) size) (slice v +station_vert_kind +station_vert_size)
						(quat-vec3-rot turn (slice v +station_vert_size (+ +station_vert_size 3)))))
				(partition part stride)))
		(apply (const cat) storey))
	(nums-convert (apply (const cat) out) (floats)))

(defun turret-meshes ()
	; (turret-meshes) -> (floats ...)
	;each type's base, house and guns, in turn, as they are drawn whole
	(apply (const cat) (map! (lambda () (map (const turret-mesh) (turret-storeys (!)))) '() 0 +gun_size)))

(defun turret-part-meshes ()
	; (turret-part-meshes) -> (floats ...)
	;the parts, in the order of +turret_keys, as the station's shaders take
	;them
	(map (# (nums-convert (second %0) (floats))) *turret_parts*))

(defun turret-leaf (put place id)
	; (turret-leaf put place id) -> node
	;a part of a storey as a leaf, where its storey stands and how it is
	;turned, (at turn), its box round it as it lies
	(bind '(key at turn size) put)
	(bind '(from turned) place)
	(defq at (nums-add from (quat-vec3-rot turned at)) turn (quat-mul turned turn))
	(bind '(lo hi) (vec-bounds-box (quat-vec3-rot turn (nums-scale (elem-get *turret_corners* (find key +turret_keys)) size)) 3))
	(list key '() 0 (nums-add lo at) (nums-add hi at) '() '()
		(list key (wreck-inst at turn (doubles size size size) +double_0 id at +double_0 +double_0 +double_0 +double_0))))

(defun turret-tree (type places id kind)
	; (turret-tree type places id kind) -> (masses tree)
	;a turret as a tree of its own, a mass of three storeys, each where its
	;place has it, (at turn), its base, its house and its guns, numbered id,
	;its leaves its parts
	(defq zero (const (doubles +double_0 +double_0 +double_0)) squares (list)
		storeys (map (lambda (storey place)
			(list :storey '() 0 :nil :nil (map (lambda (puts)
					(defq leaves (map (# (turret-leaf %0 place id)) puts) lo zero hi zero)
					(when (nempty? leaves)
						(setq lo (reduce (const nums-min) (map (# (elem-get %0 +built_lo)) leaves))
							hi (reduce (const nums-max) (map (# (elem-get %0 +built_hi)) leaves))))
					(if (= (!) 4) (push squares (list (nums-scale (nums-add lo hi) +double_1/2) (nums-sub hi lo) (doubles (first lo) (third lo)))))
					(list (if (= (!) 4) :floor :wall) '() 0 lo hi leaves '() (map (const (lambda (&ignore) (nums -1 -1 -1 -1 -1 -1))) leaves)))
				storey)))
			(turret-storeys type) places)
		secs (filter (# (nempty? (elem-get %0 +built_parts))) (apply (const cat) (map (# (elem-get %0 +built_parts)) storeys)))
		lo (reduce (const nums-min) (map (# (elem-get %0 +built_lo)) secs)) hi (reduce (const nums-max) (map (# (elem-get %0 +built_hi)) secs)))
	(bind '(keys names flat snames) (wreck-tree (list (list :mass '() 0 :nil :nil storeys)) (list (list +storey_size 4 squares 1 1))))
	(push (first flat) (floats))
	(list (list (list (first lo) (third lo) (first hi) (third hi) (second lo) (second hi) kind id)) (list keys names '() flat snames)))

(defun turret-boxes (type)
	; (turret-boxes type) -> (((lo hi) ...) ...)
	;the boxes a shot at a type meets, of each storey in its own frame: all
	;of its base, all of its house, and each part of its guns, with nothing
	;between two
	(map (lambda (storey)
			(defq boxes (map (lambda ((key at turn size))
				(bind '(lo hi) (vec-bounds-box (quat-vec3-rot turn (nums-scale (elem-get *turret_corners* (find key +turret_keys)) size)) 3))
				(list (nums-add at lo) (nums-add at hi))) (apply (const cat) storey)))
			(if (= (!) +storey_guns) boxes
				(list (list (reduce (const nums-min) (map (const first) boxes)) (reduce (const nums-max) (map (const second) boxes))))))
		(turret-storeys type)))
(defq *turret_boxes* (map! (lambda () (turret-boxes (!))) '() 0 +gun_size))

(defun turret-aim (type places from way far)
	; (turret-aim type places from way far) -> :nil | along
	;how far along a way a turret is first met, no further than far, its
	;storeys at places, (at turn) each
	(defq along :nil)
	(each (lambda (boxes (at turn))
			(defq back (quat-conj turn) p (quat-vec3-rot back (nums-sub from at)) w (quat-vec3-rot back way))
			(each (lambda ((lo hi)) (if (defq met (ray-box p w lo hi far)) (setq along met far met))) boxes))
		(elem-get *turret_boxes* type) places)
	along)

(defun turret-far (type places p)
	; (turret-far type places p) -> double
	;how far a place is from the nearest of a turret, 0 in it
	(reduce (const min) (map (lambda (boxes (at turn))
			(defq q (quat-vec3-rot (quat-conj turn) (nums-sub p at)))
			(reduce (const min) (map (lambda ((lo hi)) (vec-dist q (nums-max lo (nums-min hi q)))) boxes)))
		(elem-get *turret_boxes* type) places)))
