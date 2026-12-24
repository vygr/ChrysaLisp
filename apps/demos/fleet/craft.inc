;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the fighters: their parts, which are shapes as the fittings are,
; ./fittings.inc, and what each kind of craft is of them. A body, its nose
; ahead, a glass canopy over it and a ridge of its squad's colour down its
; back; a wing, a gun at its tip; an engine; and the pod of exotic matter
; that feeds one, which nothing breaks. A wing is as high over its middle
; as under, so the left one is the right one turned over.
;
; Your squadron's craft has four wings, crossed, and an engine at each
; side of its body; the enemy's two, larger and hung down, two fins, and
; its engines high on its back.
;
; A craft's frame is as a ship's, ./vessel.inc: x aft, y up, z across, its
; middle at 0. In a hangar, in flight and broken open it is the same
; parts, so it is seen as the same thing.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/fittings.inc")
(import "lib/math/vector.inc")
(import "apps/demos/fleet/vessel.inc")

;the kinds of craft, yours and theirs; the squads' colours, as
;./station_lit.shader has them; and a part of a craft: its shape's key,
;where it is and how it is turned in the craft's frame and its size
(enums +craft 0
	(enum friend foe))
(enums +squad 0
	(enum white black red blue yellow green))
(enums +part_of 0
	(enum key at turn dims))

;module
(env-push)

(defun wedge (kinds x0 x1 near far)
	; (wedge kinds x0 x1 near far) -> faces
	;a solid from x0 to x1, near and far its ends, each (y0 y1 z0 z1),
	;metres as they are written, a kind a face, near far low high left
	;right
	(shape-hexa kinds (map! (lambda ()
			(bind '(y0 y1 z0 z1) (if (= (logand (!) 1) 0) near far))
			(doubles (n2d (if (= (logand (!) 1) 0) x0 x1)) (n2d (if (= (logand (!) 2) 0) y0 y1)) (n2d (if (< (!) 4) z0 z1))))
		'() 0 8)))

(defun all-of (kind)
	; (all-of kind) -> (kind ...)
	(defq k (n2d kind))
	(list k k k k k k))

;the shapes: each its key, how big it is, metres, the place in it that is
;put where the craft has the part, and its solids
(defq +craft_shapes `'(
	(:craft_body (12 3.1 3) (6 1.3 1.5)
		((,+kind_hull 0 4.5 (0.9 1.5 1.2 1.8) (0.2 2.2 0.3 2.7)) (,+kind_red 4.5 4.8 (0.12 2.28 0.22 2.78) (0.12 2.28 0.22 2.78))
			(,+kind_hull 4.8 9 (0.2 2.2 0.3 2.7) (0 2.3 0 3)) (,+kind_hull 9 12 (0 2.3 0 3) (0.5 2 0.6 2.4))
			(,+face_canopy 3.2 5 (1.7 1.8 1.2 1.8) (2.1 3 0.9 2.1)) (,+face_canopy 5 7.4 (2.1 3 0.9 2.1) (2.2 3.1 1 2))
			(,+face_squad 7.4 11.6 (2.2 3.1 1.1 1.9) (1.9 2.2 1.3 1.7))))
	(:craft_wing (6.4 0.6 5.6) (4 0.3 0)
		())
	(:craft_engine (6.8 1.8 1.8) (0 0.9 0.9)
		((,+kind_dock 0 0.2 (0.3 1.5 0.3 1.5) (0.2 1.6 0.2 1.6)) (,+kind_hull 0.2 1.2 (0.2 1.6 0.2 1.6) (0 1.8 0 1.8))
			(,+kind_hull 1.2 4.6 (0 1.8 0 1.8) (0 1.8 0 1.8)) (,+kind_red 4.6 5.4 (0.1 1.7 0.1 1.7) (0.35 1.45 0.35 1.45))
			(,+kind_plasma 5.4 6.8 (0.45 1.35 0.45 1.35) (0.8 1 0.8 1))))
	(:craft_pod (2.4 0.9 0.9) (1.2 0.45 0.45)
		((,+face_steel 0 0.4 (0.2 0.7 0.2 0.7) (0 0.9 0 0.9)) (,+face_cell 0.4 2 (0.1 0.8 0.1 0.8) (0.1 0.8 0.1 0.8)) (,+face_steel 2 2.4 (0 0.9 0 0.9) (0.2 0.7 0.2 0.7))))))

(defun wing-solids ()
	; (wing-solids) -> (faces ...)
	;a wing from its root at z 0 out to its tip, swept back, a band of its
	;squad's colour across it, and at its tip a gun, its lens ahead
	(defq slab (lambda (kind z0 z1 fat)
			;the wing's front and back edges and its half thickness so far out
			(defq edge (lambda (z) (list (+ (const (n2d 1.4)) (* z (const (n2d 0.45)))) (- (const (n2d 6.4)) (* z +double_1/10)) (- (const (n2d 0.3)) (* z (const (n2d 0.03))))))
				z0 (n2d z0) z1 (n2d z1) fat (n2d fat))
			(shape-hexa (all-of kind) (map! (lambda ()
					(defq z (if (< (!) 4) z0 z1))
					(bind '(x0 x1 half) (edge z))
					(setq half (+ half fat))
					(doubles (if (= (logand (!) 1) 0) x0 x1) ((if (= (logand (!) 2) 0) - +) (const (n2d 0.3)) half) z))
				'() 0 8))))
	(list (slab +kind_hull 0 5 0) (slab +face_squad 3 4 0.03)
		(wedge (all-of +kind_white) 1.6 6 '(0.05 0.55 5 5.6) '(0.05 0.55 5 5.6))
		(wedge (all-of +kind_white) 0.2 1.6 '(0.18 0.42 5.18 5.42) '(0.18 0.42 5.18 5.42))
		(wedge (all-of +kind_lens) 0 0.2 '(0.12 0.48 5.12 5.48) '(0.12 0.48 5.12 5.48))))

(each (lambda ((key size & solids))
		(defq size (apply (const doubles) (map (const n2d) size)))
		(push *shapes* (list key (shape-solid-faces size (if (eql key :craft_wing) (wing-solids)
			(map (lambda ((kind x0 x1 near far)) (wedge (all-of kind) x0 x1 near far)) solids)))))
		(. *fit_sizes* :insert key size))
	+craft_shapes)

;what each kind of craft is of: (key x y z roll yaw scale), where a part
;is, metres, how far it is turned about x and then y, degrees, and how big
(defq +craft_parts `'(
	((:craft_body 0 0 0 0 0 1)
		(:craft_wing 1 0.4 1.2 -18 0 1) (:craft_wing 1 -0.4 1.2 18 0 1) (:craft_wing 1 0.4 -1.2 198 0 1) (:craft_wing 1 -0.4 -1.2 162 0 1)
		(:craft_engine 1 0 2.2 0 0 1) (:craft_engine 1 0 -2.2 0 0 1) (:craft_pod 3.4 -1.3 2.2 0 0 1) (:craft_pod 3.4 -1.3 -2.2 0 0 1))
	((:craft_body 0 0 0 0 0 1)
		(:craft_wing 2.4 -0.3 1.1 15 0 1.15) (:craft_wing 2.4 -0.3 -1.1 165 0 1.15)
		(:craft_wing 4 0.8 0.9 -70 0 0.55) (:craft_wing 4 0.8 -0.9 250 0 0.55)
		(:craft_engine 1.4 1.5 1.5 0 0 0.9) (:craft_engine 1.4 1.5 -1.5 0 0 0.9) (:craft_pod 3.6 0.2 2 0 0 1) (:craft_pod 3.6 0.2 -2 0 0 1))))

(defun craft-parts (kind)
	; (craft-parts kind) -> (part ...)
	;the parts of a kind of craft, +part_of
	(map (lambda ((key x y z roll yaw scale))
			(bind '(name size root solids) (some (# (if (eql (first %0) key) %0)) +craft_shapes))
			(defq scale (n2d scale) degree (const (/ +double_pi (n2d 180))) metres (lambda (v) (apply (const doubles) (map (const n2d) v)))
				turn (quat-mul (quat-axis-angle +station_y (* (n2d yaw) degree)) (quat-axis-angle +station_x (* (n2d roll) degree))))
			(list key (nums-sub (metres (list x y z)) (quat-vec3-rot turn (nums-scale (metres root) scale))) turn (nums-scale (metres size) scale)))
		(elem-get +craft_parts kind)))

;the scales of what is not tapered
(defq +whole (vessel-pack (list +double_1 +double_1)))
;of each kind, made the once
(defq *craft_parts* (list (craft-parts +craft_friend) (craft-parts +craft_foe)))

(defun craft-leaves (kind squad place id)
	; (craft-leaves kind squad place id) -> (leaf ...)
	;a craft of a squad at a place, (at turn), as leaves of a tree, each
	;part one, of the section numbered id, as ./vessel.shader has one that
	;is not tapered, its marks by where it is in its craft
	(map (lambda ((key stood turned size))
			(bind '(at turn) (frame-on place (list stood turned)))
			(defq corners (map! (# (nums-add at (quat-vec3-rot turn (nums-mul size (doubles (n2d (logand (!) 1)) (n2d (logand (>> (!) 1) 1)) (n2d (>> (!) 2))))))) '() 0 8))
			(list :craft '() 0 (reduce (const nums-min) corners) (reduce (const nums-max) corners) '() '()
				(list key (wreck-inst at turn size (n2d squad) id stood +double_0 +double_0 +whole +whole))))
		(elem-get *craft_parts* kind)))

;module
(export-symbols '(*craft_parts* craft-leaves))
(env-pop)
