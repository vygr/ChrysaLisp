;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, what is inside a block of hull, ./block.inc: its compartments and
; their fittings, seen as its skin is shot off, the same for the station
; and for every class of ship.
;
; A fitting is a leaf of lib/wreck/, a console, a bunk, a galley's
; counter: one shape of a few boxes, made once, at unit size, and an
; instance of it wherever one stands. It is of the bay of deck it stands
; on, so a bay thrown out goes as one thing with all that is on it, one
; thing that moves however much that is, and only one hit again comes
; apart into its fittings.
;
; Two blocks join under a red collar, and there the ship comes apart: a
; blast door across the passage at each end of a block shuts it off.
;
; A deck is cut into compartments, a passage down its middle and rooms
; each side so many bays long, each of a kind picked by the ship's seed
; from those the block has, (fit-rooms): a bulkhead between one and the
; next, a wall with a doorway on the passage, and its fittings by its
; kind. A light strip runs under each bay of the deck over it, one leaf
; with it, and a wall with a doorway in it is one leaf.
;
; A corner of a shape is as (block-leaf-mesh) has it, its fourth number 2
; and the kind of ./station_lit.shader's its face is of.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/quaternion.inc")
(import "./kinds.inc")
(import "./block.inc")
(import "lib/wreck/tree.inc")

;module
(env-push)

;each fitting: its name, and its boxes, (kind x0 y0 z0 x1 y1 z1), in
;hundredths of a metre, stood on y 0, its front to +z
(defq +fittings `'(
	(:console ((,+face_white_leaf 0 0 0 180 75 70) (,+face_dark 0 75 0 180 80 70) (,+face_white_leaf 0 80 0 180 130 15) (,+face_screen 8 84 15 86 126 17)
		(,+face_screen 94 84 15 172 126 17) (,+face_screen 20 80 30 160 81 60)))
	(:chair ((,+face_white_leaf 20 0 20 40 40 40) (,+face_red_leaf 0 40 0 60 52 60) (,+face_red_leaf 0 52 0 60 110 12)))
	(:bunk ((,+face_white_leaf 0 0 0 8 220 90) (,+face_white_leaf 202 0 0 210 220 90) (,+face_steel 8 35 0 202 45 90) (,+face_red_leaf 10 45 5 200 57 85)
		(,+face_steel 8 130 0 202 140 90) (,+face_red_leaf 10 140 5 200 152 85)))
	(:locker ((,+face_white_leaf 0 0 0 100 200 50) (,+face_dark 48 5 50 52 195 51)))
	(:table ((,+face_white_leaf 70 0 30 90 70 50) (,+face_white_leaf 0 70 0 160 76 80)))
	(:counter ((,+face_steel 0 0 0 240 90 65) (,+face_white_leaf 0 90 0 240 94 68) (,+face_dark 20 94 10 80 96 58) (,+face_white_leaf 0 150 0 240 210 38)
		(,+face_strip 10 147 5 230 150 30)))
	(:rack ((,+face_steel 0 0 0 10 240 90) (,+face_steel 190 0 0 200 240 90) (,+face_red_leaf 14 10 5 92 85 85) (,+face_white_leaf 100 10 5 186 70 85)
		(,+face_steel 10 115 0 190 122 90) (,+face_white_leaf 14 122 5 110 195 85) (,+face_dark 118 122 5 186 180 85)))
	(:tubes ((,+face_steel 0 0 0 300 20 160) (,+face_white_leaf 0 20 10 300 80 70) (,+face_white_leaf 0 20 90 300 80 150) (,+face_red_leaf 270 20 10 285 82 150)
		(,+face_white_leaf 0 90 10 300 150 70) (,+face_white_leaf 0 90 90 300 150 150) (,+face_steel 20 80 0 40 160 160)))
	(:reactor ((,+face_steel 0 0 0 260 30 260) (,+face_white_leaf 30 30 30 230 90 230) (,+face_strip 45 90 45 215 130 215) (,+face_white_leaf 30 130 30 230 190 230)
		(,+face_red_leaf 20 190 20 240 205 240) (,+face_steel 100 205 100 160 260 160)))
	;an energy cell, of what powers a ship and a hunter's own weapon
	(:cell ((,+face_steel 0 0 0 90 12 90) (,+face_cell 10 12 10 80 118 80) (,+face_steel 0 118 0 90 130 90) (,+face_steel 38 12 2 52 118 10) (,+face_steel 38 12 80 52 118 88)))
	;a long low seat, the station's, and a tub with what grows in it
	(:sofa ((,+face_white_leaf 10 0 10 250 18 80) (,+face_red_leaf 0 18 0 260 44 90) (,+face_red_leaf 0 44 0 260 84 18)))
	(:planter ((,+face_white_leaf 0 0 0 300 60 120) (,+face_dark 10 60 10 290 63 110) (,+face_green 20 63 15 100 150 105) (,+face_steel 146 63 54 154 230 62)
		(,+face_green 95 210 5 205 330 115) (,+face_green 195 63 20 280 130 100)))
	;a ladder up through a deck, its hatch at its foot, stretched to its
	;storey, (fit-tower)
	(:ladder ((,+face_red_leaf 0 0 0 160 12 160) (,+face_dark 20 12 20 140 14 140) (,+face_steel 45 14 70 53 650 78) (,+face_steel 107 14 70 115 650 78)
		(,+face_white_leaf 53 60 71 107 66 77) (,+face_white_leaf 53 120 71 107 126 77) (,+face_white_leaf 53 180 71 107 186 77) (,+face_white_leaf 53 240 71 107 246 77)
		(,+face_white_leaf 53 300 71 107 306 77) (,+face_white_leaf 53 360 71 107 366 77) (,+face_white_leaf 53 420 71 107 426 77) (,+face_white_leaf 53 480 71 107 486 77)
		(,+face_white_leaf 53 540 71 107 546 77) (,+face_white_leaf 53 600 71 107 606 77)))
	(:board ((,+face_white_leaf 0 60 0 300 220 12) (,+face_screen 8 68 12 146 212 14) (,+face_screen 154 68 12 292 212 14)))
	;a bay of deck and the light strip under it, and a bay of wall with a
	;doorway, each stretched a little to its bay, (fit-plate)
	(:decking ((,+face_white_leaf 0 8 0 550 58 550) (,+face_strip 30 0 260 520 8 290)))
	(:doorway ((,+face_white_leaf 0 0 0 205 350 15) (,+face_white_leaf 345 0 0 550 350 15) (,+face_red_leaf 205 220 0 345 350 15)))
	;a panel of a solar wing, its cells in a silver edge over a bare back,
	;and the rafters under one, each stretched to its bay, (fit-plate)
	(:solar ((,+kind_solar 10 20 10 1090 40 1390) (,+kind_hull 0 0 0 1100 20 1400)))
	(:rafter ((,+kind_hull 0 30 670 1100 100 730) (,+kind_hull 520 0 0 580 100 670) (,+kind_hull 520 0 730 580 100 1400)))
	;what stands on the outside of a hull, of the station's paints: an
	;escape pod, its hatch out, a missile launcher, its mouths ahead, and a
	;bank of launch cells, their mouths up
	(:escape ((,+kind_hull 15 15 0 235 235 250) (,+kind_red 0 0 215 250 250 238) (,+kind_dock 85 85 250 165 165 256)))
	(:launcher ((,+kind_hull 12 25 25 1600 975 675) (,+kind_red 200 0 0 400 1000 700)
		(,+kind_dock 0 120 110 14 320 310) (,+kind_dock 0 400 110 14 600 310) (,+kind_dock 0 680 110 14 880 310)
		(,+kind_dock 0 120 390 14 320 590) (,+kind_dock 0 400 390 14 600 590) (,+kind_dock 0 680 390 14 880 590)))
	(:silo ((,+kind_hull 0 0 0 560 130 1120) (,+kind_dock 40 130 180 240 136 380) (,+kind_dock 320 130 180 520 136 380)
		(,+kind_dock 40 130 740 240 136 940) (,+kind_dock 320 130 740 520 136 940)))))

;a hundredth of a metre; how thick a bulkhead inside is, a doorway's width and height; a strip's
;width and depth; how thick a blast door is; how many bays long a compartment is, and
;how long a bay is to have its fittings twice over; and a fitting
;that will not go in its bay by this much is left out
(defq +fit_cm (n2d 0.01) +fit_wall (n2d 0.15) +fit_door (n2d 1.4) +fit_door_high (n2d 2.2) +fit_strip (n2d 0.3) +fit_strip_deep (n2d 0.08) +fit_blast (n2d 0.4) +fit_bays 2 +fit_tile (n2d 5.5) +fit_near (n2d 0.9))

;each kind of compartment's bays, each what stands in it, (name x z
;quarters): where between the walls of the bay, -1 to 1 along and out
;from the passage, and how many quarter turns it is turned
(defq +rooms ''(
	(:bridge ((:board 0 1 2) (:console -1 -0.1 2) (:console 1 -0.1 2) (:chair -0.6 -0.8 2) (:chair 0.6 -0.8 2))
		((:console -1 1 2) (:console 1 1 2) (:chair -0.6 0.2 2) (:chair 0.6 0.2 2) (:table 0 -1 0)))
	(:quarters ((:bunk -1 1 2) (:bunk 1 1 2) (:locker -1 -1 0) (:table 0.4 -0.6 0))
		((:bunk -1 1 2) (:bunk 1 1 2) (:locker 1 -1 0) (:chair -0.2 -0.4 1)))
	(:galley ((:counter -1 1 2) (:counter 1 1 2) (:table 0 -0.5 0) (:chair -0.7 -0.5 1) (:chair 0.7 -0.5 3))
		((:table -0.7 0.6 0) (:table 0.7 0.6 0) (:table 0 -0.7 0) (:chair -0.7 0 0) (:chair 0.7 0 0)))
	(:weapons ((:tubes 0 1 0) (:tubes 0 -0.4 0)) ((:tubes 0 1 0) (:rack -1 -1 0) (:console 1 -1 0)))
	(:engine ((:reactor 0 0.4 0) (:console 0 -1 0)) ((:reactor 0 0.4 0) (:rack 0 -1 0)))
	(:fuel ((:cell -1 1 0) (:cell 0 1 0) (:cell 1 1 0) (:cell -1 -0.4 0) (:cell 1 -0.4 0)) ((:cell -1 1 0) (:cell 0 1 0) (:cell 1 1 0) (:console 0 -1 0)))
	(:lounge ((:sofa -1 1 2) (:sofa 1 1 2) (:table 0 0.3 0) (:sofa 0 -0.7 0)) ((:planter -0.6 1 0) (:sofa 1 0.2 2) (:chair -0.6 -0.4 1) (:table 0.4 -0.8 0)))
	(:garden ((:planter -0.6 1 0) (:planter 0.6 0.2 1) (:sofa -0.6 -0.6 0)) ((:planter 0 1 0) (:planter -1 -0.3 1) (:sofa 0.6 -0.5 2)))
	(:waiting ((:sofa 0 1 2) (:sofa 0 -0.1 2) (:table 0 -0.9 0)) ((:board 0 1 2) (:sofa 0 -0.2 0) (:planter 0 -1 0)))
	(:desks ((:counter -0.6 0.2 2) (:board 0 1 2) (:console 1 0 2)) ((:sofa 0 0.6 0) (:sofa 0 -0.5 0) (:locker 1 -1 0)))
	(:stores ((:rack -1 1 2) (:rack 1 1 2) (:rack -1 -0.6 0) (:rack 1 -0.6 0)) ((:rack -1 1 2) (:rack 1 1 2) (:locker 0 -1 0)))))

(defun fit-size (boxes)
	; (fit-size boxes) -> doubles
	;how big a fitting of boxes is, metres
	(nums-scale (reduce (lambda (big (& & & & x y z)) (nums-max big (doubles (n2d x) (n2d y) (n2d z)))) boxes (const (doubles +double_0 +double_0 +double_0)))
		+fit_cm))

(defun fit-mesh (boxes)
	; (fit-mesh boxes) -> floats
	;a fitting of boxes as a shape at unit size, each corner where it is, 2
	;and its face's kind, and its face's normal
	(defq unit (nums-convert (block-leaf-mesh) (doubles)) size (fit-size boxes) out (list))
	(each (lambda ((kind x0 y0 z0 x1 y1 z1))
			(defq lo (nums-scale (doubles (n2d x0) (n2d y0) (n2d z0)) +fit_cm) dims (nums-sub (nums-scale (doubles (n2d x1) (n2d y1) (n2d z1)) +fit_cm) lo) i 0)
			(while (< i (length unit))
				(push out (nums-div (nums-add lo (nums-mul dims (slice unit i (+ i 3)))) size) (doubles (+ (n2d kind) +double_2)) (slice unit (+ i 4) (+ i 7)))
				(setq i (+ i 7))))
		boxes)
	(nums-convert (apply (const cat) out) (floats)))

(defun shape-faces (size faces)
	; (shape-faces size ((kind p ...) ...)) -> floats
	;a shape of flat faces, each of a kind and its corners, metres, as
	;(fit-mesh) of a size, each faced out from the shape's middle
	(defq out (list) all (reduce (lambda (all (& &rest ps)) (cat all ps)) faces (list)) mid (nums-scale (reduce (const nums-add) all) (/ +double_1 (n2d (length all)))))
	(each (lambda ((kind &rest ps))
			(bind '(a b c &ignore) ps)
			(defq n (vec-norm (vec-cross-3d (nums-sub b a) (nums-sub c a))) back (< (nums-dot n (nums-sub a mid)) +double_0) n (if back (nums-scale n +double_-1) n))
			(times (- (length ps) 2)
				(each (# (push out (nums-div %0 size) (doubles (+ kind +double_2)) (nums-mul n size)))
					(if back (list a (elem-get ps (+ (!) 2)) (elem-get ps (inc (!)))) (list a (elem-get ps (inc (!))) (elem-get ps (+ (!) 2)))))))
		faces)
	(nums-convert (apply (const cat) out) (floats)))

(defun shape-hexa (kinds corners)
	; (shape-hexa (near far low high left right) corners) -> faces
	;the faces of a box pulled about, a kind each, its corners as a box's
	;are, x the fastest
	(map (lambda (kind at) (cat (list kind) (map (# (elem-get corners %0)) at))) kinds
		'((0 2 6 4) (1 3 7 5) (0 1 5 4) (2 3 7 6) (0 1 3 2) (4 5 7 6))))

(defun shape-solid-faces (size parts)
	; (shape-solid-faces size (faces ...)) -> floats
	;a shape of several solids, each faced out from its own middle
	(apply (const cat) (map (# (shape-faces size %0)) parts)))

;the shapes that are no boxes, each one side of a thing many sided, or a
;brace across a bay: an engine's bell, a twelfth of it, out from its foot
;at its axis's side, and its plasma; what fills a corner
;of a bulkhead; and a brace from corner to corner

(defun bell-size (throat mouth thick long)
	; (bell-size throat mouth thick long) -> doubles
	;how big a twelfth of a bell is, along, out and round
	(defq a (const (/ +double_pi (n2d 12))))
	(doubles long (* (- (+ mouth thick) throat) (cos a)) (* +double_2 (+ mouth thick) (sin a))))

(defun bell-faces (throat mouth thick long)
	; (bell-faces throat mouth thick long) -> faces
	;a twelfth of an engine's bell: dark inside, the bulkhead livery out,
	;and two stripes round it
	(defq a (const (/ +double_pi (n2d 12))) low (* throat (cos a)) half (* (+ mouth thick) (sin a))
		wide (lambda (t) (+ throat (* t (- mouth throat))))
		part (lambda (t0 t1 in out kinds)
			(shape-hexa kinds (map! (lambda ()
					(defq t (if (= (logand (!) 1) 0) t0 t1) r (+ (wide t) (if (= (logand (!) 2) 0) in out)))
					(doubles (* t long) (- (* r (cos a)) low) (+ half (* (if (< (!) 4) (neg r) r) (sin a)))))
				'() 0 8))))
	(cat (list (part +double_0 +double_1 +double_0 thick `(,+kind_hull ,+kind_red ,+kind_dock ,+kind_red ,+kind_red ,+kind_red)))
		(map (# (part %0 (+ %0 (const (n2d 0.04))) thick (+ thick +double_1/10) `(,+kind_white ,+kind_white ,+kind_white ,+kind_white ,+kind_white ,+kind_white)))
			(list +double_1/2 (const (n2d 0.64))))))

(defun plasma-faces (sides)
	; (plasma-faces sides) -> faces
	;an engine's plasma, a spike a unit long and across
	(defq ring (lambda (x r) (map! (lambda ()
			(defq a (* +double_2pi (/ (n2d (!)) (n2d sides))))
			(doubles x (+ +double_1/2 (* r (cos a))) (+ +double_1/2 (* r (sin a))))) '() 0 sides))
		foot (ring +double_0 +double_1/2) tip (ring +double_1 (const (n2d 0.03))))
	(map! (lambda ()
			(defq i (!) j (% (inc i) sides))
			(list +kind_plasma (elem-get foot i) (elem-get foot j) (elem-get tip j) (elem-get tip i)))
		'() 0 sides))

(defun brace-faces (thick)
	; (brace-faces thick) -> faces
	;a brace across a bay a unit long and high, from its low near corner to
	;its high far one, so thick a share of it
	(defq t thick u (- +double_1 t))
	(list (shape-hexa `(,+kind_hull ,+kind_hull ,+kind_hull ,+kind_hull ,+kind_hull ,+kind_hull)
		(list (doubles +double_0 +double_0 +double_0) (doubles +double_1 u +double_0) (doubles +double_0 t +double_0) (doubles +double_1 +double_1 +double_0)
			(doubles +double_0 +double_0 +double_1) (doubles +double_1 u +double_1) (doubles +double_0 t +double_1) (doubles +double_1 +double_1 +double_1)))))

(defun gusset-faces ()
	; (gusset-faces) -> faces
	;what fills a corner of a bulkhead, (block-gusset), three cornered, a
	;unit thick, its square corner's sides along y and z
	(defq near (map (# (doubles +double_0 (first %0) (second %0))) (list (list +double_0 +double_0) (list +double_1 +double_0) (list +double_0 +double_1)))
		far (map (# (nums-add %0 +station_x)) near))
	(cat (list (cat (list +kind_hull) near) (cat (list +kind_hull) far))
		(map (lambda (i j) (list +kind_hull (elem-get near i) (elem-get near j) (elem-get far j) (elem-get far i))) '(0 1 2) '(1 2 0))))

;an engine's bell: its radius at its throat and its mouth, how thick and
;how long, and the shapes that are no boxes, each its name and its mesh
(defq +bell_throat (n2d 4.2) +bell_mouth (n2d 5.8) +bell_thick (n2d 0.4) +bell_long (n2d 9))
(defq *bell_size* (bell-size +bell_throat +bell_mouth +bell_thick +bell_long))
(defq *shapes* (list
		(list :bell (shape-solid-faces *bell_size* (bell-faces +bell_throat +bell_mouth +bell_thick +bell_long)))
		(list :plasma (shape-faces (const (doubles +double_1 +double_1 +double_1)) (plasma-faces 12)))
		(list :gusset (shape-faces (const (doubles +double_1 +double_1 +double_1)) (gusset-faces)))
		(list :brace (shape-solid-faces (const (doubles +double_1 +double_1 +double_1)) (brace-faces (const (n2d 0.08)))))))

(defun fit-keys ()
	; (fit-keys) -> (key ...)
	;the keys of every shape, in the order of (fit-meshes)
	(cat (map (const first) +fittings) (map (const first) *shapes*)))

(defun fit-meshes ()
	; (fit-meshes) -> ((key floats) ...)
	;every shape by its key
	(cat (map (lambda ((name boxes)) (list name (fit-mesh boxes))) +fittings) *shapes*))

(defq *fit_sizes* (reduce (lambda (sizes (name boxes)) (. sizes :insert name (fit-size boxes)) sizes) +fittings (Fmap 11)))

(defun fit-leaf (key mid size quarters id)
	; (fit-leaf key mid size quarters id) -> node
	;a leaf of the shape key of a size, the middle of its foot at mid,
	;turned so many quarters about y
	(defq a (* (n2d quarters) +double_hpi +double_1/2) turn (doubles (cos a) +double_0 (sin a) +double_0)
		half (doubles (* (first size) +double_1/2) +double_0 (* (third size) +double_1/2))
		across (if (= (logand quarters 1) 0) half (doubles (third half) +double_0 (first half)))
		at (nums-sub mid (quat-vec3-rot turn half)) lo (nums-sub mid across))
	(list :fitting '() 0 lo (nums-add (nums-add mid across) (doubles +double_0 (second size) +double_0)) '() '()
		(list key (wreck-inst at turn size +double_0 id at +double_0 +double_0 +double_0 +double_1))))

(defun fit-box (lo hi kind id)
	; (fit-box lo hi kind id) -> node
	;a leaf of the block's own shape inside it, a bulkhead or a strip
	(list :fitting '() 0 lo hi '() '() (list +block_key (wreck-inst lo (quat-unity) (nums-sub hi lo) (n2d kind) id lo +double_0 +double_0 +double_0 +double_1))))

(defun fit-plate (name key lo hi id)
	; (fit-plate name key lo hi id) -> node
	;a leaf of the shape key stretched to fill lo to hi, not turned
	(list name '() 0 lo hi '() '() (list key (wreck-inst lo (quat-unity) (nums-sub hi lo) +double_0 id lo +double_0 +double_0 +double_0 +double_1))))

(defun fit-kind (rooms seed j room side)
	; (fit-kind rooms seed j room side) -> room
	;which of the kinds of rooms a compartment is, by the ship's seed
	(defq name (elem-get rooms (% (logand (hash (str seed " " j " " room " " side)) 0xffffff) (length rooms))))
	(some (# (if (eql (first %0) name) %0)) +rooms))

(defun fit-bay (rooms seed j i col ni nj lo hi id)
	; (fit-bay rooms seed j i col ni nj lo hi id) -> (node ...)
	;what stands on a bay; the strip over it is of the deck over it,
	;(fit-strip); the passage is bare but for its blast doors, a room's has its bulkhead at its far end
	;along, its wall on the passage, a doorway in its first bay's, and its
	;fittings
	(bind '(x0 y0 z0) lo)
	(bind '(x1 y1 z1) hi)
	(defq passage (/ nj 2) side (if (< col passage) -1 1) out (list))
	;the passage's blast doors, one at each end of the block, where it
	;joins the next under a red collar
	(when (= col passage)
		(if (= i 0) (push out (fit-box lo (doubles (+ x0 +fit_blast) y1 z1) +face_red_leaf id)))
		(if (= i (dec ni)) (push out (fit-box (doubles (- x1 +fit_blast) y0 z0) hi +face_red_leaf id))))
	(unless (= col passage)
		(defq room (/ i +fit_bays) bay (% i +fit_bays) in (if (> side 0) z0 z1))
		;the bulkhead between this compartment and the next
		(and (= bay (dec +fit_bays)) (< i (dec ni))
			(push out (fit-box (doubles (- x1 +fit_wall) y0 z0) hi +face_white_leaf id)))
		;the wall on the passage, its doorway in the middle of the first bay
		(when (= (abs (- col passage)) 1)
			(defq w0 (if (> side 0) in (- in +fit_wall)) w1 (+ w0 +fit_wall) mid (* (+ x0 x1) +double_1/2)
				d0 (- mid (* +fit_door +double_1/2)) d1 (+ d0 +fit_door) top (+ y0 +fit_door_high))
			(cond
				;a bay as wide as the shape of one, near enough: that, and
				;the wall over it if the room is higher
				((and (= bay 0) (< +fit_near (/ (- x1 x0) (first (. *fit_sizes* :find :doorway))) (/ +double_1 +fit_near))
						(<= (* (second (. *fit_sizes* :find :doorway)) +fit_near) (- y1 y0)))
					(defq up (+ y0 (second (. *fit_sizes* :find :doorway))) up (if (< (- y1 up) +fit_door) y1 up))
					(push out (fit-plate :fitting :doorway (doubles x0 y0 w0) (doubles x1 up w1) id))
					(if (< up y1) (push out (fit-box (doubles x0 up w0) (doubles x1 y1 w1) +face_white_leaf id))))
				((and (= bay 0) (< top y1))
					(push out (fit-box (doubles x0 y0 w0) (doubles d0 y1 w1) +face_white_leaf id)
						(fit-box (doubles d1 y0 w0) (doubles x1 y1 w1) +face_white_leaf id)
						(fit-box (doubles d0 top w0) (doubles d1 y1 w1) +face_red_leaf id)))
				((push out (fit-box (doubles x0 y0 w0) (doubles x1 y1 w1) +face_white_leaf id)))))
		;its fittings, clear of its walls
		(defq bays (rest (fit-kind rooms seed j room side)) clear (* +fit_wall +double_2)
			mid (nums-scale (nums-add lo hi) +double_1/2) free (nums-sub (nums-sub hi lo) (doubles (* clear +double_2) +double_0 (* clear +double_2))))
		;a long bay's twice or more, side by side
		(defq tiles (max 1 (n2i (floor (/ (- x1 x0) +fit_tile)))) long (/ (first free) (n2d tiles)) free (doubles long (second free) (third free)))
		(each (lambda ((name x z quarters))
				(defq size (. *fit_sizes* :find name) quarters (if (> side 0) quarters (+ quarters 2))
					across (if (= (logand quarters 1) 0) size (doubles (third size) (second size) (first size))) spare (nums-sub free across))
				(if (every (# (>= %0 +double_0)) spare)
					(times tiles
						(push out (fit-leaf name (doubles (+ (first mid) (* long (- (n2d (!)) (* (n2d (dec tiles)) +double_1/2))) (* (n2d x) (first spare) +double_1/2)) y0
							(+ (third mid) (* (n2d side) (n2d z) (third spare) +double_1/2))) size quarters id)))))
			(elem-get bays (% (+ bay (logand col 1)) (length bays)))))
	out)

(defun fit-tower-bay (rooms seed j i col ni nj lo hi id)
	; (fit-tower-bay rooms seed j i col ni nj lo hi id) -> (node ...)
	;what stands on a bay of a tall building, as (fit-bay), but its passage
	;open from end to end, a ladder up from its second bay to the deck over
	(cond
		((/= col (/ nj 2)) (fit-bay rooms seed j i col ni nj lo hi id))
		((= i 1)
			(bind '(wide high deep) (. *fit_sizes* :find :ladder))
			(defq mid (nums-scale (nums-add lo hi) +double_1/2) half (doubles (* wide +double_1/2) +double_0 (* deep +double_1/2)))
			(bind '(x y z) mid)
			(list (fit-plate :fitting :ladder (nums-sub (doubles x (second lo) z) half) (nums-add (doubles x (second hi) z) half) id)))
		('())))

(defun fit-tower (rooms seed)
	; (fit-tower rooms seed) -> (lambda (j i col ni nj lo hi id) (node ...))
	;as (fit-rooms), for a building stood on its end, (fit-tower-bay)
	(exec `(lambda (j i col ni nj lo hi id) (fit-tower-bay ',rooms ,seed j i col ni nj lo hi id))))

(defun fit-rooms (rooms seed)
	; (fit-rooms rooms seed) -> (lambda (j i col ni nj lo hi id) (node ...))
	;what a block is given to furnish it, its :fit: the leaves stood on
	;bay i along and col across of deck j, lo to hi the room there is over
	;it, of compartments of the kinds named in rooms
	(exec `(lambda (j i col ni nj lo hi id) (fit-bay ',rooms ,seed j i col ni nj lo hi id))))

(defun fit-deck (lo hi id)
	; (fit-deck lo hi id) -> node
	;a bay of deck, lo to hi, and the light strip under it, one leaf
	(fit-plate :deck :decking (nums-sub lo (const (doubles +double_0 +fit_strip_deep +double_0))) hi id))

(defun fit-strip (lo hi id)
	; (fit-strip lo hi id) -> node
	;the light strip under a bay of a face of the hull, lo to hi the
	;face's: along it
	(defq mid (* (+ (third lo) (third hi)) +double_1/2) y (second lo))
	(fit-box (doubles (+ (first lo) +fit_strip) (- y +fit_strip_deep) (- mid (* +fit_strip +double_1/2)))
		(doubles (- (first hi) +fit_strip) y (+ mid (* +fit_strip +double_1/2))) +face_strip id))

;module
(export-symbols '(*shapes* shape-hexa shape-solid-faces +bell_throat +bell_mouth +bell_long *bell_size* fit-keys +fittings +rooms *fit_sizes* +fit_wall +fit_door +fit_door_high +fit_strip +fit_strip_deep +fit_blast +fit_bays fit-deck fit-plate fit-leaf fit-box fit-kind fit-mesh fit-meshes fit-size fit-rooms fit-tower fit-tower-bay fit-bay fit-strip))
(env-pop)
