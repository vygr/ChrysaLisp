;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the carrier: where the enemy's fighters come from. Of the yards'
; parts, ./yard.inc, in the frame of every ship, its nose at 0, z aft.
;
; From the nose aft: a blunt broad prow, its name on its sides; four
; hangars, one after another, all alike, each with three mouths to a
; flank, open to space, and its fighters, ./craft.inc, stood in them nose
; out; the spine, a trunk in an open frame; the engineering hull; and
; eight engines round that. Its back is flat and clear on the one side,
; its island on the other, a block house with the bridge's tower on it,
; and the bridge on that, and a director's tower further aft.
;
; A hangar is a block of hull, ./block.inc, one storey of it as high as
; three: its mouths are bays of its side walls with a sill and a lintel
; and nothing between, its deck runs in from them to a bulkhead, and past
; that, over and under it, is ship as any other.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/yard.inc")
(import "apps/demos/fleet/craft.inc")

;its sections, in the order of (carrier-sections)
(enums +carrier 0
	(enum prow)
	(group hangar (enum hangar0 hangar1 hangar2 hangar3))
	(enum spine aft house tower bridge director)
	(group engine (erange engine0 8)))

;module
(env-push)

;the forms of its hull, +hullform; its engines, those over and under and
;those to the sides, and how far up and across they are; how long a hangar
;is
(defq +hull_form ''(44 20 11) +trunk_form ''(14 10 5) +aft_form ''(40 22 9) +house_form ''(11 5 5) +tower_form ''(8 9 5) +bridge_form ''(13 3.5 9) +director_form ''(7 6 5)
	+engine_kind ''(480 12.5 125 18 4 2 0.55 22 25.5 42 94 5 0.5 0.75 6 1.9) +engine_ups ''((38 22) (-38 22))
	+side_kind ''(480 12.5 125 18 4 2 0.55 22 25.5 42 94 5 0.5 0.82 6 1.9) +side_ups ''((16 60) (-16 60))
	+hangar_long 90 +hangar_ni 13)

;a hangar: its compartments; the tops of its decks, the second its own deck's and the third
;the one over it, and the storeys those are and its side walls'; how many
;columns of bays in from a flank it goes; its mouths, one bay shut and the
;rest of so many open; how high its sill and its lintel are; and how high
;over its deck a fighter's middle is, on its stand, that so wide
(defq +hangar_rooms ''(:stores :weapons :fuel :quarters) +hangar_decks ''(12 25 28.5) +hangar_floor 1 +hangar_over 2 +hangar_in 3 +mouth_bays 4
	+mouth_sill (n2d 0.8) +mouth_lintel (n2d 1.5) +craft_up (n2d 2.8) +stand_half +double_1/2 +wall_thin (n2d 0.4))

;its batteries, as the corvette's are given: the main battery along the
;clear side of its back and down its keel, secondaries on its chamfers,
;and the point defence over its hangars' mouths, round the engineering
;hull and on its engines
(defq *carrier_guns* (cat `(
	(-220 200 1450 0 1 0 ,+gun_main) (-220 200 2350 0 1 0 ,+gun_main) (-220 200 3250 0 1 0 ,+gun_main) (-220 200 4150 0 1 0 ,+gun_main)
	(0 -200 1450 0 -1 0 ,+gun_main) (0 -200 2350 0 -1 0 ,+gun_main) (0 -200 3250 0 -1 0 ,+gun_main) (0 -200 4150 0 -1 0 ,+gun_main))
	(guns-both `(
	(400 160 1450 1 1 0 ,+gun_second) (400 160 2350 1 1 0 ,+gun_second) (400 160 3250 1 1 0 ,+gun_second) (400 160 4150 1 1 0 ,+gun_second)
	(400 -160 1450 1 -1 0 ,+gun_second) (400 -160 2350 1 -1 0 ,+gun_second) (400 -160 3250 1 -1 0 ,+gun_second) (400 -160 4150 1 -1 0 ,+gun_second)
	(440 85 1310 1 0 0 ,+gun_point) (440 85 2210 1 0 0 ,+gun_point) (440 85 3110 1 0 0 ,+gun_point) (440 85 4010 1 0 0 ,+gun_point)
	(725 160 5550 1 0 0 ,+gun_point) (725 -160 5550 1 0 0 ,+gun_point)))))

(defun mouth-open? (i)
	; (mouth-open? i) -> :t | :nil
	;is bay i along a flank of a hangar one of a mouth's
	(/= (% i +mouth_bays) 0))

(defun hangar-mouth (x0 x1 y0 y1 z0 z1 id)
	; (hangar-mouth x0 x1 y0 y1 z0 z1 id) -> node
	;a bay of a flank left open, but for its sill and its lintel, red
	(block-node :wall (block-leaf :side (doubles x0 y0 z0) (doubles x1 (+ y0 +mouth_sill) z1) +kind_red id +double_0 +double_0)
		(block-leaf :side (doubles x0 (- y1 +mouth_lintel) z0) (doubles x1 y1 z1) +kind_red id +double_0 +double_0)))

(defun hangar-bay (squad i col lo hi right id)
	; (hangar-bay squad i col lo hi right id) -> (leaf ...)
	;what stands on a bay of a hangar's deck, lo to hi the room over it, on
	;the +z side if right: along its inner side a bulkhead, and in the
	;middle of each mouth a fighter on its stand, nose out
	(defq mid (nums-scale (nums-add lo hi) +double_1/2) in (if right (third lo) (third hi)))
	(cat (if (= col (dec +hangar_in))
			(list (block-leaf :hangar (doubles (first lo) (second lo) (if right in (- in +wall_thin))) (doubles (first hi) (second hi) (if right (+ in +wall_thin) in))
				(n2d +face_white) id +double_0 +double_0)) '())
		(if (and (= col 1) (= (% i +mouth_bays) (/ +mouth_bays 2)))
			(cat (list (block-leaf :hangar (nums-sub (doubles (first mid) (second lo) (third mid)) (const (doubles +stand_half +double_0 +stand_half)))
					(nums-add (doubles (first mid) (+ (second lo) +craft_up) (third mid)) (const (doubles +stand_half +double_-1 +stand_half))) (n2d +face_steel) id +double_0 +double_0))
				(craft-leaves +craft_foe squad (list (doubles (first mid) (+ (second lo) +craft_up) (third mid))
					(quat-axis-angle +station_y (if right +double_hpi (neg +double_hpi)))) id)) '())))

(defun hangar-storeys (squad block x0 id)
	; (hangar-storeys squad block x0 id) -> (node ...)
	;the storeys of a hangar's block, (block-building), its flanks open at
	;its mouths, its deck and the one over it seen from outside, by their
	;leaves' name, and what stands on it its own, not a compartment's
	(enum-bind +block block ni nj wide long thick tops walls)
	(defq storeys (block-building block x0 id) bay_x (/ long (n2d ni)) bay_z (/ (* +double_2 wide) (n2d nj))
		secs (# (elem-get (elem-get storeys %0) +built_parts)) near (# (or (< %0 +hangar_in) (>= %0 (- nj +hangar_in))))
		shown (lambda (leaf) (defq leaf (cat leaf)) (elem-set leaf +built_name :hangar) leaf))
	(bind '(y0 y1) (elem-get walls +hangar_over))
	(defq flank (secs +hangar_over) ends (* 2 (+ ni nj)))
	(times ni
		(defq i (!) a (+ x0 (* (n2d i) bay_x)) a1 (+ a bay_x))
		(when (mouth-open? i)
			(elem-set flank i (hangar-mouth a a1 y0 y1 (- wide thick) wide id))
			(elem-set flank (- (+ ni nj ni -1) i) (hangar-mouth a a1 y0 y1 (neg wide) (- thick wide) id))))
	(each (lambda (j)
			(defq storey (secs j))
			(times (* ni nj)
				(defq col (/ (!) ni) i (% (!) ni) b (+ (neg wide) (* (n2d col) bay_z)) at (+ ends (!)) a (+ x0 (* (n2d i) bay_x)))
				(when (near col)
					(defq leaves (elem-get (elem-get storey at) +built_parts))
					(elem-set storey at (apply (const block-node) (cat (list :floor (shown (first leaves)))
						(if (= j +hangar_over) (rest leaves)
							(hangar-bay squad i (min col (- nj col 1)) (doubles a (elem-get tops +hangar_floor) b)
								(doubles (+ a bay_x) (- (elem-get tops +hangar_over) thick) (+ b bay_z)) (> col +hangar_in) id))))))))
		(list +hangar_floor +hangar_over))
	storeys)

(defun carrier-hangar (squad seed)
	; (carrier-hangar squad seed) -> block
	;a hangar's block, a squad's fighters in it
	(defq block (hull-block +hull_form +hangar_ni +hangar_long +hangar_decks +kind_windows +hangar_rooms seed))
	(elem-set block +block_make (exec `(lambda (block x0 id) (hangar-storeys ,squad block x0 id))))
	block)

(defun carrier-sections (seed)
	; (carrier-sections seed) -> (section ...)
	;the carrier's sections, +carrier, its compartments by the seed
	(defq hangar (carrier-hangar +squad_red (+ seed 2)) ends (hull-ends +hangar_long +hull_form 0.5 :t :t))
	(cat (list
		(hull-section '(0 0 0) (hull-block +hull_form 14 100 4 +kind_name '(:weapons :stores :quarters :galley) (+ seed 1))
			'((0 0.5 0.55) (100 1 1))
			(cat (hull-dock 9 6) (hull-ends 100 +hull_form 1 :nil :t))))
		(map! (# (hull-section (list (+ 100 (* (!) +hangar_long)) 0 0) hangar :nil ends)) '() 0 (const (- (inc +carrier_hangar_last) +carrier_hangar_first)))
		(list
		(hull-section '(460 0 0) (hull-block +trunk_form 7 45 4 +kind_hull '(:stores :fuel) (+ seed 3)) :nil
			(cat (hull-truss 45 34 15 3 4) (hull-ends 45 +hull_form 2 :t :nil) (hull-ends 45 +aft_form 2 :nil :t)))
		(hull-section '(505 0 0) (hull-block +aft_form 14 95 4 +kind_hull '(:engine :fuel) (+ seed 4)) :nil
			(hull-ends 95 +aft_form 0.5 :t :nil))
		(hull-section '(222 25 27) (hull-block +house_form 13 84 '(5) +kind_windows '(:quarters :galley :stores) (+ seed 5)))
		(hull-section '(244 39 27) (hull-block +tower_form 5 32 4 +kind_windows '(:quarters :stores :weapons) (+ seed 6)))
		(hull-section '(236 51.5 27) (hull-block +bridge_form 7 44 '() +kind_windows '(:bridge) (+ seed 7))
			'((0 0.58 0.75) (44 1 1)) (hull-mast 38 3.5 24 1.6))
		(hull-section '(392 26 27) (hull-block +director_form 4 24 4 +kind_windows '(:weapons :stores) (+ seed 8)) :nil
			(hull-mast 16 6 14 1.2)))
		(hull-engines +engine_kind +engine_ups (+ seed 9))
		(hull-engines +side_kind +side_ups (+ seed 13))))

(defun carrier-bays ()
	; (carrier-bays) -> ((at way) ...)
	;where a fighter stands in each of its hangars' mouths, in its
	;vessel's frame, x aft, and the way out
	(defq bay_x (/ (n2d +hangar_long) (n2d +hangar_ni)) out (list)
		z (* (n2d (first +hull_form)) (- +double_1 (/ +double_3 (n2d (third +hull_form)))))
		y (+ (- (n2d (first +hangar_decks)) (n2d (second +hull_form))) +craft_up))
	(each (lambda (from)
			(times (/ +hangar_ni +mouth_bays)
				(defq x (+ (n2d from) (* bay_x (n2d (+ (* (!) +mouth_bays) (/ +mouth_bays 2)))) (* bay_x +double_1/2)))
				(push out (list (doubles x y z) (doubles +double_0 +double_0 +double_1)) (list (doubles x y (neg z)) (doubles +double_0 +double_0 +double_-1)))))
		(map! (# (+ 100 (* (!) +hangar_long))) '() 0 (const (- (inc +carrier_hangar_last) +carrier_hangar_first))))
	out)

(defun carrier-mouths ()
	; (carrier-mouths) -> ((mid size) ...)
	(cat (hull-mouths +engine_kind +engine_ups) (hull-mouths +side_kind +side_ups)))

(defun carrier-host ()
	; (carrier-host) -> host
	(hull-host *carrier_guns* (carrier-sections 0)))

;module
(export-symbols '(*carrier_guns* hangar-storeys carrier-sections carrier-bays carrier-mouths carrier-host))
(env-pop)
