(report-header "Armour: the city of a seed, its roads and blocks the same every time, each face turned right, the badlands meeting it, a building of each kind made as the farm makes it")

(import "apps/demos/armour/buildings.inc")

(defq ta_near (const (n2d 0.001)) ta_seed (rnd-name-seed "first light") ta_plan (city-plan ta_seed))

(defun ta-wrong (v up)
	; (ta-wrong v up) -> num
	;how many triangles of a mesh, corners of 12, go round against their
	;normal, or against up if it is given
	(defq v (nums-convert v (doubles)) bad 0)
	(each! (lambda ()
			(defq i (* (!) 36)
				a (slice v i (+ i 3)) b (slice v (+ i 12) (+ i 15)) c (slice v (+ i 24) (+ i 27))
				n (if up up (slice v (+ i 4) (+ i 7))))
			(if (<= (nums-dot (vec-cross-3d (nums-sub b a) (nums-sub c a)) n) +double_0) (++ bad)))
		'() 0 (/ (length v) 36))
	bad)

;the plan is the seed's: the same twice, the city's edge a road of two
;lanes, an avenue of six every +avenue_every lines
(bind '(ta_lx ta_lz ta_ds ta_gs &ignore) ta_plan)
(assert-true "the plan made twice is the same" (eql (str ta_plan) (str (city-plan ta_seed))))
(assert-list-eq "the edges' roads" '(2 2 2 2) (list (first ta_lx) (last ta_lx) (first ta_lz) (last ta_lz)))
(assert-eq "an avenue" 6 (elem-get ta_lx +avenue_every))
(assert-eq "a block on the edge is ruins" +district_ruins (first ta_ds))
(assert-eq "every block a district" (* +blocks +blocks) (length ta_ds))

;a tile is the same however often it is made, by any child, its faces each
;turned the way its normal is
(defq ta_a (city-tile ta_plan 3))
(assert-true "a tile made twice is the same" (eql ta_a (city-tile ta_plan 3)))
(assert-true "a tile has triangles" (and (> (length ta_a) 0) (= (% (length ta_a) 36) 0)))
(assert-eq "a tile's faces turned right" 0 (ta-wrong ta_a :nil))
;every corner of a tile on the ground, or a kerb above it, and the
;ground level at the city's edge and not all level within
(defq ta_ad (nums-convert ta_a (doubles)) ta_off 0)
(each! (lambda ()
		(defq i (* (!) 12) y (- (elem-get ta_ad (inc i)) (city-height ta_plan (elem-get ta_ad i) (elem-get ta_ad (+ i 2)))))
		(unless (or (< (abs y) ta_near) (< (abs (- y +kerb)) ta_near)) (++ ta_off)))
	'() 0 (/ (length ta_ad) 12))
(assert-eq "a tile's corners on the ground" 0 ta_off)
(assert-true "the ground level at the edge" (= (city-height ta_plan (neg +city_half) +double_0) +double_0))
(assert-true "the ground not level within" (/= (city-height ta_plan (const (n2d 100)) (const (n2d 300))) +double_0))
(bind '(ta_lo0 ta_hi0) (city-tile-box 0))
(bind '(ta_lo1 ta_hi1) (city-tile-box 1))
(assert-true "tiles side by side meet" (= (first ta_hi0) (first ta_lo1)))

;the rim, the outer half of the road round the city, its kerb and its
;pavement, and the badlands from its edge: each face turned right, the
;badlands level with the road where they begin, and none of them inside it
(defq ta_b (city-badlands ta_plan) ta_bd (nums-convert ta_b (doubles)) ta_off 0 ta_in 0 ta_edge (list +double_0 +double_0 +double_0 +double_0))
(assert-eq "the rim and the badlands face the way their normals say" 0 (ta-wrong ta_b :nil))
(each! (lambda ()
		(defq i (* (!) 12) x (elem-get ta_bd i) z (elem-get ta_bd (+ i 2)) far (max (abs x) (abs z)) kind (elem-get ta_bd (+ i 7)))
		(when (= kind +kind_bad)
			(if (< far +rim_out) (++ ta_in))
			(and (= far +rim_out) (/= (elem-get ta_bd (inc i)) +double_0) (++ ta_off)))
		;how far the road and its pavement come, each side
		(if (<= kind +kind_pave) (setq ta_edge (map (const max) ta_edge (list x (neg x) z (neg z))))))
	'() 0 (/ (length ta_bd) 12))
(assert-eq "the badlands begin level" 0 ta_off)
(assert-eq "no badlands over the road" 0 ta_in)
(assert-true "the road round the city is whole, to its far pavement" (every (# (= %0 +rim_out)) ta_edge))

;a building of each kind made into its tree of sub-objects, its details
;with it, as a child of the farm makes it, (parts-building), with only
;buildings.inc read
(defq ta_kinds (list) ta_failed (list))
(each! (lambda ()
		(defq ta_ms (city-masses ta_plan (% (!) +blocks) (/ (!) +blocks)))
		(each (lambda (m)
				(defq k (n2i (elem-get m +box_kind)) id (elem-get m +box_id))
				(unless (find k ta_kinds)
					(push ta_kinds k)
					(catch (parts-building ta_plan (filter (# (= (elem-get %0 +box_id) id)) ta_ms)) (progn (push ta_failed k) :t))))
			ta_ms))
	'() 0 (* +blocks +blocks))
(assert-list-eq "a building of every kind" (list +facade_glass +facade_office +facade_brick +facade_flats +facade_shed +facade_ruin) (sort ta_kinds (const -)))
(assert-list-eq "every kind made" '() ta_failed)

;a sheet, a railing, a roof or a gable: each of its faces its own bit,
;so one hidden is not all of them, and each facing out of it, so it is
;closed; and a flats' balcony three of them, its front and its two sides
(defq ta_bits 0 ta_in 0 ta_rails 0 ta_seen (list) ta_holes 0 ta_door +double_0)
(each! (lambda ()
		(defq ta_ms (city-masses ta_plan (% (!) +blocks) (/ (!) +blocks)))
		(each (lambda (m)
				(defq k (n2i (elem-get m +box_kind)) id (elem-get m +box_id))
				(when (and (find k (list +facade_flats +facade_shed)) (not (find k ta_seen)))
					(push ta_seen k)
					(setq ta_ms (filter (# (= (elem-get %0 +box_id) id)) ta_ms))
					(each (lambda (leaf)
							(bind '(key inst) (elem-get leaf +built_leaf_link))
							(when (= k +facade_shed)
								(defq kind (elem-get inst +inst_kind))
								;the dark of an opening, and the door's leaf, so thin
								(if (= kind (const (n2d +skin_dark))) (++ ta_holes))
								(and (= kind +kind_metal) (= (elem-get inst +inst_sz) (const (n2d 0.03)))
									(setq ta_door (+ ta_door (* (elem-get inst +inst_sx) (elem-get inst +inst_sy))))))
							(when (starts-with "sheet" key)
								(if (= k +facade_flats) (++ ta_rails))
								(defq v (leaf-shape key) n (/ (length v) 72)
									mid (nums-scale (reduce (const nums-add) (map! (lambda () (slice v (* (!) 12) (+ (* (!) 12) 3))) '() 0 (* n 6))) (/ +double_1 (n2d (* n 6)))))
								(each! (lambda ()
										(defq o (* (!) 72))
										(if (/= (elem-get v (+ o 3)) (n2d (<< 1 (!)))) (++ ta_bits))
										(if (<= (nums-dot (nums-sub (slice v o (+ o 3)) mid) (slice v (+ o 4) (+ o 7))) +double_0) (++ ta_in)))
									'() 0 n)))
						(parts-leaves (first (parts-building ta_plan ta_ms)) ta_ms))))
			(cat ta_ms)))
	'() 0 (* +blocks +blocks))
(assert-list-eq "flats and a shed looked at" (list +facade_flats +facade_shed) (sort ta_seen (const -)))
(assert-eq "a shed has no windows" 0 ta_holes)
(assert-true "and one roller door, whole" (< +double_8 ta_door (const (n2d 22.6))))
(assert-eq "every face of a sheet its own bit" 0 ta_bits)
(assert-eq "every face of a sheet facing out" 0 ta_in)
(assert-true "a balcony is a front and two sides" (and (> ta_rails 0) (= (% ta_rails 3) 0)))

;a tank's track lies still on the ground as the tank goes over it: gone
;ahead a phase's worth, every corner of the links on the ground has moved as
;far back on the tank, and its mark with it
(import "apps/demos/armour/tank.inc")
(bind '(& ta_meshes ta_link &ignore) (tank-make))
(defq ta_pod (second (last ta_meshes)) ta_step (/ ta_link (n2d +tank_phases)) ta_low 0 ta_not 0
	ta_at (# (nums-convert (elem-get ta_pod (tank-phase (* ta_step (n2d %0)) ta_link)) (doubles)))
	ta_was (ta_at 2.5) ta_now (ta_at 3.5))
(each! (lambda ()
		(defq i (* (!) 8) y (elem-get ta_was (inc i)) z (elem-get ta_was (+ i 2)) mark (elem-get ta_was (+ i 3)))
		(when (and (/= mark +double_1) (< y (const (n2d 0.12))) (< +double_-1 z +double_1))
			(++ ta_low)
			(if (or (> (abs (- (elem-get ta_now (+ i 2)) z ta_step)) ta_near) (> (abs (- (elem-get ta_now (+ i 3)) mark)) ta_near))
				(++ ta_not))))
	'() 0 (/ (length ta_was) 8))
(assert-true "there is track on the ground" (> ta_low 100))
(assert-eq "it lies still as the tank goes ahead over it" 0 ta_not)

;each pod goes over the ground as far as it is said to have, as the tank
;turns, right or left, on the spot or on its way
(defq ta_rig (Rig (first (tank-make))) ta_pods (list :pod_fl :pod_fr :pod_bl :pod_br) ta_flat (const (lambda (x z) +double_0))
	ta_places (lambda (x z yaw)
		(tank-pose ta_rig x z yaw yaw +double_0 ta_flat)
		(defq out (list))
		(. ta_rig :each (lambda (name at &ignore) (if (find name ta_pods) (push out (list name at)))))
		out))
(each (lambda ((yaw round on))
		(defq yaw (n2d yaw) round (n2d round) on (n2d on) s (sin yaw) c (cos yaw))
		(each (lambda ((name from) (& to))
				(defq way (nums-sub to from) far (- (* (first way) s) (* (third way) c)))
				(assert-true (cat (str name) " goes as far as its track")
					(< (abs (- far (tank-gone name on round))) ta_near)))
			(ta_places +double_0 +double_0 yaw) (ta_places (* s on) (neg (* c on)) (+ yaw round))))
	'((0.0 0.0001 0.0) (1.0 -0.0001 0.0) (2.5 0.0001 0.3) (-2.0 0.0 0.4)))

;a tree of the wreck's, Armour's own, (City-wreck): its trunk a box from a
;corner at its foot and its crown another over it, on the city's ground. A
;shot meets it, and one asked to go through the trees meets nothing
(import "apps/demos/armour/city_wreck.inc")
(defq +ta_z (n2d -14.5) ta_g (city-height ta_plan +double_6 +ta_z)
	ta_trunk (nums-convert (doubles (const (n2d 5.5)) ta_g (const (n2d -15)) +double_0 +double_0 +double_0 +double_0 +double_1
		+double_1 +double_6 +double_1 +double_0) (floats))
	ta_crown (nums-convert (doubles +double_4 (+ ta_g +double_5) (const (n2d -16.5)) +double_0 +double_0 +double_0 +double_0 +double_1
		+double_4 +double_3 +double_4 +double_0) (floats))
	ta_from (doubles +double_6 (+ ta_g +double_4) (const (n2d -30))) ta_on (doubles +double_0 +double_0 +double_1)
	ta_treed (City-wreck ta_plan :nil '() 10000000) +ta_far (n2d 100))
(. ta_treed :plant 0 (list (list "trunk" 0 ta_trunk) (list "crown" 0 ta_crown)))
(defq ta_hit (. ta_treed :aim ta_from ta_on +ta_far))
(assert-true "a shot meets a tree in its way" (and ta_hit (< (abs (- (first ta_hit) (const (n2d 14.5)))) +double_1) (not (second ta_hit))))
(assert-true "and through the trees, nothing" (not (. ta_treed :aim ta_from ta_on +ta_far :nil :t)))
(assert-true "as a missile's too" (not (. ta_treed :aim ta_from ta_on +ta_far :t :t)))

;torn apart by a blast, then its pieces blasted again as they fly: each
;given only its throw, as heavy as it is, (tree-kick), where it was
;thrown as a brick and given what it had once more, 4.8 and 6.5 m/s faster
(defq ta_torn (City-wreck ta_plan :nil '() 10000000))
(. ta_torn :plant 0 (list (list "trunk" 0 ta_trunk) (list "crown" 0 ta_crown)))
(. ta_torn :blast (doubles +double_6 (+ ta_g +double_1/2) +ta_z))
(defq ta_mover (. (get :world ta_torn) :mover)
	ta_pieces (filter (# (bind '(& of &ignore) (elem-get (get :recs ta_torn) %0)) (and (list? of) (eql (first of) :felled)))
		(get :moving ta_torn))
	ta_was (map (# (cat (. ta_mover :vel %0))) ta_pieces))
(assert-true "a tree torn apart by a blast, its pieces flying" (nempty? ta_pieces))
(. ta_torn :blast (doubles +double_6 (+ ta_g +double_5) (const (n2d -10.5))))
(assert-true "blasted again, thrown as heavy as they are, not as bricks"
	(every (# (< (vec-length (nums-sub (. ta_mover :vel %0) %1)) +double_5)) ta_pieces ta_was))

;each kind of tree the city grows, trees.inc, pushed over whole and torn
;apart: of the shapes it stood as, all of one in one lot, and what falls
;over the one thing
(import "apps/demos/armour/trees.inc")
(defq ta_kinds (list) ta_h 1)
(while (< (length ta_kinds) 4)
	(defq insts (tree-insts ta_plan +double_6 +ta_z +double_1/2 (setq ta_h (rnd-hash-next ta_h)))
		kind (list (some (# (eql (first %0) "tier")) insts) (length insts)))
	(unless (find kind (map (const first) ta_kinds)) (push ta_kinds (list kind insts))))
(each (lambda ((kind insts))
		(defq parts (map (lambda ((key inst)) (list key 0 inst)) insts) felled (City-wreck ta_plan :nil '() 10000000))
		(. felled :plant 0 parts)
		(. felled :fell (doubles +double_6 (+ ta_g +double_2) +ta_z) +double_1 (const (doubles +double_1 +double_0 +double_0)))
		(defq moves (get :moving felled) rec (if (nempty? moves) (elem-get (get :recs felled) (first moves))))
		(assert-true (cat "a tree falls over, " (str kind)) (and (= (length moves) 1) rec))
		(assert-list-eq "each shape of it once" (unique (sort (map (const first) insts) (const cmp))) (sort (map (const first) (elem-get rec +rec_groups)) (const cmp)))
		(defq torn (City-wreck ta_plan :nil '() 10000000))
		(. torn :plant 0 parts)
		(. torn :blast (doubles +double_6 (+ ta_g +double_1/2) +ta_z))
		(assert-true "and is torn apart" (nempty? (get :moving torn))))
	ta_kinds)

;a shed met as it is drawn, whole and made live, not by a box up to its
;ridge: a shot straight down half way from its ridge to its eaves meets
;the slope there, and one level over its eaves, under its ridge, goes on
;by, but into its gable from the end
(defq +ta_20 (n2d 20) ta_shed (list +double_0 +double_0 (const (n2d 30)) +ta_20 +double_0 +double_7 +kind_shed +double_1/4)
	ta_rise (- (mass-top ta_shed) +double_7) ta_high +ta_20 ta_down (doubles +double_0 +double_-1 +double_0)
	ta_whole (City-wreck ta_plan :nil '() 10000000) ta_live (City-wreck ta_plan :nil '() 10000000)
	ta_x (const (n2d 13.3)) ta_low (+ +double_7 (* ta_rise +double_1/4)))
(. ta_whole :whole (elem-get ta_shed +box_id) 0 0 (list ta_shed))
(. ta_live :make-tree (list ta_shed) (tree-load (string-stream (parts-tree-str ta_plan (list ta_shed) (first (parts-building ta_plan (list ta_shed)))))))
(each (lambda (what wreck)
		(each (lambda (z)
				(defq hit (. wreck :aim (doubles ta_x ta_high z) ta_down +ta_far)
					roof (+ +double_7 (* ta_rise (- +double_1 (/ (abs (- z +double_10)) +double_10)))))
				(assert-true (str "a shot down at a shed " what " meets its slope " (n2i z) " m across")
					(and hit (< (abs (- (first hit) (- ta_high roof))) (const (n2d 0.15))))))
			(list (const (n2d 2.3)) +double_5 +double_10 (const (n2d 16.1))))
		(assert-true (str "one level over the eaves of it " what " goes in where the slope is as high")
			(and (defq hit (. wreck :aim (doubles ta_x ta_low (const (n2d -20))) ta_on +ta_far))
				(< (abs (- (first hit) (const (n2d 22.5)))) +double_1)))
		(assert-true (str "and at its end meets its gable, " what)
			(and (defq hit (. wreck :aim (doubles (const (n2d -20)) ta_low (const (n2d 10.3))) (const (doubles +double_1 +double_0 +double_0)) +ta_far))
				(< (abs (- (first hit) +ta_20)) +double_1/2))))
	'("whole" "live") (list ta_whole ta_live))

;and blasted, its roof comes loose as its panels and slabs, no bay of it as
;one thing, (:apart?), each panel in a box as thin as it is, turned as it
;lies, (wreck-fit), not one as deep as its slope is high
(. ta_live :blast (doubles ta_x ta_low +double_5) +double_8)
(assert-true "no bay of a shed's roof moves as one" (notany (# (= (first (elem-get (get :recs ta_live) %0)) +rung_floor)) (get :moving ta_live)))
(defq ta_panels (filter (# (and %0 (= (first %0) +rung_leaf) (starts-with "sheet" (first (first (elem-get %0 +rec_groups)))))) (get :recs ta_live)))
(assert-true "a shed's roof blasted comes apart in panels" (nempty? ta_panels))
(assert-true "each in a box of its own turn, as thin as it is"
	(every (# (and (elem-get %0 +rec_lay) (< (reduce (const min) (elem-get %0 +rec_dims)) +double_1/10))) ta_panels))

;a building shot at keeps its lights as it is made live and made ready, till
;the shot lands, near and as far off as its square of the ground is drawn as
;one, and the one beside it keeps its own after
(defq ta_lit (City-wreck ta_plan :nil '() 10000000)
	ta_block (list +double_0 +double_0 +ta_20 +ta_20 +double_0 (const (n2d 17)) (const (n2d +facade_brick)) +double_1/4)
	ta_beside (cat (elem-set (cat ta_block) +box_id +double_1/2))
	ta_away (const (n2d 100000)) ta_reach +double_8 ta_hit (doubles +double_10 +double_5 +double_0)
	ta_lights (lambda (x)
		;what the pieces are drawn with, the walker so far across
		(def ta_lit :tidy_x x :tidy_z +double_0 :tidy_far (const (n2d 100)))
		(. ta_lit :batches)
		(sort (unique (sort (map (# (first (third %0))) (filter (# (eql (first (elem-get %0 4)) "leaf"))
			(. ta_lit :draws '() '("dark") '() '("leaf") '("own") :nil :nil :nil '("lit")))) (const cmp))) (const cmp))))
(each! (# (elem-set ta_beside %0 (+ (elem-get ta_beside %0) (const (n2d 40))))) (list (list 0 2)))
(each (# (. ta_lit :make-tree (list %0) (tree-load (string-stream (parts-tree-str ta_plan (list %0) (first (parts-building ta_plan (list %0))))))))
	(list ta_block ta_beside))
(. ta_lit :batches)
(assert-eq "two buildings in one square, drawn far off as one mesh" 1 (length (filter (# (eql (third %0) :far)) (get :batches ta_lit))))
(assert-list-eq "a building shot at is lit as it is made live" '("lit") (ta_lights +double_0))
(assert-list-eq "and far off" '("lit") (ta_lights ta_away))
(while (. ta_lit :ready ta_hit ta_reach 100000))
(assert-list-eq "and as the shot flies" '("lit") (ta_lights +double_0))
(assert-list-eq "far off too" '("lit") (ta_lights ta_away))
(. ta_lit :blast ta_hit ta_reach)
(assert-list-eq "it goes dark as that lands, the one beside it lit yet" '("dark" "lit") (ta_lights +double_0))
(assert-list-eq "and so far off" '("dark" "lit") (ta_lights ta_away))
(assert-eq "as two, what is whole and what is not" 2 (length (filter (# (eql (third %0) :far)) (get :batches ta_lit))))

;a missile goes past a leaf loose however long it is, a bolt meets it
(defq ta_flown (City-wreck ta_plan :nil '() 10000000) ta_over (doubles +ta_20 (const (n2d 60)) +ta_20))
(. ta_flown :make-tree (list ta_shed) (tree-load (string-stream (parts-tree-str ta_plan (list ta_shed) (first (parts-building ta_plan (list ta_shed)))))))
(. ta_flown :blast (doubles ta_x ta_low +double_5) +double_8)
(defq ta_leaf (some (# (and (= (first (elem-get (get :recs ta_flown) %0)) +rung_leaf) (> (reduce (const max) (elem-get (elem-get (get :recs ta_flown) %0) +rec_dims)) +double_3) %0)) (get :moving ta_flown)))
(assert-true "a leaf over 3 m long loose" ta_leaf)
(each (# (elem-set (. (. (get :world ta_flown) :mover) :place ta_leaf) (!) %0)) ta_over)
(. (get :world ta_flown) :step (const (n2d 0.001)))
(assert-true "a bolt meets it" (. ta_flown :aim (nums-sub ta_over (nums-scale ta_on +ta_20)) ta_on +ta_far))
(assert-true "a missile goes on by" (not (. ta_flown :aim (nums-sub ta_over (nums-scale ta_on +ta_20)) ta_on +ta_far :t)))
