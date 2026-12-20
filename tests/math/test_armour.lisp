(report-header "Armour: the city of a seed, its roads and blocks the same every time, each face turned right, the badlands meeting it, a building of each kind made as the farm makes it")

(import "apps/demos/armour/buildings.inc")

(defq ta_seed (rnd-name-seed "first light") ta_plan (city-plan ta_seed))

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
		(unless (or (< (abs y) (const (n2d 0.001))) (< (abs (- y +kerb)) (const (n2d 0.001)))) (++ ta_off)))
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
		(if (< kind +double_4) (setq ta_edge (map (const max) ta_edge (list x (neg x) z (neg z))))))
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
				(defq k (n2i (elem-get m 6)) id (elem-get m 7))
				(unless (find k ta_kinds)
					(push ta_kinds k)
					(catch (parts-building ta_plan (filter (# (= (elem-get %0 7) id)) ta_ms)) (progn (push ta_failed k) :t))))
			ta_ms))
	'() 0 (* +blocks +blocks))
(assert-list-eq "a building of every kind" '(10 11 12 13 14 15) (sort ta_kinds (const -)))
(assert-list-eq "every kind made" '() ta_failed)

;a sheet, a railing, a roof or a gable: each of its faces its own bit,
;so one hidden is not all of them, and each facing out of it, so it is
;closed; and a flats' balcony three of them, its front and its two sides
(defq ta_bits 0 ta_in 0 ta_rails 0 ta_seen (list))
(each! (lambda ()
		(defq ta_ms (city-masses ta_plan (% (!) +blocks) (/ (!) +blocks)))
		(each (lambda (m)
				(defq k (n2i (elem-get m 6)) id (elem-get m 7))
				(when (and (find k '(13 14)) (not (find k ta_seen)))
					(push ta_seen k)
					(setq ta_ms (filter (# (= (elem-get %0 7) id)) ta_ms))
					(each (lambda (leaf)
							(bind '(key inst) (elem-get leaf 7))
							(when (starts-with "sheet" key)
								(if (= k 13) (++ ta_rails))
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
(assert-list-eq "flats and a shed looked at" '(13 14) (sort ta_seen (const -)))
(assert-eq "every face of a sheet its own bit" 0 ta_bits)
(assert-eq "every face of a sheet facing out" 0 ta_in)
(assert-true "a balcony is a front and two sides" (and (> ta_rails 0) (= (% ta_rails 3) 0)))
